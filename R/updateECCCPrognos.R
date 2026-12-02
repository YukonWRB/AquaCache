#' Update ECCC PROGNOS station forecasts
#'
#' Downloads configured PROGNOS forecasts and upserts deterministic values into
#' `continuous.forecasts`. Each configuration must belong to a dedicated
#' forecast timeseries, separate from its corresponding observation timeseries.
#' Configuration is read from existing active
#' `continuous.timeseries_source_adapters` rows whose `source_fx` is
#' `"downloadECCCPrognos"`; no PROGNOS-specific database objects are required.
#'
#' @param con An AquaCache database connection. When `NULL`, uses
#'   [AquaConnect()] and closes the connection afterward.
#' @param reference_time Latest acceptable model run time, in UTC.
#' @param models Optional subset of `"HRDPS"`, `"RDPS"`, and `"GDPS"`.
#' @param timeseries_ids Optional integer vector restricting configured series.
#' @param max_run_age_hours How far back to search for a complete model run.
#' @param attempts Number of attempts for each ECCC API request.
#' @param quiet Suppress download progress messages.
#' @param dry_run Download and transform forecasts without writing to the DB.
#'
#' @return A data frame summarizing rows downloaded and written per timeseries.
#' @export
updateECCCPrognos <- function(
  con = NULL,
  reference_time = Sys.time(),
  models = NULL,
  timeseries_ids = NULL,
  max_run_age_hours = 36,
  attempts = 4L,
  quiet = FALSE,
  dry_run = FALSE
) {
  close_connection <- is.null(con)
  if (close_connection) {
    con <- AquaConnect(silent = TRUE, check = FALSE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }

  mappings <- DBI::dbGetQuery(
    con,
    "SELECT
       timeseries_source_adapter_id AS mapping_id,
       timeseries_id,
       COALESCE(source_fx_args ->> 'model', 'HRDPS') AS model,
       COALESCE(source_fx_args ->> 'variable', 'AirTemp') AS variable,
       source_fx_args ->> 'prognos_station_id' AS prognos_station_id,
       source_fx_args ->> 'iata_id' AS iata_id,
       source_fx_args ->> 'wmo_id' AS wmo_id,
       source_fx_args ->> 'data_provider' AS data_provider,
       (source_fx_args ->> 'longitude')::numeric AS longitude,
       (source_fx_args ->> 'latitude')::numeric AS latitude,
       COALESCE((source_fx_args ->> 'max_distance_km')::numeric, 10) AS max_distance_km,
       COALESCE((source_fx_args ->> 'value_multiplier')::numeric, 1) AS value_multiplier,
       COALESCE((source_fx_args ->> 'value_offset')::numeric, 0) AS value_offset
     FROM continuous.timeseries_source_adapters
     WHERE active AND source_fx = 'downloadECCCPrognos'
     ORDER BY model, timeseries_id"
  )
  if (!is.null(models)) {
    models <- toupper(as.character(models))
    mappings <- mappings[mappings$model %in% models, , drop = FALSE]
  }
  if (!is.null(timeseries_ids)) {
    mappings <- mappings[
      mappings$timeseries_id %in% as.integer(timeseries_ids),
      ,
      drop = FALSE
    ]
  }
  if (!nrow(mappings)) {
    return(data.frame(
      timeseries_id = integer(),
      model = character(),
      variable = character(),
      rows_downloaded = integer(),
      rows_written = integer()
    ))
  }

  rows <- lapply(split(mappings, mappings$model), function(model_mappings) {
    stations <- data.frame(
      location_id = as.character(model_mappings$mapping_id),
      prognos_station_id = model_mappings$prognos_station_id,
      iata_id = model_mappings$iata_id,
      wmo_id = model_mappings$wmo_id,
      data_provider = model_mappings$data_provider,
      longitude = model_mappings$longitude,
      latitude = model_mappings$latitude,
      stringsAsFactors = FALSE
    )
    forecasts <- downloadECCCPrognos(
      stations = stations,
      reference_time = reference_time,
      models = unique(model_mappings$model),
      max_run_age_hours = max_run_age_hours,
      max_distance_km = max(model_mappings$max_distance_km, na.rm = TRUE),
      attempts = attempts,
      quiet = quiet
    )
    eccc_prognos_forecast_rows(forecasts, model_mappings)
  })
  forecast_rows <- eccc_bind_rows(rows)

  summaries <- lapply(seq_len(nrow(mappings)), function(i) {
    mapping <- mappings[i, , drop = FALSE]
    selected <- forecast_rows[
      forecast_rows$mapping_id == mapping$mapping_id,
      ,
      drop = FALSE
    ]
    written <- 0L
    if (!dry_run && nrow(selected)) {
      for (j in seq_len(nrow(selected))) {
        written <- written + DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecasts (
             timeseries_id,
             issue_datetime,
             datetime,
             value
           ) VALUES ($1, $2, $3, $4)
           ON CONFLICT (timeseries_id, datetime) DO UPDATE
           SET issue_datetime = EXCLUDED.issue_datetime,
               value = EXCLUDED.value,
               modified = CURRENT_TIMESTAMP,
               modified_by = CURRENT_USER
           WHERE continuous.forecasts.issue_datetime IS NULL
              OR EXCLUDED.issue_datetime >= continuous.forecasts.issue_datetime",
          params = list(
            as.integer(selected$timeseries_id[[j]]),
            selected$issue_datetime[[j]],
            selected$datetime[[j]],
            selected$value[[j]]
          )
        )
      }
    }
    data.frame(
      timeseries_id = as.integer(mapping$timeseries_id),
      model = as.character(mapping$model),
      variable = as.character(mapping$variable),
      rows_downloaded = nrow(selected),
      rows_written = as.integer(written),
      stringsAsFactors = FALSE
    )
  })
  eccc_bind_rows(summaries)
}

eccc_prognos_forecast_rows <- function(forecasts, mappings) {
  if (!nrow(forecasts)) {
    return(data.frame(
      mapping_id = integer(),
      timeseries_id = integer(),
      issue_datetime = as.POSIXct(character(), tz = "UTC"),
      datetime = as.POSIXct(character(), tz = "UTC"),
      value = numeric()
    ))
  }
  rows <- lapply(seq_len(nrow(mappings)), function(i) {
    mapping <- mappings[i, , drop = FALSE]
    selected <- forecasts[
      forecasts$location_id == as.character(mapping$mapping_id) &
        forecasts$model == mapping$model &
        forecasts$variable == mapping$variable,
      ,
      drop = FALSE
    ]
    if (!nrow(selected)) return(data.frame())
    value <- suppressWarnings(as.numeric(selected$forecast_value))
    keep <- !is.na(selected$forecast_datetime) & is.finite(value)
    selected <- selected[keep, , drop = FALSE]
    value <- value[keep]
    data.frame(
      mapping_id = as.integer(mapping$mapping_id),
      timeseries_id = as.integer(mapping$timeseries_id),
      issue_datetime = as.POSIXct(selected$reference_datetime, tz = "UTC"),
      datetime = as.POSIXct(selected$forecast_datetime, tz = "UTC"),
      value = value * as.numeric(mapping$value_multiplier) +
        as.numeric(mapping$value_offset),
      stringsAsFactors = FALSE
    )
  })
  out <- eccc_bind_rows(rows)
  if (nrow(out)) {
    out <- out[order(out$timeseries_id, out$datetime), , drop = FALSE]
    out <- out[!duplicated(out[c("timeseries_id", "datetime")], fromLast = TRUE), ]
    rownames(out) <- NULL
  }
  out
}
