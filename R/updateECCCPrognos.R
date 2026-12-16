#' Update ECCC PROGNOS station forecasts
#'
#' Downloads configured PROGNOS forecasts and upserts deterministic values into
#' `continuous.forecasts`, one row per series, issue (model run) and valid
#' time, so earlier issues are kept until their `expiry_datetime` passes. Each configuration must belong to a dedicated
#' forecast timeseries, separate from its corresponding observation timeseries.
#' Configuration is read from existing active
#' `continuous.timeseries_source_adapters` rows whose `source_fx` is
#' `"downloadECCCPrognos"`; no PROGNOS-specific database objects are required.
#'
#' Each assignment may set `expected_unit` (e.g. `"K"`) in its
#' `source_fx_args`; values arriving in another unit are not loaded and a
#' warning names the series. An assignment that converts kelvin to Celsius
#' (`value_offset = -273.15`) without `expected_unit` is checked against
#' `"K"`. The database keeps each series' `start_datetime`, `end_datetime` and
#' `last_new_data` in step with its stored forecasts.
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
#' @param assignment_ids Optional integer vector of source-adapter assignment
#'   IDs selected by [getNewContinuousForecasts()]. When supplied, only those
#'   assignments with a fetch priority are considered.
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
  dry_run = FALSE,
  assignment_ids = NULL
) {
  series_filter <- if (is.null(timeseries_ids)) NA_character_ else {
    forecast_id_array(timeseries_ids, "timeseries_ids")
  }
  assignment_filter <- if (is.null(assignment_ids)) NA_character_ else {
    forecast_id_array(assignment_ids, "assignment_ids")
  }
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
       COALESCE((source_fx_args ->> 'value_offset')::numeric, 0) AS value_offset,
       source_fx_args ->> 'expected_unit' AS expected_unit
     FROM continuous.timeseries_source_adapters
     WHERE active AND source_fx = 'downloadECCCPrognos'
       AND ($1::integer[] IS NULL OR timeseries_id = ANY($1::integer[]))
       AND ($2::integer[] IS NULL OR (
         fetch_priority IS NOT NULL AND timeseries_source_adapter_id = ANY($2::integer[])
       ))
     ORDER BY model, timeseries_id, mapping_id",
    params = list(series_filter, assignment_filter)
  )
  if (!is.null(models)) {
    models <- toupper(as.character(models))
    mappings <- mappings[mappings$model %in% models, , drop = FALSE]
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

  downloaded <- tabulate(match(forecast_rows$mapping_id, mappings$mapping_id), nrow(mappings))
  written <- integer(nrow(mappings))
  if (!dry_run && nrow(forecast_rows)) {
    # Explicit UTC offsets keep the payload independent of the connection timezone.
    forecast_rows$issue_datetime <- format(
      forecast_rows$issue_datetime, "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"
    )
    forecast_rows$datetime <- format(
      forecast_rows$datetime, "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"
    )
    # One upsert makes the batch atomic and returns counts for each assignment.
    writes <- DBI::dbGetQuery(
      con,
      "WITH incoming AS (
         SELECT DISTINCT ON (timeseries_id, issue_datetime, datetime) *
         FROM jsonb_to_recordset($1::jsonb) AS inputs (
           mapping_id integer, timeseries_id integer, issue_datetime timestamptz,
           datetime timestamptz, value double precision
         )
         WHERE issue_datetime IS NOT NULL
         ORDER BY timeseries_id, issue_datetime, datetime, mapping_id DESC
       ), written AS (
         INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value)
         SELECT timeseries_id, issue_datetime, datetime, value
         FROM incoming ORDER BY timeseries_id, issue_datetime, datetime
         ON CONFLICT (timeseries_id, issue_datetime, datetime, member) DO UPDATE
         SET value = EXCLUDED.value,
             modified = CURRENT_TIMESTAMP,
             modified_by = CURRENT_USER
         WHERE continuous.forecasts.value IS DISTINCT FROM EXCLUDED.value
         RETURNING timeseries_id, issue_datetime, datetime
       )
       SELECT incoming.mapping_id, count(*)::int AS rows_written
       FROM written JOIN incoming USING (timeseries_id, issue_datetime, datetime)
       GROUP BY incoming.mapping_id",
      params = list(as.character(jsonlite::toJSON(forecast_rows, digits = NA, na = "null")))
    )
    written[match(writes$mapping_id, mappings$mapping_id)] <- writes$rows_written
  }
  data.frame(
    timeseries_id = as.integer(mappings$timeseries_id),
    model = mappings$model,
    variable = mappings$variable,
    rows_downloaded = downloaded,
    rows_written = written
  )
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
    expected <- eccc_prognos_expected_unit(mapping)
    if (!is.na(expected) && "unit" %in% names(selected)) {
      wrong <- is.na(selected$unit) | eccc_unit_key(selected$unit) != eccc_unit_key(expected)
      if (any(wrong)) {
        warning(
          "PROGNOS series ", mapping$timeseries_id, " (", mapping$model, " ",
          mapping$variable, "): ECCC sent values in '",
          paste(unique(stats::na.omit(selected$unit[wrong])), collapse = "', '"),
          "' but '", expected, "' is expected; none were loaded.",
          call. = FALSE
        )
        return(data.frame())
      }
    }
    value <- suppressWarnings(as.numeric(selected$forecast_value))
    keep <- !is.na(selected$forecast_datetime) &
      !is.na(selected$reference_datetime) & is.finite(value)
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
    out <- out[order(out$timeseries_id, out$issue_datetime, out$datetime), , drop = FALSE]
    out <- out[
      !duplicated(out[c("timeseries_id", "issue_datetime", "datetime")], fromLast = TRUE),
    ]
    rownames(out) <- NULL
  }
  out
}

# Unit the assignment expects from ECCC: its expected_unit, or kelvin when it
# applies the kelvin-to-Celsius offset. NA means no check.
eccc_prognos_expected_unit <- function(mapping) {
  expected <- mapping[["expected_unit"]]
  if (length(expected) == 1L && !is.na(expected) && nzchar(trimws(expected))) {
    return(trimws(expected))
  }
  multiplier <- as.numeric(mapping[["value_multiplier"]] %||% 1)
  offset <- as.numeric(mapping[["value_offset"]] %||% 0)
  if (isTRUE(all.equal(multiplier, 1)) && isTRUE(all.equal(offset, -273.15))) {
    return("K")
  }
  NA_character_
}

# Comparable form of a unit label: 'K', 'kelvin' -> 'k'; 'deg C', '°C',
# 'Celsius' -> 'c'; other labels lower-cased without spaces.
eccc_unit_key <- function(unit) {
  key <- tolower(gsub("[[:space:]]+", "", enc2utf8(as.character(unit))))
  key <- gsub("\u00b0|^deg|^degree(s)?", "", key)
  key[key %in% c("kelvin", "kelvins")] <- "k"
  key[key %in% c("celsius", "degc")] <- "c"
  key
}
