# Development-only SQL configuration for the ECCC PROGNOS workflow.
#
# This script creates no schemas, tables, columns, or indexes. It registers the
# downloader in AquaCache's existing source-adapter catalogue and assigns every
# available Yukon PROGNOS site to its existing hourly ECCC air-temperature
# series. Station availability was verified against the live ECCC catalogue.

apply_changes <- TRUE

prognos_yukon_stations <- function() {
  data.frame(
    observation_timeseries_id = c(529, 1727, 545, 497, 505, 1838, 553, 561, 1655, 1666, 537, 513, 489),
    station_name = c(
      "Beaver Creek", "Burwash Landing", "Carmacks", "Dawson City", "Faro",
      "Macmillan Pass", "Mayo", "Old Crow", "Pelly Ranch", "Rock River",
      "Teslin", "Watson Lake", "Whitehorse"
    ),
    prognos_station_id = c(
      "1748", "1478", "3587", "3444", "1809", "3436", "1582",
      "3691", "6052", "3483", "3568", "1640", "3288"
    ),
    iata_id = c(
      "CYXQ", "CYDB", "CXCK", "CWON", "CZFA", "CWNV", "CYMA",
      "CZOC", "CCPY", "CWRR", "CWZW", "CYQH", "CVXY"
    ),
    wmo_id = c(
      NA, "71001", "71039", "71966", NA, "71990", "71965",
      "71044", "73013", "71506", "71045", NA, "71773"
    ),
    longitude = c(
      -140.87, -139.05, -136.20, -139.13, -133.37, -130.03, -135.87,
      -139.85, -137.30, -136.22, -132.73, -128.82, -135.10
    ),
    latitude = c(
      62.42, 61.37, 62.12, 64.05, 62.20, 63.25, 63.62,
      67.57, 62.83, 66.98, 60.17, 60.12, 60.73
    ),
    stringsAsFactors = FALSE
  )
}

prognos_yukon_configurations <- function() {
  stations <- prognos_yukon_stations()
  configurations <- stations[rep(seq_len(nrow(stations)), each = 3L), , drop = FALSE]
  configurations$model <- rep(c("HRDPS", "RDPS", "GDPS"), nrow(stations))
  rownames(configurations) <- NULL
  configurations
}

prognos_workflow_sql <- function() {
  stations <- prognos_yukon_configurations()
  series_notes <- paste0(
    "ECCC PROGNOS ",
    stations$model,
    " AirTemp forecast series; source observation timeseries_id ",
    stations$observation_timeseries_id,
    "."
  )
  create_series <- vapply(seq_len(nrow(stations)), function(i) {
    station <- stations[i, , drop = FALSE]
    note <- series_notes[[i]]
    sprintf(
      "INSERT INTO continuous.timeseries (
         parameter_id, media_id, aggregation_type_id, start_datetime,
         end_datetime, note, record_rate, location_id, z_id, active,
         share_with, default_owner, sensor_priority, sub_location_id,
         private_expiry, timezone_daily_calc, sync_remote,
         default_data_sharing_agreement_id, matrix_state_id, timeseries_type,
         default_show
       )
       SELECT
         source.parameter_id, source.media_id, source.aggregation_type_id,
         CURRENT_TIMESTAMP, NULL, %s, source.record_rate, source.location_id,
         source.z_id, TRUE, source.share_with, source.default_owner,
         COALESCE((
           SELECT max(existing.sensor_priority) + 1
           FROM continuous.timeseries existing
           WHERE existing.location_id = source.location_id
             AND existing.parameter_id = source.parameter_id
             AND existing.aggregation_type_id = source.aggregation_type_id
             AND existing.media_id = source.media_id
             AND existing.matrix_state_id IS NOT DISTINCT FROM source.matrix_state_id
             AND existing.record_rate IS NOT DISTINCT FROM source.record_rate
             AND existing.z_id IS NOT DISTINCT FROM source.z_id
             AND existing.sub_location_id IS NOT DISTINCT FROM source.sub_location_id
             AND existing.timeseries_type = source.timeseries_type
         ), source.sensor_priority + 1),
         source.sub_location_id, NULL, source.timezone_daily_calc, FALSE,
         source.default_data_sharing_agreement_id, source.matrix_state_id,
         'basic', FALSE
       FROM continuous.timeseries source
       WHERE source.timeseries_id = %d
         AND NOT EXISTS (
           SELECT 1 FROM continuous.timeseries existing WHERE existing.note = %s
         )",
      DBI::dbQuoteString(DBI::ANSI(), note),
      station$observation_timeseries_id,
      DBI::dbQuoteString(DBI::ANSI(), note)
    )
  }, character(1L))
  remove_configuration <- vapply(seq_len(nrow(stations)), function(i) {
    sprintf(
      "DELETE FROM continuous.timeseries_source_adapters
       WHERE source_fx = 'downloadECCCPrognos'
         AND timeseries_id = (
           SELECT timeseries_id FROM continuous.timeseries WHERE note = %s
         )",
      DBI::dbQuoteString(DBI::ANSI(), series_notes[[i]])
    )
  }, character(1L))
  configuration <- vapply(seq_len(nrow(stations)), function(i) {
    station <- stations[i, , drop = FALSE]
    note <- series_notes[[i]]
    args <- list(
      model = station$model,
      variable = "AirTemp",
      prognos_station_id = station$prognos_station_id,
      iata_id = station$iata_id,
      wmo_id = if (is.na(station$wmo_id)) NULL else station$wmo_id,
      longitude = station$longitude,
      latitude = station$latitude,
      max_distance_km = 10,
      value_multiplier = 1,
      value_offset = -273.15
    )
    json <- jsonlite::toJSON(args, auto_unbox = TRUE, null = "null")
    sprintf(
      "INSERT INTO continuous.timeseries_source_adapters (
         timeseries_id, source_fx, source_fx_args, fetch_priority,
         synchronize_priority, active, note
       ) SELECT
         timeseries_id, 'downloadECCCPrognos', %s::jsonb, 50, 50, TRUE, %s
       FROM continuous.timeseries WHERE note = %s",
      DBI::dbQuoteString(DBI::ANSI(), json),
      DBI::dbQuoteString(
        DBI::ANSI(),
        paste0(
          station$station_name,
          " ",
          station$model,
          " AirTemp; Kelvin converted to degrees Celsius."
        )
      ),
      DBI::dbQuoteString(DBI::ANSI(), note)
    )
  }, character(1L))

  c(
    register_adapter = "
      INSERT INTO public.source_adapter_capabilities (
        source_fx, data_domain, adapter_kind, enabled, note
      ) VALUES (
        'downloadECCCPrognos', 'continuous', 'standard', TRUE,
        'ECCC PROGNOS station forecasts written to continuous.forecasts.'
      )
      ON CONFLICT (source_fx, data_domain) DO UPDATE
      SET adapter_kind = EXCLUDED.adapter_kind,
          enabled = EXCLUDED.enabled,
          note = EXCLUDED.note",
    remove_observation_assignments = sprintf("
      DELETE FROM continuous.timeseries_source_adapters
      WHERE source_fx = 'downloadECCCPrognos'
        AND timeseries_id IN (%s)", paste(unique(stations$observation_timeseries_id), collapse = ", ")),
    setNames(
      create_series,
      paste0("create_series_", stations$model, "_", stations$observation_timeseries_id)
    ),
    setNames(
      remove_configuration,
      paste0("remove_assignment_", stations$model, "_", stations$observation_timeseries_id)
    ),
    setNames(
      configuration,
      paste0("assign_", stations$model, "_", stations$observation_timeseries_id)
    )
  )
}

connect_prognos_dev_admin <- function() {
  renviron <- file.path(path.expand("~"), ".Renviron")
  if (file.exists(renviron)) readRenviron(renviron)
  migration_user <- Sys.getenv("aquacachePostgresUser")
  migration_password <- Sys.getenv("aquacachePostgresPass")
  if (!nzchar(migration_user) || !nzchar(migration_password)) {
    migration_user <- Sys.getenv("aquacacheAdminUser")
    migration_password <- Sys.getenv("aquacacheAdminPass")
  }
  DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = Sys.getenv("aquacacheName"),
    host = Sys.getenv("aquacacheHostDev"),
    port = Sys.getenv("aquacachePortDev"),
    user = migration_user,
    password = migration_password
  )
}

apply_prognos_workflow_dev <- function(apply = TRUE) {
  con <- connect_prognos_dev_admin()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbBegin(con)
  on.exit(try(DBI::dbRollback(con), silent = TRUE), add = TRUE)
  for (statement in prognos_workflow_sql()) DBI::dbExecute(con, statement)
  configured <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id, source_fx, source_fx_args, active
     FROM continuous.timeseries_source_adapters
     WHERE source_fx = 'downloadECCCPrognos'
     ORDER BY timeseries_id"
  )
  print(configured, row.names = FALSE)
  if (apply) {
    DBI::dbCommit(con)
    message("Configured PROGNOS in existing development-database tables.")
  } else {
    DBI::dbRollback(con)
    message("Validated PROGNOS SQL and rolled it back.")
  }
  invisible(configured)
}

if (sys.nframe() == 0L) apply_prognos_workflow_dev(apply_changes)
