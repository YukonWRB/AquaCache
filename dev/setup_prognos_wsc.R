# Register the ECCC PROGNOS and WSC field visit adapters, and create the 39
# PROGNOS forecast series (13 Yukon stations x HRDPS, RDPS, GDPS) with their
# adapters and continuous.forecast_timeseries rows. Needs patch 79.
#
#   Rscript dev/setup_prognos_wsc.R                        # check dev
#   Rscript dev/setup_prognos_wsc.R --apply                # set up dev
#   Rscript dev/setup_prognos_wsc.R --target=prod          # check production
#   Rscript dev/setup_prognos_wsc.R --target=prod --apply  # set up production
#
# Without --apply it only runs read-only queries: it compares the 13 hard-coded
# observation series with the database and lists what does not match.
# With --apply the two registrations commit first, each on its own
# (inst/patches/DEV_patch_prognos.R and DEV_patch_wsc_field_visits.R). The
# series are then created in one transaction, so a failure there leaves no
# partial set. Safe to rerun.
#
# These are site data and provider setup, so they are kept out of patch 79. The
# script loads no forecasts (dev/run_forecast_update.R) and no WSC visits
# (dev/wsc_dev_load.R).
#
# Credentials from ~/.Renviron: aquacacheHostDev and aquacachePortDev, or
# aquacacheHostProd and aquacachePort; aquacachePostgresUser, aquacachePostgresPass.

AQUACACHE_DIR <- "C:/Users/esniede/Documents/github/AquaCache"

# Station availability was verified against the live ECCC catalogue.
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
         source.z_id, TRUE, source.share_with, NULL,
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
             AND existing.timeseries_type = 'forecast'
         ), source.sensor_priority + 1),
         source.sub_location_id, NULL, source.timezone_daily_calc, FALSE,
         NULL, source.matrix_state_id,
         'forecast', FALSE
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
      value_offset = -273.15,
      expected_unit = "K"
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

  # Patch 79: series created as 'basic' before patch 79 become forecast series, and
  # each is described in continuous.forecast_timeseries (model and observed
  # series). The model is the PROGNOS post-processing of HRDPS, RDPS or GDPS
  # (public.models 'PROGNOS-HRDPS' etc., whose base_model_id is the raw model). Updating the type keeps the source adapter assignment.
  as_forecast <- vapply(series_notes, function(note) {
    sprintf(
      "UPDATE continuous.timeseries SET timeseries_type = 'forecast'
       WHERE note = %s AND timeseries_type = 'basic'",
      DBI::dbQuoteString(DBI::ANSI(), note)
    )
  }, character(1L))
  describe_series <- vapply(seq_len(nrow(stations)), function(i) {
    sprintf(
      "INSERT INTO continuous.forecast_timeseries (
         timeseries_id, model_id, observed_timeseries_id
       )
       SELECT t.timeseries_id, m.model_id, %d
       FROM continuous.timeseries t
       JOIN public.models m ON lower(m.model_code) = lower('PROGNOS-' || %s)
       WHERE t.note = %s
       ON CONFLICT (timeseries_id) DO UPDATE
       SET model_id = EXCLUDED.model_id,
           observed_timeseries_id = EXCLUDED.observed_timeseries_id",
      stations$observation_timeseries_id[[i]],
      DBI::dbQuoteString(DBI::ANSI(), stations$model[[i]]),
      DBI::dbQuoteString(DBI::ANSI(), series_notes[[i]])
    )
  }, character(1L))

  c(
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
      as_forecast,
      paste0("as_forecast_", stations$model, "_", stations$observation_timeseries_id)
    ),
    setNames(
      configuration,
      paste0("assign_", stations$model, "_", stations$observation_timeseries_id)
    ),
    setNames(
      describe_series,
      paste0("describe_", stations$model, "_", stations$observation_timeseries_id)
    )
  )
}

# Compare the hard-coded observation series with what the database holds.
# `found` has one row per series found; returns `stations` plus `problem`.
check_prognos_stations <- function(stations, found, max_distance_km) {
  found <- found[match(stations$observation_timeseries_id, found$timeseries_id), ]
  rad <- pi / 180
  a <- sin((found$latitude - stations$latitude) * rad / 2)^2 +
    cos(stations$latitude * rad) * cos(found$latitude * rad) *
      sin((found$longitude - stations$longitude) * rad / 2)^2
  stations$location_name <- found$name
  stations$param_name <- found$param_name
  stations$distance_km <- round(2 * 6371 * asin(sqrt(a)), 1)
  stations$problem <- ifelse(
    is.na(found$timeseries_id), "series not found",
    ifelse(
      is.na(found$param_name) | tolower(found$param_name) != "temperature, air",
      "not air temperature",
      ifelse(
        is.na(found$timeseries_type) | found$timeseries_type != "basic",
        "not an observation series",
        ifelse(
          is.na(stations$distance_km) | stations$distance_km > max_distance_km,
          "too far from the PROGNOS station", ""
        )
      )
    )
  )
  stations
}

setup_prognos_wsc <- function(
  target = c("dev", "prod"),
  apply = FALSE,
  db_name = "aquacache",
  max_distance_km = 10
) {
  target <- match.arg(target)
  if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")
  host <- if (target == "prod") "aquacacheHostProd" else "aquacacheHostDev"
  port <- if (target == "prod") "aquacachePort" else "aquacachePortDev"
  needed <- c(host, port, "aquacachePostgresUser", "aquacachePostgresPass")
  unset <- needed[!nzchar(Sys.getenv(needed))]
  if (length(unset)) stop("Not set in ~/.Renviron: ", paste(unset, collapse = ", "))
  if (
    target == "dev" &&
      identical(
        tolower(trimws(Sys.getenv("aquacacheHostDev"))),
        tolower(trimws(Sys.getenv("aquacacheHostProd")))
      )
  ) {
    stop("aquacacheHostDev is the production host; not connecting.")
  }

  pkgload::load_all(AQUACACHE_DIR, quiet = TRUE)
  stations <- prognos_yukon_stations()
  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = db_name,
    host = Sys.getenv(host),
    port = Sys.getenv(port),
    user = trimws(Sys.getenv("aquacachePostgresUser")),
    password = Sys.getenv("aquacachePostgresPass")
  )
  on.exit(DBI::dbDisconnect(con))
  message(if (target == "prod") "PRODUCTION: " else "Dev: ", db_name)

  # ---- Checks, read-only ----
  DBI::dbExecute(con, "SET default_transaction_read_only = on")
  patch <- DBI::dbGetQuery(
    con,
    "SELECT version FROM information.version_info WHERE item = 'Last patch number'"
  )$version
  patch <- suppressWarnings(as.integer(patch))
  found <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT t.timeseries_id, t.timeseries_type, p.param_name, l.name,
              l.latitude::float8 AS latitude, l.longitude::float8 AS longitude
       FROM continuous.timeseries t
       JOIN public.locations l USING (location_id)
       JOIN public.parameters p USING (parameter_id)
       WHERE t.timeseries_id IN (%s)",
      paste(stations$observation_timeseries_id, collapse = ", ")
    )
  )
  checked <- check_prognos_stations(stations, found, max_distance_km)
  print(
    checked[c(
      "station_name", "observation_timeseries_id", "location_name",
      "param_name", "distance_km", "problem"
    )],
    row.names = FALSE
  )
  existing <- DBI::dbGetQuery(
    con,
    "SELECT count(*)::int AS n FROM continuous.timeseries
     WHERE note LIKE 'ECCC PROGNOS % AirTemp forecast series;%'"
  )$n
  message("PROGNOS series already present: ", existing, " of ", 3L * nrow(stations))

  blockers <- c(
    if (length(patch) != 1L || is.na(patch) || patch < 79L) {
      paste0("The database is at patch ", patch, "; apply patch 79 first.")
    },
    if (any(nzchar(checked$problem))) {
      "Some observation series do not match their station. Correct the ids first."
    }
  )
  if (length(blockers)) {
    if (apply) stop(paste(blockers, collapse = "\n"))
    message("Not ready:\n- ", paste(blockers, collapse = "\n- "))
    return(invisible(FALSE))
  }
  if (!apply) {
    message("Checks passed. Nothing was changed. Add --apply to make the changes.")
    return(invisible(TRUE))
  }

  # ---- Changes ----
  DBI::dbExecute(con, "SET default_transaction_read_only = off")
  for (file in c("DEV_patch_prognos.R", "DEV_patch_wsc_field_visits.R")) {
    source(file.path(AQUACACHE_DIR, "inst/patches", file), local = TRUE)
  }
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    for (statement in prognos_workflow_sql()) DBI::dbExecute(con, statement)
    made <- DBI::dbGetQuery(
      con,
      "SELECT count(*)::int AS n
       FROM continuous.timeseries_source_adapters a
       JOIN continuous.timeseries t USING (timeseries_id)
       JOIN continuous.forecast_timeseries f USING (timeseries_id)
       WHERE a.source_fx = 'downloadECCCPrognos' AND a.active
         AND t.timeseries_type = 'forecast'
         AND t.note LIKE 'ECCC PROGNOS % AirTemp forecast series;%'"
    )$n
    if (made != 3L * nrow(stations)) {
      stop("Expected ", 3L * nrow(stations), " PROGNOS series, found ", made, ". Rolled back.")
    }
  })
  message("Committed: both adapters registered and ", 3L * nrow(stations), " PROGNOS series set up.")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  unknown <- args[!args %in% c("--apply", "--target=dev", "--target=prod")]
  if (length(unknown)) stop("Unknown argument: ", paste(unknown, collapse = ", "))
  setup_prognos_wsc(
    target = if ("--target=prod" %in% args) "prod" else "dev",
    apply = "--apply" %in% args
  )
}
