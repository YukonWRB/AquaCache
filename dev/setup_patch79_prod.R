# Register PROGNOS and WSC on production and create the 39 PROGNOS forecast
# series (13 Yukon stations x HRDPS, RDPS, GDPS). Run once, after patch 79.
#
# Default: CHECK ONLY. Runs read-only queries and lists what would be created.
# Run it with Rscript (sourcing it only defines the functions). Set APPLY to
# TRUE below, or run with --apply, to make the changes. The two
# adapter registrations commit first, each on its own. The series are then
# created in one transaction, so a failure there leaves no partial set.
# Everything can be rerun.
#
# This loads no forecasts (see dev/run_forecast_update.R) and no WSC visits.
#
# Credentials from ~/.Renviron: aquacacheHostProd, aquacachePort,
# aquacachePostgresUser, aquacachePostgresPass.

APPLY <- FALSE
DB_NAME <- "aquacache"
AQUACACHE_DIR <- "C:/Users/esniede/Documents/github/AquaCache"
MAX_DISTANCE_KM <- 10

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

setup_patch79_prod <- function(apply = FALSE) {
  if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")
  needed <- c(
    "aquacacheHostProd", "aquacachePort", "aquacachePostgresUser", "aquacachePostgresPass"
  )
  unset <- needed[!nzchar(Sys.getenv(needed))]
  if (length(unset)) stop("Not set in ~/.Renviron: ", paste(unset, collapse = ", "))

  pkgload::load_all(AQUACACHE_DIR, quiet = TRUE)
  # Defines prognos_yukon_stations() and prognos_workflow_sql(); runs nothing.
  source(file.path(AQUACACHE_DIR, "dev/setup_prognos_workflow_dev.R"), local = TRUE)
  stations <- prognos_yukon_stations()

  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = DB_NAME,
    host = Sys.getenv("aquacacheHostProd"),
    port = Sys.getenv("aquacachePort"),
    user = trimws(Sys.getenv("aquacachePostgresUser")),
    password = Sys.getenv("aquacachePostgresPass")
  )
  on.exit(DBI::dbDisconnect(con))
  message("PRODUCTION: ", DB_NAME, " on ", Sys.getenv("aquacacheHostProd"))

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
  checked <- check_prognos_stations(stations, found, MAX_DISTANCE_KM)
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
      paste0("Production is at patch ", patch, "; apply patch 79 first.")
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
    message("Checks passed. Nothing was changed. Set APPLY to TRUE to make the changes.")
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
  setup_patch79_prod(APPLY || "--apply" %in% commandArgs(trailingOnly = TRUE))
}
