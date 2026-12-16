# Unnumbered provider setup for PostgreSQL databases at Patch 76 or later.
# Run by dev/setup_prognos_wsc.R on dev and production, or source it with a postgres
# connection named con.
# This registers the adapter and its arguments without creating series assignments.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("DEV_patch_prognos requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying DEV_patch_prognos.")
  }

  user <- function(
    name,
    label,
    help,
    type = "character",
    default = NULL,
    choices = NULL,
    advanced = FALSE
  ) {
    AquaCache::sourceAdapterArgument(
      name,
      "user",
      help,
      label = label,
      value_type = type,
      control = if (!is.null(choices)) {
        "select"
      } else if (type == "numeric") {
        "numeric"
      } else {
        "text"
      },
      default = default,
      choices = choices,
      advanced = advanced
    )
  }
  updates <- list(
    user(
      "model",
      "PROGNOS model",
      "Forecast model used for this series.",
      default = "HRDPS",
      choices = c("HRDPS", "RDPS", "GDPS")
    ),
    user(
      "variable",
      "Forecast variable",
      "Use the variable code published by GeoMet.",
      default = "AirTemp"
    ),
    user(
      "prognos_station_id",
      "PROGNOS station ID",
      "Numeric station identifier published in the GeoMet forecast record."
    ),
    user(
      "iata_id",
      "Airport or station code",
      "Optional alternative station identifier.",
      advanced = TRUE
    ),
    user(
      "wmo_id",
      "WMO station ID",
      "Optional alternative station identifier.",
      advanced = TRUE
    ),
    user(
      "data_provider",
      "Station data provider",
      "When using an alternate identifier, MSC selects Canadian station codes first.",
      advanced = TRUE
    ),
    user(
      "longitude",
      "Station longitude",
      "Longitude used to restrict and validate station matching.",
      type = "numeric",
      advanced = TRUE
    ),
    user(
      "latitude",
      "Station latitude",
      "Latitude used to restrict and validate station matching.",
      type = "numeric",
      advanced = TRUE
    ),
    user(
      "max_distance_km",
      "Maximum station distance (km)",
      "Maximum distance for station matching when coordinates are supplied.",
      type = "numeric",
      default = 10,
      advanced = TRUE
    ),
    user(
      "value_multiplier",
      "Value multiplier",
      "Multiplier applied before saving forecast values.",
      type = "numeric",
      default = 1,
      advanced = TRUE
    ),
    user(
      "value_offset",
      "Value offset",
      "Offset applied after the multiplier. For Kelvin to Celsius use -273.15.",
      type = "numeric",
      default = 0,
      advanced = TRUE
    ),
    user(
      "expected_unit",
      "Expected provider unit",
      "Unit ECCC must send values in, checked before conversion (e.g. K). Values in another unit are not loaded. Left empty, a -273.15 offset implies K.",
      advanced = TRUE
    )
  )

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    last_patch <- suppressWarnings(as.integer(last_patch))
    if (length(last_patch) != 1L || is.na(last_patch) || last_patch < 76L) {
      stop("DEV_patch_prognos requires database Patch 76 or later.")
    }

    # Preserve existing settings, including whether the adapter is enabled.
    DBI::dbExecute(
      con,
      "INSERT INTO public.source_adapter_capabilities AS capabilities (
         source_fx, data_domain, adapter_kind, enabled, note, forecast_update_fx
       ) VALUES (
         'downloadECCCPrognos', 'continuous', 'standard', TRUE,
         'ECCC PROGNOS station forecasts written to continuous.forecasts.',
         'updateECCCPrognos'
       )
       ON CONFLICT (source_fx, data_domain) DO UPDATE
       SET forecast_update_fx = EXCLUDED.forecast_update_fx
       WHERE capabilities.forecast_update_fx IS DISTINCT FROM EXCLUDED.forecast_update_fx"
    )

    capability <- AquaCache::getSourceAdapterCapabilities(
      con,
      source_fx = "downloadECCCPrognos",
      data_domain = "continuous",
      enabled_only = FALSE
    )
    arguments <- capability$argument_schema[[1L]]$arguments
    names(arguments) <- vapply(arguments, function(argument) argument$name, character(1))
    arguments[vapply(updates, function(argument) argument$name, character(1))] <- updates
    AquaCache::registerSourceAdapterArguments(
      con,
      source_fx = "downloadECCCPrognos",
      data_domain = "continuous",
      arguments = unname(arguments)
    )
  })

  message("DEV_patch_prognos applied. The ECCC PROGNOS adapter and argument metadata are registered.")
})
