# Patch 79: WSC field data links, organization codes, forecast models and
# forecast timeseries, and station asset lifecycle metadata.
#
# Consolidates the staged development patches into one numbered patch:
#
# WSC field data (replaces the withdrawn draft "patch 76" in
# inst/patches/dev_patch_revert.R and the ad hoc steps in dev/wsc_dev_load.R)
#  - discrete.cross_sections.field_visit_id: optional link to the field visit
#  - continuous.rating_curves.source_system / source_curve_id: identify curves
#    imported from an external system (e.g. WSC rating table "18.00"), unique
#    per location, so re-downloads match on an id instead of description text
#  - public.source_adapter_capabilities: registers downloadWSCFieldVisits, so
#    samples loaded by wscWriteToAC() carry WSC's measurement id
#
# Station asset lifecycle metadata (the "Station Metadata Asset Lifecycle
# Management" workbook; was inst/patches/dev_patch_lifecycle.R, rebased onto
# patches 72-78: instrument_models.make_id already exists since patch 74)
#  - instruments.instruments: note, purchase_reference, optional serial_no
#  - instruments.instrument_costs: itemized cost lines per instrument
#  - instruments.instrument_documents: links instruments to files.documents
#  - instruments.instrument_models: type link and model catalogue specs
#  - instruments.instrument_types: generic asset types (antenna, battery, ...)
#  - public.locations_metadata_instruments: activation interval/window
#  - public.locations_metadata_instrument_timeseries: standing correction method
#  - continuous.transmission_timeseries_mappings: publish-direct flag and note
#  - public.locations: date established/discontinued, major/sub drainage
#  - public.location_associations: links between stations, including external
#
# Organizations
#  - public.organizations.organization_code: optional, unique short code
#    (acronym) that is more stable than the name; existing rows start with
#    their name as the code, to be replaced by hand
#
# Forecast models and forecast timeseries
#  - public.models: catalogue of forecast (and later raster) models; seeded
#    with ECCC HRDPS, RDPS and GDPS, and the PROGNOS post-processed versions
#    of each (PROGNOS-HRDPS etc.), linked to the raw model by base_model_id
#  - continuous.timeseries_types 'forecast', which keeps its source adapter,
#    record rate and active flag (compound series behave as before)
#  - continuous.forecast_timeseries: model, observed series and retention for
#    each forecast timeseries
#  - continuous.forecasts keeps every issue and ensemble member: key
#    (timeseries_id, issue_datetime, datetime, member), member 0 for
#    deterministic or control
#  - continuous.forecasts_latest: newest unexpired issue for each valid time
#  - continuous.forecasts accepts values only for forecast timeseries
#  - as in measurements_continuous: value is required, period records each
#    value's support period (the series' record rate unless set), and
#    triggers keep each forecast series' start/end datetimes and
#    last_new_data in step with its stored values
#  - drops the unused quantile columns (min, q10, q25, q50, q75, q90, max)
#  - expiry_datetime: valid time plus the series' retention (two weeks by
#    default) unless the writer sets it; a statement trigger deletes expired
#    rows after each write, replacing the fixed two-week cleanup
#  - forecasts are no longer audit-logged (reloadable, high-volume output)
#  - public.source_adapter_capabilities: registers downloadECCCPrognos, with
#    updateECCCPrognos as its forecast updater
#  - PROGNOS air temperature series for 13 Yukon stations x HRDPS, RDPS and
#    GDPS, each tied to the station's observed series. A station without a
#    clear match in this database is skipped and reported.
# No forecasts are loaded here: schedule dev/run_forecast_update.R for that.
#
# Every step checks the catalogue first, so the patch also applies cleanly to a
# development database that already received some of the draft changes.
#
# Source with a postgres connection named con. Use a fresh connection with
# AquaConnect(check = FALSE) when reviewing and running this file manually.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("Patch 79 requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying Patch 79.")
  }

  exists_column <- function(schema, table, column) {
    isTRUE(DBI::dbGetQuery(
      con,
      "SELECT EXISTS (
         SELECT 1 FROM information_schema.columns
         WHERE table_schema = $1 AND table_name = $2 AND column_name = $3
       ) AS found",
      params = list(schema, table, column)
    )$found)
  }
  exists_constraint <- function(qualified_table, name) {
    isTRUE(DBI::dbGetQuery(
      con,
      "SELECT EXISTS (
         SELECT 1 FROM pg_constraint
         WHERE conrelid = to_regclass($1) AND conname = $2
       ) AS found",
      params = list(qualified_table, name)
    )$found)
  }
  exists_table <- function(qualified_table) {
    isTRUE(DBI::dbGetQuery(
      con,
      "SELECT to_regclass($1) IS NOT NULL AS found",
      params = list(qualified_table)
    )$found)
  }
  comment_on <- function(target, text) {
    DBI::dbExecute(
      con,
      paste0("COMMENT ON ", target, " IS ", DBI::dbQuoteString(con, text))
    )
  }

  # Copy table (and identity sequence) privileges from an existing sibling
  # table, so new tables get the same role grants as the tables beside them.
  copy_grants <- function(from_table, to_table, to_sequence = NULL) {
    grants <- DBI::dbGetQuery(
      con,
      "SELECT CASE WHEN acl.grantee = 0 THEN 'PUBLIC'
                   ELSE quote_ident(pg_get_userbyid(acl.grantee)) END AS grantee,
              acl.privilege_type, acl.is_grantable
       FROM pg_class c, LATERAL aclexplode(c.relacl) acl
       WHERE c.oid = to_regclass($1)
         AND acl.grantee <> c.relowner",
      params = list(from_table)
    )
    for (i in seq_len(nrow(grants))) {
      DBI::dbExecute(
        con,
        paste0(
          "GRANT ", grants$privilege_type[[i]], " ON TABLE ", to_table,
          " TO ", grants$grantee[[i]],
          if (grants$is_grantable[[i]]) " WITH GRANT OPTION" else ""
        )
      )
    }
    if (!is.null(to_sequence)) {
      writers <- unique(grants$grantee[grants$privilege_type == "INSERT"])
      for (grantee in writers) {
        DBI::dbExecute(
          con,
          paste0("GRANT USAGE, SELECT ON SEQUENCE ", to_sequence, " TO ", grantee)
        )
      }
    }
  }

  # Standard modified / modified_by / audit triggers used across the schema.
  add_standard_triggers <- function(schema, table) {
    qualified <- paste0(schema, ".", table)
    DBI::dbExecute(
      con,
      paste0(
        "CREATE OR REPLACE TRIGGER update_modify_time BEFORE UPDATE ON ", qualified,
        " FOR EACH ROW EXECUTE FUNCTION public.update_modified()"
      )
    )
    DBI::dbExecute(
      con,
      paste0(
        "CREATE OR REPLACE TRIGGER trg_user_audit BEFORE UPDATE ON ", qualified,
        " FOR EACH ROW EXECUTE FUNCTION public.user_modified()"
      )
    )
    DBI::dbExecute(
      con,
      paste0(
        "CREATE OR REPLACE TRIGGER audit_", table,
        "_trigger AFTER INSERT OR UPDATE OR DELETE ON ", qualified,
        " FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func()"
      )
    )
  }

  # Source adapters for ECCC PROGNOS forecasts and WSC field visits. Existing rows
  # keep their settings, including whether the adapter is enabled. No timeseries
  # or sample series is assigned here.
  register_adapters <- function() {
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

    DBI::dbExecute(
      con,
      "INSERT INTO public.source_adapter_capabilities (
         source_fx, data_domain, adapter_kind, enabled, note
       ) VALUES (
         'downloadWSCFieldVisits', 'discrete', 'standard', TRUE,
         'WSC wateroffice field visits (discharge and water level), loaded by wscWriteToAC().'
       )
       ON CONFLICT (source_fx, data_domain) DO NOTHING"
    )
    # Both arguments are supplied by the loading script, so clients show them as
    # read-only documentation rather than as settings for a sample series.
    AquaCache::registerSourceAdapterArguments(
      con,
      source_fx = "downloadWSCFieldVisits",
      data_domain = "discrete",
      arguments = list(
        AquaCache::sourceAdapterArgument(
          "stations",
          "runtime",
          "WSC station numbers (e.g. 09AC001), passed by the script that downloads the visits and saves them with wscWriteToAC(). Not for scheduled sample series."
        ),
        AquaCache::sourceAdapterArgument(
          "session",
          "environment",
          "WSC wateroffice partner login. When not supplied, wscSession() logs in with WS_USRNM and WS_PWD from the R environment."
        )
      )
    )
  }

  # Yukon stations with ECCC PROGNOS forecasts (checked against the live ECCC
  # catalogue). known_id is the hourly air temperature series on the Yukon
  # production database; it is only used if it fits the station (see below).
  prognos_stations <- data.frame(
    station_name = c(
      "Beaver Creek", "Burwash Landing", "Carmacks", "Dawson City", "Faro",
      "Macmillan Pass", "Mayo", "Old Crow", "Pelly Ranch", "Rock River",
      "Teslin", "Watson Lake", "Whitehorse"
    ),
    known_id = c(
      529, 1727, 545, 497, 505, 1838, 553, 561, 1655, 1666, 537, 513, 489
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

  # Observed series for one station: an air temperature series within 10 km.
  # The known id wins if it qualifies. Otherwise there must be exactly one
  # qualifying hourly ECCC series; with none or several this returns NA, so the
  # patch never guesses.
  match_observed_series <- function(station, candidates) {
    rad <- pi / 180
    a <- sin((candidates$latitude - station$latitude) * rad / 2)^2 +
      cos(station$latitude * rad) * cos(candidates$latitude * rad) *
        sin((candidates$longitude - station$longitude) * rad / 2)^2
    distance_km <- 2 * 6371 * asin(sqrt(a))
    near <- candidates[!is.na(distance_km) & distance_km <= 10, ]
    if (station$known_id %in% near$timeseries_id) {
      return(as.integer(station$known_id))
    }
    hourly <- near$timeseries_id[near$hourly_eccc]
    if (length(hourly) == 1L) as.integer(hourly) else NA_integer_
  }

  # Forecast series (HRDPS, RDPS and GDPS) for each station that has an observed
  # series. A forecast series that already has the PROGNOS adapter for the same
  # station and model is left as it is. Returns the names of skipped stations and
  # the number of series created.
  add_prognos_series <- function() {
    candidates <- DBI::dbGetQuery(
      con,
      "SELECT t.timeseries_id,
              l.latitude::float8 AS latitude, l.longitude::float8 AS longitude,
              EXISTS (
                SELECT 1 FROM continuous.timeseries_source_adapters a
                WHERE a.timeseries_id = t.timeseries_id AND a.active
                  AND a.source_fx = 'downloadECCCwx'
                  AND a.source_fx_args ->> 'interval' = 'hour'
              ) AS hourly_eccc
       FROM continuous.timeseries t
       JOIN public.locations l USING (location_id)
       JOIN public.parameters p USING (parameter_id)
       WHERE t.timeseries_type = 'basic'
         AND lower(p.param_name) = 'temperature, air'"
    )
    existing <- DBI::dbGetQuery(
      con,
      "SELECT COALESCE(a.source_fx_args ->> 'model', 'HRDPS') AS model,
              a.source_fx_args ->> 'prognos_station_id' AS prognos_station_id
       FROM continuous.timeseries_source_adapters a
       JOIN continuous.timeseries t USING (timeseries_id)
       WHERE a.source_fx = 'downloadECCCPrognos'
         AND t.timeseries_type = 'forecast'
         AND COALESCE(a.source_fx_args ->> 'variable', 'AirTemp') = 'AirTemp'"
    )
    skipped <- character()
    created <- 0L
    for (i in seq_len(nrow(prognos_stations))) {
      station <- prognos_stations[i, ]
      models <- setdiff(
        c("HRDPS", "RDPS", "GDPS"),
        existing$model[existing$prognos_station_id %in% station$prognos_station_id]
      )
      if (!length(models)) next
      observed <- match_observed_series(station, candidates)
      if (is.na(observed)) {
        skipped <- c(skipped, station$station_name)
        next
      }
      for (model in models) {
        # Same location, depth, parameter and sharing as the observed series.
        series <- DBI::dbGetQuery(
          con,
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
             CURRENT_TIMESTAMP, NULL, $2::text, source.record_rate, source.location_id,
             source.z_id, TRUE, source.share_with, NULL,
             COALESCE((
               SELECT max(other.sensor_priority) + 1
               FROM continuous.timeseries other
               WHERE other.location_id = source.location_id
                 AND other.parameter_id = source.parameter_id
                 AND other.aggregation_type_id = source.aggregation_type_id
                 AND other.media_id = source.media_id
                 AND other.matrix_state_id IS NOT DISTINCT FROM source.matrix_state_id
                 AND other.record_rate IS NOT DISTINCT FROM source.record_rate
                 AND other.z_id IS NOT DISTINCT FROM source.z_id
                 AND other.sub_location_id IS NOT DISTINCT FROM source.sub_location_id
                 AND other.timeseries_type = 'forecast'
             ), source.sensor_priority + 1),
             source.sub_location_id, NULL, source.timezone_daily_calc, FALSE,
             NULL, source.matrix_state_id, 'forecast', FALSE
           FROM continuous.timeseries source
           WHERE source.timeseries_id = $1::integer
           RETURNING timeseries_id",
          params = list(
            observed,
            paste0(
              "ECCC PROGNOS ", model,
              " AirTemp forecast series; source observation timeseries_id ",
              observed, "."
            )
          )
        )$timeseries_id
        args <- list(
          model = model,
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
        DBI::dbExecute(
          con,
          "INSERT INTO continuous.timeseries_source_adapters (
             timeseries_id, source_fx, source_fx_args, fetch_priority,
             synchronize_priority, active, note
           ) VALUES ($1, 'downloadECCCPrognos', $2::jsonb, 50, 50, TRUE, $3)",
          params = list(
            series,
            as.character(jsonlite::toJSON(args, auto_unbox = TRUE, null = "null")),
            paste0(
              station$station_name, " ", model,
              " AirTemp; Kelvin converted to degrees Celsius."
            )
          )
        )
        linked <- DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecast_timeseries (
             timeseries_id, model_id, observed_timeseries_id
           )
           SELECT $1::integer, model_id, $2::integer FROM public.models
           WHERE lower(model_code) = lower('PROGNOS-' || $3::text)",
          params = list(series, observed, model)
        )
        if (linked != 1L) {
          stop("Patch 79 expected one public.models row for PROGNOS-", model, ".")
        }
        created <- created + 1L
      }
    }
    list(created = created, skipped = skipped)
  }

  changed <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    if (length(last_patch) != 1L || !last_patch %in% c("78", "79")) {
      stop("Patch 79 requires a database at Patch 78.")
    }
    required <- DBI::dbGetQuery(
      con,
      "SELECT
         to_regclass('discrete.cross_sections') IS NOT NULL
         AND to_regclass('field.field_visits') IS NOT NULL
         AND to_regclass('continuous.rating_curves') IS NOT NULL
         AND to_regclass('public.source_adapter_capabilities') IS NOT NULL
         AND to_regclass('instruments.instrument_models') IS NOT NULL
         AND to_regclass('files.documents') IS NOT NULL
         AND to_regclass('continuous.transmission_timeseries_mappings') IS NOT NULL
         AND to_regclass('continuous.forecasts') IS NOT NULL
         AND to_regclass('audit.table_registry') IS NOT NULL
         AND to_regprocedure('audit.if_modified_func()') IS NOT NULL AS ok"
    )$ok
    if (!isTRUE(required)) {
      stop("Patch 79 is missing tables or functions from earlier patches.")
    }

    # Every step below checks the catalogue first, so a database already at
    # Patch 79 picks up any additions made to this patch since it was applied.
    {
      # ==== WSC field data ==================================================

      # --- discrete.cross_sections.field_visit_id -------------------------
      # Nullable, like discrete.samples.field_visit_id: existing cross sections
      # have no known visit, and deleting a visit keeps its cross sections.
      if (!exists_column("discrete", "cross_sections", "field_visit_id")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE discrete.cross_sections
             ADD COLUMN field_visit_id INTEGER
               REFERENCES field.field_visits(field_visit_id)
               ON DELETE SET NULL ON UPDATE CASCADE"
        )
      }
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS cross_sections_field_visit_id_idx
           ON discrete.cross_sections (field_visit_id)"
      )
      comment_on(
        "COLUMN discrete.cross_sections.field_visit_id",
        "Optional field visit during which the cross section was measured."
      )

      # --- continuous.rating_curves source identity -----------------------
      if (!exists_column("continuous", "rating_curves", "source_system")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.rating_curves
             ADD COLUMN source_system TEXT,
             ADD COLUMN source_curve_id TEXT"
        )
      }
      if (!exists_constraint("continuous.rating_curves", "rating_curves_source_pair_chk")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.rating_curves
             ADD CONSTRAINT rating_curves_source_pair_chk CHECK (
               (source_system IS NULL AND source_curve_id IS NULL) OR
               (btrim(source_system) <> '' AND btrim(source_curve_id) <> '')
             )"
        )
      }
      # Curves loaded by wscWriteToAC() before this patch carry their WSC
      # table number only in the description. Tag each one that is unique
      # for its location; leave any duplicates for manual review.
      DBI::dbExecute(
        con,
        "WITH wsc AS (
           SELECT curve_id, location_id,
                  substring(description FROM '^WSC rating table (.+)$') AS table_no
           FROM continuous.rating_curves
           WHERE source_system IS NULL
             AND description ~ '^WSC rating table .+$'
         ), single AS (
           SELECT min(curve_id) AS curve_id, table_no
           FROM wsc GROUP BY location_id, table_no HAVING count(*) = 1
         )
         UPDATE continuous.rating_curves rc
         SET source_system = 'WSC wateroffice', source_curve_id = single.table_no
         FROM single
         WHERE rc.curve_id = single.curve_id
           AND NOT EXISTS (
             SELECT 1 FROM continuous.rating_curves other
             WHERE other.location_id = rc.location_id
               AND other.source_system = 'WSC wateroffice'
               AND other.source_curve_id = single.table_no
           )"
      )
      DBI::dbExecute(
        con,
        "CREATE UNIQUE INDEX IF NOT EXISTS rating_curves_source_uidx
           ON continuous.rating_curves (location_id, source_system, source_curve_id)
           WHERE source_system IS NOT NULL"
      )
      comment_on(
        "COLUMN continuous.rating_curves.source_system",
        "External system the curve was imported from, e.g. 'WSC wateroffice'. NULL for curves developed in AquaCache."
      )
      comment_on(
        "COLUMN continuous.rating_curves.source_curve_id",
        "Identifier of the curve in source_system, e.g. the WSC rating table number '18.00'. Unique per location and source."
      )

      # ==== Organization codes =============================================

      # A short, stable code (usually an acronym) for each organization, so
      # code and configuration can refer to 'ECCC' or 'WSC' instead of a name
      # that may be reworded. Optional, so existing code that adds organizations
      # by name keeps working.
      new_codes <- !exists_column("public", "organizations", "organization_code")
      DBI::dbExecute(
        con,
        "ALTER TABLE public.organizations ADD COLUMN IF NOT EXISTS organization_code TEXT"
      )
      # Existing organizations start with their name as the code, to be
      # replaced by hand with an acronym later. Only done when the column is
      # added: a rerun leaves organizations without a code alone. A name that differs from
      # another only by case gets a numbered suffix to stay unique.
      orgs <- DBI::dbGetQuery(
        con,
        "SELECT organization_id, name FROM public.organizations
         WHERE organization_code IS NULL ORDER BY organization_id"
      )
      if (!new_codes) orgs <- orgs[0, ]
      used <- tolower(DBI::dbGetQuery(
        con,
        "SELECT organization_code FROM public.organizations
         WHERE organization_code IS NOT NULL"
      )$organization_code)
      generated_codes <- character()
      for (i in seq_len(nrow(orgs))) {
        base <- trimws(orgs$name[[i]])
        code <- base
        k <- 2L
        while (tolower(code) %in% used) {
          code <- paste0(base, "-", k)
          k <- k + 1L
        }
        used <- c(used, tolower(code))
        DBI::dbExecute(
          con,
          "UPDATE public.organizations SET organization_code = $1 WHERE organization_id = $2",
          params = list(code, orgs$organization_id[[i]])
        )
        generated_codes[[orgs$name[[i]]]] <- code
      }
      DBI::dbExecute(
        con,
        "ALTER TABLE public.organizations ALTER COLUMN organization_code DROP NOT NULL"
      )
      if (!exists_constraint("public.organizations", "organizations_code_chk")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE public.organizations
             ADD CONSTRAINT organizations_code_chk CHECK (
               organization_code = btrim(organization_code)
               AND organization_code <> ''
             )"
        )
      }
      DBI::dbExecute(
        con,
        "CREATE UNIQUE INDEX IF NOT EXISTS organizations_code_uidx
           ON public.organizations (lower(organization_code))"
      )
      comment_on(
        "COLUMN public.organizations.organization_code",
        "Short, stable code for the organization, usually its acronym (e.g. 'ECCC', 'WSC', 'YG'). Optional; unique regardless of case. Where set, use it rather than name to refer to an organization in code or configuration."
      )
      comment_on(
        "COLUMN public.organizations.name",
        "Full name of the organization. May be reworded; refer to organizations by organization_code where one is set."
      )

      # ==== Forecast models (public.models) =================================

      # A catalogue of the models that produce forecasts (and, later, raster
      # series). In public so continuous and spatial tables can both use it.
      # Draft versions of this patch put it in a 'model' schema: move it.
      if (exists_table("model.models") && !exists_table("public.models")) {
        DBI::dbExecute(con, "ALTER TABLE model.models SET SCHEMA public")
        DBI::dbExecute(
          con,
          "UPDATE audit.table_registry SET schema_name = 'public'
           WHERE schema_name = 'model' AND table_name = 'models'"
        )
      }
      DBI::dbExecute(con, "DROP SCHEMA IF EXISTS model")

      new_models <- !exists_table("public.models")
      DBI::dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS public.models (
           model_id INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
           model_code TEXT NOT NULL CHECK (btrim(model_code) <> ''),
           name TEXT NOT NULL CHECK (btrim(name) <> ''),
           name_fr TEXT,
           model_kind TEXT NOT NULL DEFAULT 'numerical weather prediction'
             CHECK (model_kind IN (
               'numerical weather prediction', 'hydrological', 'hydraulic',
               'statistical', 'machine learning', 'reanalysis', 'analysis', 'other'
             )),
           provider_organization_id INTEGER
             REFERENCES public.organizations(organization_id)
             ON UPDATE CASCADE ON DELETE SET NULL,
           is_ensemble BOOLEAN NOT NULL DEFAULT FALSE,
           ensemble_members INTEGER CHECK (ensemble_members > 0),
           spatial_resolution_m NUMERIC CHECK (spatial_resolution_m > 0),
           domain TEXT,
           output_interval INTERVAL CHECK (output_interval > INTERVAL '0'),
           forecast_horizon INTERVAL CHECK (forecast_horizon > INTERVAL '0'),
           run_interval INTERVAL CHECK (run_interval > INTERVAL '0'),
           url TEXT,
           description TEXT,
           note TEXT,
           created_by TEXT NOT NULL DEFAULT CURRENT_USER,
           modified_by TEXT,
           created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
           modified TIMESTAMPTZ,
           CONSTRAINT models_ensemble_members_chk CHECK (
             is_ensemble OR ensemble_members IS NULL
           )
         )"
      )
      DBI::dbExecute(
        con,
        "CREATE UNIQUE INDEX IF NOT EXISTS models_code_uidx
           ON public.models (lower(btrim(model_code)))"
      )
      # A post-processed or downscaled product (e.g. PROGNOS on HRDPS) points
      # to the model it is derived from.
      DBI::dbExecute(
        con,
        "ALTER TABLE public.models
           ADD COLUMN IF NOT EXISTS base_model_id INTEGER
             REFERENCES public.models(model_id)
             ON UPDATE CASCADE ON DELETE RESTRICT"
      )
      if (!exists_constraint("public.models", "models_base_not_self")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE public.models
             ADD CONSTRAINT models_base_not_self
             CHECK (base_model_id IS DISTINCT FROM model_id)"
        )
      }
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS models_base_model_id_idx
           ON public.models (base_model_id)"
      )
      model_comments <- c(
        "TABLE public.models" = "Forecast, analysis and other numerical models whose output AquaCache stores. Referenced by continuous.forecast_timeseries and intended for spatial raster series.",
        "COLUMN public.models.model_code" = "Short unique code, e.g. 'HRDPS', 'GEPS', 'MESH-Pelly'.",
        "COLUMN public.models.model_kind" = "Broad kind of model, e.g. numerical weather prediction or hydrological.",
        "COLUMN public.models.provider_organization_id" = "Organization that runs or publishes the model.",
        "COLUMN public.models.is_ensemble" = "TRUE when the model publishes several members per run; continuous.forecasts.member then distinguishes them.",
        "COLUMN public.models.ensemble_members" = "Usual number of ensemble members per run, including the control.",
        "COLUMN public.models.spatial_resolution_m" = "Nominal horizontal grid spacing in metres.",
        "COLUMN public.models.domain" = "Area the model covers, e.g. 'North America', 'Global', 'Pelly River basin'.",
        "COLUMN public.models.output_interval" = "Time step of published output.",
        "COLUMN public.models.forecast_horizon" = "Longest lead time of a run.",
        "COLUMN public.models.run_interval" = "Time between runs (issues).",
        "COLUMN public.models.url" = "Documentation or data source page.",
        "COLUMN public.models.base_model_id" = "Model this one is derived from, for post-processed, bias-corrected or downscaled products (e.g. PROGNOS-HRDPS from HRDPS). NULL for a model run in its own right."
      )
      for (target in names(model_comments)) {
        comment_on(target, model_comments[[target]])
      }
      DBI::dbExecute(
        con,
        "INSERT INTO public.models (
           model_code, name, model_kind, spatial_resolution_m, domain,
           forecast_horizon, run_interval, url
         )
         SELECT v.* FROM (VALUES
           ('HRDPS', 'ECCC High Resolution Deterministic Prediction System',
            'numerical weather prediction', 2500::numeric, 'Canada',
            INTERVAL '48 hours', INTERVAL '6 hours',
            'https://eccc-msc.github.io/open-data/msc-data/nwp_hrdps/readme_hrdps_en/'),
           ('RDPS', 'ECCC Regional Deterministic Prediction System',
            'numerical weather prediction', 10000::numeric, 'North America',
            INTERVAL '84 hours', INTERVAL '6 hours',
            'https://eccc-msc.github.io/open-data/msc-data/nwp_rdps/readme_rdps_en/'),
           ('GDPS', 'ECCC Global Deterministic Prediction System',
            'numerical weather prediction', 15000::numeric, 'Global',
            INTERVAL '240 hours', INTERVAL '12 hours',
            'https://eccc-msc.github.io/open-data/msc-data/nwp_gdps/readme_gdps_en/')
         ) AS v(model_code, name, model_kind, spatial_resolution_m, domain,
                forecast_horizon, run_interval, url)
         WHERE NOT EXISTS (
           SELECT 1 FROM public.models m
           WHERE lower(btrim(m.model_code)) = lower(btrim(v.model_code))
         )"
      )
      # ECCC's PROGNOS statistical post-processing of each model's output, at
      # forecast stations. Kept apart from the raw model so raw point
      # forecasts can be stored later without being confused with PROGNOS.
      DBI::dbExecute(
        con,
        "INSERT INTO public.models (
           model_code, name, model_kind, base_model_id, domain, description
         )
         SELECT 'PROGNOS-' || b.model_code,
                'ECCC PROGNOS statistical forecasts from ' || b.model_code,
                'statistical', b.model_id, b.domain,
                'Station forecasts from ECCC''s PROGNOS statistical post-processing of ' ||
                  b.name || ' output.'
         FROM public.models b
         WHERE b.model_code IN ('HRDPS', 'RDPS', 'GDPS')
           AND NOT EXISTS (
             SELECT 1 FROM public.models m
             WHERE lower(btrim(m.model_code)) = lower('PROGNOS-' || b.model_code)
           )"
      )
      DBI::dbExecute(
        con,
        "UPDATE public.models
         SET provider_organization_id = (
           SELECT organization_id FROM public.organizations
           WHERE lower(organization_code) = 'eccc'
              OR lower(name) IN ('environment and climate change canada',
                                 'environment and climate change canada (eccc)')
           ORDER BY (lower(organization_code) = 'eccc') DESC, organization_id
           LIMIT 1
         )
         WHERE model_code IN ('HRDPS', 'RDPS', 'GDPS',
                              'PROGNOS-HRDPS', 'PROGNOS-RDPS', 'PROGNOS-GDPS')
           AND provider_organization_id IS NULL"
      )
      add_standard_triggers("public", "models")
      if (new_models) {
        copy_grants(
          "public.organizations",
          "public.models",
          "public.models_model_id_seq"
        )
      }

      # ==== Forecast timeseries ============================================

      # --- fixed two-week cleanup: removed before any forecasts write -------
      # The old statement trigger runs as admin on every write, including the
      # ones below, and fails where admin cannot delete from the table.
      # delete_expired_forecasts() replaces it further down.
      DBI::dbExecute(
        con,
        "DROP TRIGGER IF EXISTS delete_old_forecasts_trigger ON continuous.forecasts"
      )
      DBI::dbExecute(con, "DROP FUNCTION IF EXISTS continuous.delete_old_forecasts()")

      # --- 'forecast' timeseries type -------------------------------------
      DBI::dbExecute(
        con,
        "INSERT INTO continuous.timeseries_types (
           timeseries_type, timeseries_type_name, timeseries_type_name_fr,
           description, description_fr
         ) VALUES (
           'forecast', 'Forecast', 'Prévision',
           'Model forecasts stored in continuous.forecasts, one row per issue, valid time and ensemble member. Described in continuous.forecast_timeseries.',
           'Prévisions de modèles stockées dans continuous.forecasts, une ligne par émission, heure de validité et membre d''ensemble. Décrites dans continuous.forecast_timeseries.'
         )
         ON CONFLICT (timeseries_type) DO NOTHING"
      )
      # Forecast series keep their source adapter, record rate and active
      # flag; compound series behave as before.
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.normalize_nonbasic_timeseries_metadata()
         RETURNS trigger
         LANGUAGE plpgsql
         AS $function$
         BEGIN
           IF NEW.timeseries_type <> 'basic' THEN
             NEW.sync_remote := FALSE;
             NEW.default_owner := NULL;
             NEW.default_data_sharing_agreement_id := NULL;

             IF NEW.timeseries_type <> 'forecast' THEN
               NEW.active := TRUE;

               IF TG_OP = 'UPDATE' THEN
                 DELETE FROM continuous.timeseries_source_adapters
                 WHERE timeseries_id = NEW.timeseries_id;
               END IF;

               IF NEW.timeseries_type = 'compound' THEN
                 NEW.record_rate :=
                   continuous.fastest_compound_member_record_rate(NEW.timeseries_id);
               ELSE
                 NEW.record_rate := NULL;
               END IF;
             END IF;
           END IF;

           RETURN NEW;
         END;
         $function$"
      )
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.timeseries
           DROP CONSTRAINT IF EXISTS timeseries_nonbasic_no_remote_sync_ck,
           ADD CONSTRAINT timeseries_nonbasic_no_remote_sync_ck CHECK (
             timeseries_type = 'basic' OR (
               sync_remote IS FALSE AND
               (active IS TRUE OR timeseries_type = 'forecast')
             )
           )"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.check_basic_timeseries_source_adapter()
         RETURNS trigger
         LANGUAGE plpgsql
         AS $function$
         BEGIN
           IF NOT EXISTS (
             SELECT 1
             FROM continuous.timeseries t
             WHERE t.timeseries_id = NEW.timeseries_id
               AND t.timeseries_type IN ('basic', 'forecast')
           ) THEN
             RAISE EXCEPTION
               'Source adapters can only be assigned to basic or forecast timeseries; timeseries % is neither.',
               NEW.timeseries_id;
           END IF;
           RETURN NEW;
         END;
         $function$"
      )

      # --- continuous.forecast_timeseries ---------------------------------
      new_forecast_series <- !exists_table("continuous.forecast_timeseries")
      DBI::dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS continuous.forecast_timeseries (
           timeseries_id INTEGER PRIMARY KEY
             REFERENCES continuous.timeseries(timeseries_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           model_id INTEGER NOT NULL
             REFERENCES public.models(model_id)
             ON UPDATE CASCADE ON DELETE RESTRICT,
           observed_timeseries_id INTEGER
             REFERENCES continuous.timeseries(timeseries_id)
             ON UPDATE CASCADE ON DELETE SET NULL,
           retention INTERVAL NOT NULL DEFAULT INTERVAL '2 weeks'
             CHECK (retention > INTERVAL '0'),
           note TEXT,
           created_by TEXT NOT NULL DEFAULT CURRENT_USER,
           modified_by TEXT,
           created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
           modified TIMESTAMPTZ,
           CONSTRAINT forecast_timeseries_not_self CHECK (
             observed_timeseries_id IS DISTINCT FROM timeseries_id
           )
         )"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS forecast_timeseries_model_id_idx
           ON continuous.forecast_timeseries (model_id)"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS forecast_timeseries_observed_idx
           ON continuous.forecast_timeseries (observed_timeseries_id)"
      )
      forecast_series_comments <- c(
        "TABLE continuous.forecast_timeseries" = "Describes each forecast timeseries: the model that produces it, the observed series it predicts and how long its values are kept.",
        "COLUMN continuous.forecast_timeseries.timeseries_id" = "Forecast timeseries (timeseries_type = 'forecast').",
        "COLUMN continuous.forecast_timeseries.model_id" = "Model producing the forecast. References public.models(model_id).",
        "COLUMN continuous.forecast_timeseries.observed_timeseries_id" = "Observed timeseries this forecast predicts, used for verification. NULL when there is none.",
        "COLUMN continuous.forecast_timeseries.retention" = "How long forecast values are kept after their valid time. Sets continuous.forecasts.expiry_datetime when a writer does not; changing it recomputes the series' expiry times."
      )
      for (target in names(forecast_series_comments)) {
        comment_on(target, forecast_series_comments[[target]])
      }
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.check_forecast_timeseries()
         RETURNS trigger
         LANGUAGE plpgsql
         AS $function$
         BEGIN
           IF NOT EXISTS (
             SELECT 1 FROM continuous.timeseries t
             WHERE t.timeseries_id = NEW.timeseries_id
               AND t.timeseries_type = 'forecast'
           ) THEN
             RAISE EXCEPTION
               'continuous.forecast_timeseries rows must describe a forecast timeseries; timeseries % is not one.',
               NEW.timeseries_id;
           END IF;
           RETURN NEW;
         END;
         $function$"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER check_forecast_timeseries
           BEFORE INSERT OR UPDATE OF timeseries_id ON continuous.forecast_timeseries
           FOR EACH ROW EXECUTE FUNCTION continuous.check_forecast_timeseries()"
      )
      # Changing retention re-dates the series' stored values.
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.apply_forecast_retention()
         RETURNS trigger
         LANGUAGE plpgsql SECURITY DEFINER
         SET search_path TO 'pg_catalog', 'continuous'
         AS $function$
         BEGIN
           UPDATE continuous.forecasts
           SET expiry_datetime = datetime + NEW.retention
           WHERE timeseries_id = NEW.timeseries_id;
           RETURN NULL;
         END;
         $function$"
      )
      DBI::dbExecute(
        con,
        "REVOKE ALL ON FUNCTION continuous.apply_forecast_retention() FROM PUBLIC"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER apply_forecast_retention
           AFTER INSERT OR UPDATE OF retention ON continuous.forecast_timeseries
           FOR EACH ROW EXECUTE FUNCTION continuous.apply_forecast_retention()"
      )
      add_standard_triggers("continuous", "forecast_timeseries")
      # Rows follow the visibility of their forecast timeseries, like
      # continuous.forecasts.
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecast_timeseries ENABLE ROW LEVEL SECURITY"
      )
      series_visible <- "((timeseries_id IS NULL) OR (EXISTS (
           SELECT 1 FROM continuous.timeseries ts
           WHERE ts.timeseries_id = forecast_timeseries.timeseries_id
             AND ((ts.share_with @> ARRAY['public_reader'::text])
               OR (EXISTS (
                 SELECT 1 FROM unnest(ts.share_with) r(role_name)
                 WHERE pg_has_role(CURRENT_USER, (r.role_name)::name, 'member'::text)
               ))))))"
      series_policies <- c(
        parent_visibility_allow_select = "FOR SELECT USING (true)",
        parent_visibility_allow_insert = "FOR INSERT WITH CHECK (true)",
        parent_visibility_allow_update = "FOR UPDATE USING (true) WITH CHECK (true)",
        parent_visibility_allow_delete = "FOR DELETE USING (true)",
        parent_visibility_restrict = paste(
          "AS RESTRICTIVE FOR SELECT USING", series_visible
        ),
        parent_visibility_restrict_insert = paste(
          "AS RESTRICTIVE FOR INSERT WITH CHECK", series_visible
        ),
        parent_visibility_restrict_update = paste(
          "AS RESTRICTIVE FOR UPDATE USING", series_visible,
          "WITH CHECK", series_visible
        ),
        parent_visibility_restrict_delete = paste(
          "AS RESTRICTIVE FOR DELETE USING", series_visible
        )
      )
      for (policy in names(series_policies)) {
        DBI::dbExecute(
          con,
          paste0("DROP POLICY IF EXISTS ", policy, " ON continuous.forecast_timeseries")
        )
        DBI::dbExecute(
          con,
          paste0(
            "CREATE POLICY ", policy, " ON continuous.forecast_timeseries ",
            series_policies[[policy]]
          )
        )
      }
      if (new_forecast_series) {
        copy_grants("continuous.timeseries", "continuous.forecast_timeseries")
      }
      # Series fed by the PROGNOS adapter describe the PROGNOS product, not
      # the raw model (drafts of this patch linked them to HRDPS etc.).
      DBI::dbExecute(
        con,
        "UPDATE continuous.forecast_timeseries ft
         SET model_id = p.model_id
         FROM public.models b
         JOIN public.models p
           ON p.base_model_id = b.model_id
          AND lower(p.model_code) = lower('PROGNOS-' || b.model_code)
         WHERE ft.model_id = b.model_id
           AND EXISTS (
             SELECT 1 FROM continuous.timeseries_source_adapters a
             WHERE a.timeseries_id = ft.timeseries_id
               AND a.source_fx = 'downloadECCCPrognos'
           )"
      )

      # ==== Continuous forecasts ============================================

      # --- issue_datetime: required --------------------------------------
      # Rows written before this patch without an issue time take their load
      # time, which is the closest record of when that forecast was issued.
      DBI::dbExecute(
        con,
        "UPDATE continuous.forecasts
         SET issue_datetime = COALESCE(created, datetime)
         WHERE issue_datetime IS NULL"
      )
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts ALTER COLUMN issue_datetime SET NOT NULL"
      )

      # --- member: ensemble member, 0 for deterministic or control --------
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts
           ADD COLUMN IF NOT EXISTS member INTEGER NOT NULL DEFAULT 0"
      )
      if (!exists_constraint("continuous.forecasts", "forecasts_member_chk")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.forecasts
             ADD CONSTRAINT forecasts_member_chk CHECK (member >= 0)"
        )
      }

      # --- key: one row per series, issue, valid time and member ----------
      pkey_columns <- DBI::dbGetQuery(
        con,
        "SELECT string_agg(a.attname, ',' ORDER BY k.ord) AS cols
         FROM pg_constraint c
         CROSS JOIN LATERAL unnest(c.conkey) WITH ORDINALITY AS k(attnum, ord)
         JOIN pg_attribute a ON a.attrelid = c.conrelid AND a.attnum = k.attnum
         WHERE c.conrelid = 'continuous.forecasts'::regclass AND c.contype = 'p'"
      )$cols
      if (!identical(pkey_columns, "timeseries_id,issue_datetime,datetime,member")) {
        if (!is.na(pkey_columns)) {
          DBI::dbExecute(
            con,
            "ALTER TABLE continuous.forecasts DROP CONSTRAINT forecasts_pkey"
          )
        }
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.forecasts
             ADD CONSTRAINT forecasts_pkey
             PRIMARY KEY (timeseries_id, issue_datetime, datetime, member)"
        )
      }
      # Serves the latest-issue lookups (newest issue first per valid time).
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS forecasts_latest_idx
           ON continuous.forecasts (timeseries_id, datetime, issue_datetime DESC)"
      )

      # --- value and period, as in measurements_continuous ---------------
      # A forecast row without a value carries nothing; measurements require
      # one too.
      DBI::dbExecute(con, "DELETE FROM continuous.forecasts WHERE value IS NULL")
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts ALTER COLUMN value SET NOT NULL"
      )
      # Support period of each value (e.g. a 6-hour precipitation total), as
      # measurements_continuous.period. Writers may set it; otherwise it is
      # the series' record rate, which is what continuous imports store for
      # measurements.
      if (!exists_column("continuous", "forecasts", "period")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.forecasts ADD COLUMN period INTERVAL"
        )
        DBI::dbExecute(
          con,
          "UPDATE continuous.forecasts f
           SET period = t.record_rate
           FROM continuous.timeseries t
           WHERE t.timeseries_id = f.timeseries_id AND f.period IS NULL"
        )
      }
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.set_forecast_period()
         RETURNS trigger
         LANGUAGE plpgsql
         SET search_path TO 'pg_catalog', 'continuous'
         AS $function$
         BEGIN
           IF NEW.period IS NULL THEN
             NEW.period := (SELECT t.record_rate FROM continuous.timeseries t
                            WHERE t.timeseries_id = NEW.timeseries_id);
           END IF;
           RETURN NEW;
         END;
         $function$"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER set_forecast_period
           BEFORE INSERT ON continuous.forecasts
           FOR EACH ROW EXECUTE FUNCTION continuous.set_forecast_period()"
      )

      # --- quantile columns: unused ---------------------------------------
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts
           DROP COLUMN IF EXISTS min,
           DROP COLUMN IF EXISTS q10,
           DROP COLUMN IF EXISTS q25,
           DROP COLUMN IF EXISTS q50,
           DROP COLUMN IF EXISTS q75,
           DROP COLUMN IF EXISTS q90,
           DROP COLUMN IF EXISTS max"
      )

      # --- expiry_datetime replaces the fixed two-week cleanup ------------
      if (!exists_column("continuous", "forecasts", "expiry_datetime")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE continuous.forecasts ADD COLUMN expiry_datetime TIMESTAMPTZ"
        )
        # Existing rows keep the retention they had: two weeks past valid time.
        DBI::dbExecute(
          con,
          "UPDATE continuous.forecasts
           SET expiry_datetime = datetime + INTERVAL '2 weeks'"
        )
      }
      # Filled from the series' retention (default two weeks) after valid time
      # when a writer leaves it empty.
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts
           ALTER COLUMN expiry_datetime DROP DEFAULT"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.set_forecast_expiry()
         RETURNS trigger
         LANGUAGE plpgsql
         SET search_path TO 'pg_catalog', 'continuous'
         AS $function$
         BEGIN
           IF NEW.expiry_datetime IS NULL THEN
             NEW.expiry_datetime := NEW.datetime + COALESCE(
               (SELECT f.retention FROM continuous.forecast_timeseries f
                WHERE f.timeseries_id = NEW.timeseries_id),
               INTERVAL '2 weeks'
             );
           END IF;
           RETURN NEW;
         END;
         $function$"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER set_forecast_expiry
           BEFORE INSERT ON continuous.forecasts
           FOR EACH ROW EXECUTE FUNCTION continuous.set_forecast_expiry()"
      )
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.forecasts ALTER COLUMN expiry_datetime SET NOT NULL"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS forecasts_expiry_datetime_idx
           ON continuous.forecasts (expiry_datetime)"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.delete_expired_forecasts()
         RETURNS trigger
         LANGUAGE plpgsql SECURITY DEFINER
         SET search_path TO 'pg_catalog', 'continuous'
         AS $$
         BEGIN
           DELETE FROM continuous.forecasts
           WHERE expiry_datetime <= CURRENT_TIMESTAMP;
           RETURN NULL;
         END;
         $$"
      )
      DBI::dbExecute(
        con,
        "REVOKE ALL ON FUNCTION continuous.delete_expired_forecasts() FROM PUBLIC"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER delete_expired_forecasts_trigger
           AFTER INSERT OR UPDATE ON continuous.forecasts
           FOR EACH STATEMENT EXECUTE FUNCTION continuous.delete_expired_forecasts()"
      )

      # --- audit: forecasts are reloaded from their source ----------------
      # Every issue is kept now, so row-level audit history would grow with
      # every run while adding nothing the provider cannot resend.
      DBI::dbExecute(
        con,
        "DROP TRIGGER IF EXISTS audit_forecasts_trigger ON continuous.forecasts"
      )
      DBI::dbExecute(
        con,
        "INSERT INTO audit.table_registry (
           schema_name, table_name, capture_mode, rationale,
           history_started_at, updated_at
         ) VALUES (
           'continuous', 'forecasts', 'excluded_reconstructible',
           'High-volume model output that expires and can be downloaded again from its source; not audited.',
           NULL, clock_timestamp()
         )
         ON CONFLICT (schema_name, table_name) DO UPDATE
         SET capture_mode = EXCLUDED.capture_mode,
             rationale = EXCLUDED.rationale,
             updated_at = EXCLUDED.updated_at"
      )

      # --- values only for forecast timeseries ---------------------------
      # Checked once per statement against the written rows, so bulk loads
      # pay one lookup rather than one per row. Rows already stored against
      # other series types are left alone and reported below.
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.check_forecasts_series()
         RETURNS trigger
         LANGUAGE plpgsql SECURITY DEFINER
         SET search_path TO 'pg_catalog', 'continuous'
         AS $$
         DECLARE
           bad_id INTEGER;
           bad_type TEXT;
         BEGIN
           SELECT t.timeseries_id, t.timeseries_type INTO bad_id, bad_type
           FROM (SELECT DISTINCT timeseries_id FROM written_rows) w
           JOIN continuous.timeseries t USING (timeseries_id)
           WHERE t.timeseries_type <> 'forecast'
           LIMIT 1;
           IF bad_id IS NOT NULL THEN
             RAISE EXCEPTION
               'continuous.forecasts only holds values of forecast timeseries; timeseries % is %.',
               bad_id, bad_type
               USING ERRCODE = 'check_violation',
                     HINT = 'Create a timeseries of type forecast and describe it in continuous.forecast_timeseries.';
           END IF;
           RETURN NULL;
         END;
         $$"
      )
      DBI::dbExecute(
        con,
        "REVOKE ALL ON FUNCTION continuous.check_forecasts_series() FROM PUBLIC"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER check_forecasts_series_insert
           AFTER INSERT ON continuous.forecasts
           REFERENCING NEW TABLE AS written_rows
           FOR EACH STATEMENT EXECUTE FUNCTION continuous.check_forecasts_series()"
      )
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE TRIGGER check_forecasts_series_update
           AFTER UPDATE ON continuous.forecasts
           REFERENCING NEW TABLE AS written_rows
           FOR EACH STATEMENT EXECUTE FUNCTION continuous.check_forecasts_series()"
      )
      legacy_forecast_series <- DBI::dbGetQuery(
        con,
        "SELECT f.timeseries_id, t.timeseries_type, count(*)::int AS n_values
         FROM continuous.forecasts f
         JOIN continuous.timeseries t USING (timeseries_id)
         WHERE t.timeseries_type <> 'forecast'
         GROUP BY f.timeseries_id, t.timeseries_type
         ORDER BY f.timeseries_id"
      )

      # --- series period of record, as for measurements_continuous --------
      # Forecast series keep start_datetime/end_datetime equal to the range
      # of their stored valid times (which moves as old issues expire) and
      # last_new_data stamped on each load, like basic series do through
      # the refresh_basic_metadata_on_measurements_* triggers.
      DBI::dbExecute(
        con,
        "CREATE OR REPLACE FUNCTION continuous.refresh_forecast_timeseries_datetime_bounds(
           p_timeseries_ids integer[], p_new_data boolean DEFAULT FALSE)
         RETURNS void
         LANGUAGE sql SECURITY DEFINER
         SET search_path TO 'pg_catalog', 'continuous'
         AS $function$
           WITH ids AS (
             SELECT DISTINCT x.timeseries_id
             FROM unnest(p_timeseries_ids) AS x(timeseries_id)
             WHERE x.timeseries_id IS NOT NULL
           ), bounds AS MATERIALIZED (
             SELECT ids.timeseries_id,
               (SELECT f.datetime FROM continuous.forecasts f
                WHERE f.timeseries_id = ids.timeseries_id ORDER BY f.datetime LIMIT 1)
                 AS start_datetime,
               (SELECT f.datetime FROM continuous.forecasts f
                WHERE f.timeseries_id = ids.timeseries_id ORDER BY f.datetime DESC LIMIT 1)
                 AS end_datetime
             FROM ids
           )
           UPDATE continuous.timeseries t
           SET start_datetime = b.start_datetime,
               end_datetime = b.end_datetime,
               last_new_data = CASE WHEN p_new_data THEN CURRENT_TIMESTAMP
                                    ELSE t.last_new_data END
           FROM bounds b
           WHERE t.timeseries_id = b.timeseries_id
             AND t.timeseries_type = 'forecast'
             AND (p_new_data OR (t.start_datetime, t.end_datetime)
                  IS DISTINCT FROM (b.start_datetime, b.end_datetime));
         $function$"
      )
      DBI::dbExecute(
        con,
        "REVOKE ALL ON FUNCTION continuous.refresh_forecast_timeseries_datetime_bounds(integer[], boolean) FROM PUBLIC"
      )
      refresh_triggers <- c(
        insert = "INSERT|NEW TABLE AS changed_rows|TRUE",
        update = "UPDATE|NEW TABLE AS changed_rows|FALSE",
        delete = "DELETE|OLD TABLE AS changed_rows|FALSE"
      )
      for (event in names(refresh_triggers)) {
        parts <- strsplit(refresh_triggers[[event]], "|", fixed = TRUE)[[1]]
        DBI::dbExecute(
          con,
          paste0(
            "CREATE OR REPLACE FUNCTION continuous.refresh_forecast_metadata_on_", event, "()
             RETURNS trigger
             LANGUAGE plpgsql
             SET search_path TO 'pg_catalog', 'continuous'
             AS $function$
             DECLARE
               v_ids INTEGER[];
             BEGIN
               SELECT array_agg(DISTINCT timeseries_id) INTO v_ids FROM changed_rows;
               IF v_ids IS NOT NULL THEN
                 PERFORM continuous.refresh_forecast_timeseries_datetime_bounds(v_ids, ", parts[[3]], ");
               END IF;
               RETURN NULL;
             END;
             $function$"
          )
        )
        DBI::dbExecute(
          con,
          paste0(
            "CREATE OR REPLACE TRIGGER refresh_forecast_metadata_on_", event, "_tr
               AFTER ", parts[[1]], " ON continuous.forecasts
               REFERENCING ", parts[[2]], "
               FOR EACH STATEMENT
               EXECUTE FUNCTION continuous.refresh_forecast_metadata_on_", event, "()"
          )
        )
      }
      # Bring existing forecast series into line.
      DBI::dbExecute(
        con,
        "SELECT continuous.refresh_forecast_timeseries_datetime_bounds(
           ARRAY(SELECT timeseries_id FROM continuous.timeseries
                 WHERE timeseries_type = 'forecast'))"
      )

      # --- latest issue per valid time ------------------------------------
      DBI::dbExecute(con, "DROP VIEW IF EXISTS continuous.forecasts_latest")
      DBI::dbExecute(
        con,
        "CREATE VIEW continuous.forecasts_latest
         WITH (security_invoker = true) AS
         SELECT timeseries_id, issue_datetime, datetime, member, value, period, expiry_datetime
         FROM (
           SELECT f.*,
                  rank() OVER (
                    PARTITION BY f.timeseries_id, f.datetime
                    ORDER BY f.issue_datetime DESC
                  ) AS issue_rank
           FROM continuous.forecasts f
           WHERE f.expiry_datetime > CURRENT_TIMESTAMP
         ) ranked
         WHERE issue_rank = 1"
      )
      # Readers of the table may read the view; nothing more.
      readers <- DBI::dbGetQuery(
        con,
        "SELECT DISTINCT CASE WHEN acl.grantee = 0 THEN 'PUBLIC'
                  ELSE quote_ident(pg_get_userbyid(acl.grantee)) END AS grantee
         FROM pg_class c, LATERAL aclexplode(c.relacl) acl
         WHERE c.oid = 'continuous.forecasts'::regclass
           AND acl.grantee <> c.relowner AND acl.privilege_type = 'SELECT'"
      )$grantee
      for (grantee in readers) {
        DBI::dbExecute(
          con,
          paste("GRANT SELECT ON continuous.forecasts_latest TO", grantee)
        )
      }

      forecast_comments <- c(
        "TABLE continuous.forecasts" = "Forecast values for forecast timeseries, one row per series, issue, valid time and ensemble member, so every issued forecast is kept until it expires. Use continuous.forecasts_latest for the newest issue at each valid time.",
        "COLUMN continuous.forecasts.issue_datetime" = "When the forecast was issued (model run or reference time).",
        "COLUMN continuous.forecasts.datetime" = "Valid time of the forecast value.",
        "COLUMN continuous.forecasts.member" = "Ensemble member number. 0 for a deterministic forecast or an ensemble's control member.",
        "COLUMN continuous.forecasts.value" = "Forecast value in the units of the series' parameter. Required.",
        "COLUMN continuous.forecasts.period" = "Support period of the value (e.g. the accumulation window of a precipitation total), as in continuous.measurements_continuous.period. Writers may set it; otherwise it is the series' record_rate.",
        "COLUMN continuous.forecasts.expiry_datetime" = "When the row may be deleted. Writers may set it; otherwise it is the valid time plus the series' continuous.forecast_timeseries.retention (two weeks by default). Expired rows are removed by delete_expired_forecasts_trigger after each write.",
        "FUNCTION continuous.delete_expired_forecasts()" = "Statement-level forecast retention trigger that removes rows whose expiry_datetime has passed.",
        "FUNCTION continuous.set_forecast_expiry()" = "Fills continuous.forecasts.expiry_datetime from the series' retention when a writer leaves it empty.",
        "FUNCTION continuous.apply_forecast_retention()" = "Recomputes stored expiry times when a forecast series' retention is set or changed.",
        "VIEW continuous.forecasts_latest" = "All members of the newest issued forecast for each forecast timeseries and valid time."
      )
      for (target in names(forecast_comments)) {
        comment_on(target, forecast_comments[[target]])
      }

      # ==== Station asset lifecycle metadata ================================

      # --- instruments.instruments ----------------------------------------
      DBI::dbExecute(
        con,
        "ALTER TABLE instruments.instruments
           ADD COLUMN IF NOT EXISTS note TEXT,
           ADD COLUMN IF NOT EXISTS purchase_reference TEXT,
           ALTER COLUMN serial_no DROP NOT NULL"
      )
      comment_on(
        "COLUMN instruments.instruments.note",
        "Free-text notes about this physical instrument or asset (purchase caveats, provenance, condition). Deployment-specific notes belong in public.locations_metadata_instruments.note."
      )
      comment_on(
        "COLUMN instruments.instruments.purchase_reference",
        "Purchase order number, invoice number, or path to the purchase records folder. Use instruments.instrument_documents when the document itself is stored in files.documents."
      )
      comment_on(
        "COLUMN instruments.instruments.serial_no",
        "Manufacturer serial number. Unique when present; NULL for assets without one (e.g. towers, standpipes, solar panels)."
      )

      # --- instruments.instrument_costs -----------------------------------
      new_costs <- !exists_table("instruments.instrument_costs")
      DBI::dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS instruments.instrument_costs (
           cost_id INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
           instrument_id INTEGER NOT NULL
             REFERENCES instruments.instruments(instrument_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           description TEXT,
           amount NUMERIC NOT NULL,
           cost_date DATE,
           supplier_id INTEGER
             REFERENCES instruments.suppliers(supplier_id)
             ON UPDATE CASCADE ON DELETE SET NULL,
           note TEXT,
           created_by TEXT NOT NULL DEFAULT CURRENT_USER,
           modified_by TEXT,
           created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
           modified TIMESTAMPTZ
         )"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS instrument_costs_instrument_id_idx
           ON instruments.instrument_costs (instrument_id)"
      )
      comment_on(
        "TABLE instruments.instrument_costs",
        "Itemized costs for an instrument or asset (base unit, mounts, cables, shipping, taxes). instruments.instruments.purchase_price remains the headline total; these rows are the breakdown."
      )
      comment_on(
        "COLUMN instruments.instrument_costs.description",
        "What the line item is, e.g. 'base unit', 'aimable mount', 'shipping'."
      )
      comment_on(
        "COLUMN instruments.instrument_costs.amount",
        "Cost of the line item in CAD."
      )
      comment_on(
        "COLUMN instruments.instrument_costs.cost_date",
        "Invoice or quote date for this line item."
      )

      # --- instruments.instrument_documents -------------------------------
      new_documents <- !exists_table("instruments.instrument_documents")
      DBI::dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS instruments.instrument_documents (
           instrument_id INTEGER NOT NULL
             REFERENCES instruments.instruments(instrument_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           document_id INTEGER NOT NULL
             REFERENCES files.documents(document_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           role TEXT,
           created_by TEXT NOT NULL DEFAULT CURRENT_USER,
           modified_by TEXT,
           created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
           modified TIMESTAMPTZ,
           PRIMARY KEY (instrument_id, document_id)
         )"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS instrument_documents_document_id_idx
           ON instruments.instrument_documents (document_id)"
      )
      comment_on(
        "TABLE instruments.instrument_documents",
        "Associative table linking instruments to documents in files.documents (purchase orders, quotes, invoices, manuals, calibration certificates)."
      )
      comment_on(
        "COLUMN instruments.instrument_documents.role",
        "How the document relates to the instrument, e.g. 'purchase order', 'quote', 'manual'."
      )

      # --- instruments.instrument_models (model catalogue) ----------------
      # make_id was added by patch 74.
      DBI::dbExecute(
        con,
        "ALTER TABLE instruments.instrument_models
           ADD COLUMN IF NOT EXISTS type_id INTEGER
             REFERENCES instruments.instrument_types(type_id)
             ON UPDATE CASCADE ON DELETE RESTRICT,
           ADD COLUMN IF NOT EXISTS current_firmware_version TEXT,
           ADD COLUMN IF NOT EXISTS list_price NUMERIC,
           ADD COLUMN IF NOT EXISTS list_price_date DATE,
           ADD COLUMN IF NOT EXISTS expected_life_years NUMERIC,
           ADD COLUMN IF NOT EXISTS calibration_requirements TEXT,
           ADD COLUMN IF NOT EXISTS power_active_max_ma NUMERIC,
           ADD COLUMN IF NOT EXISTS power_quiescent_max_ma NUMERIC,
           ADD COLUMN IF NOT EXISTS default_record_interval_seconds NUMERIC,
           ADD COLUMN IF NOT EXISTS default_activation_interval_seconds NUMERIC,
           ADD COLUMN IF NOT EXISTS default_activation_window_seconds NUMERIC"
      )
      if (!exists_constraint("instruments.instrument_models", "instrument_models_positive_specs")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE instruments.instrument_models
             ADD CONSTRAINT instrument_models_positive_specs CHECK (
               (list_price IS NULL OR list_price >= 0) AND
               (expected_life_years IS NULL OR expected_life_years > 0) AND
               (power_active_max_ma IS NULL OR power_active_max_ma >= 0) AND
               (power_quiescent_max_ma IS NULL OR power_quiescent_max_ma >= 0) AND
               (default_record_interval_seconds IS NULL OR default_record_interval_seconds > 0) AND
               (default_activation_interval_seconds IS NULL OR default_activation_interval_seconds > 0) AND
               (default_activation_window_seconds IS NULL OR default_activation_window_seconds > 0)
             )"
        )
      }
      model_comments <- c(
        type_id = "References instruments.instrument_types(type_id). Default type for new instruments of this model.",
        current_firmware_version = "Latest firmware version known for this model. Compare with instruments.instruments.firmware_version to find out-of-date units.",
        list_price = "Most recent known unit price in CAD.",
        list_price_date = "Date of list_price (quote or invoice date).",
        expected_life_years = "Expected service life in years; used to suggest instruments.instruments.date_end_of_life.",
        calibration_requirements = "Manufacturer or program calibration requirements (interval, method).",
        power_active_max_ma = "Maximum current draw while active, in mA (manufacturer specification).",
        power_quiescent_max_ma = "Maximum quiescent (sleep) current draw, in mA (manufacturer specification).",
        default_record_interval_seconds = "Typical recording interval for this model, in seconds.",
        default_activation_interval_seconds = "Typical time between activations (power-ups) for this model, in seconds. Used for power budgets.",
        default_activation_window_seconds = "Typical time the instrument stays active per activation, in seconds. Used for power budgets."
      )
      for (column in names(model_comments)) {
        comment_on(
          paste0("COLUMN instruments.instrument_models.", column),
          model_comments[[column]]
        )
      }

      # --- instruments.instrument_types: generic asset types --------------
      DBI::dbExecute(
        con,
        "INSERT INTO instruments.instrument_types (type, description)
         SELECT v.type, v.description
         FROM (VALUES
           ('Antenna', 'GOES, GPS, cellular or radio antenna used in a telemetry setup.'),
           ('Battery', 'Station battery or battery bank.'),
           ('Solar panel', 'Photovoltaic panel used to charge station batteries.'),
           ('Charge controller', 'Solar/battery charge regulator.'),
           ('Enclosure', 'Logger, battery or equipment enclosure, gauge house or shelter.'),
           ('Structure', 'Tower, tripod and mast, standpipe, support stand, stilling well or staff gauge.'),
           ('Snow pillow', 'Snow pillow bladder and hardware, paired with a pressure transducer.'),
           ('Pump', 'Bilge or circulation pump, e.g. for standpipe antifreeze mixing.'),
           ('Camera', 'Trail or timelapse camera used for validation imagery.')
         ) AS v(type, description)
         WHERE NOT EXISTS (
           SELECT 1 FROM instruments.instrument_types t
           WHERE lower(t.type) = lower(v.type)
         )"
      )

      # --- public.locations_metadata_instruments --------------------------
      DBI::dbExecute(
        con,
        "ALTER TABLE public.locations_metadata_instruments
           ADD COLUMN IF NOT EXISTS activation_interval_seconds NUMERIC,
           ADD COLUMN IF NOT EXISTS activation_window_seconds NUMERIC"
      )
      if (!exists_constraint(
        "public.locations_metadata_instruments",
        "locations_metadata_instruments_activation_positive"
      )) {
        DBI::dbExecute(
          con,
          "ALTER TABLE public.locations_metadata_instruments
             ADD CONSTRAINT locations_metadata_instruments_activation_positive CHECK (
               (activation_interval_seconds IS NULL OR activation_interval_seconds > 0) AND
               (activation_window_seconds IS NULL OR activation_window_seconds > 0)
             )"
        )
      }
      comment_on(
        "COLUMN public.locations_metadata_instruments.activation_interval_seconds",
        "Time between activations (power-ups) of the instrument in this deployment, in seconds. NULL for always-on instruments (note 'constant' in record_notes)."
      )
      comment_on(
        "COLUMN public.locations_metadata_instruments.activation_window_seconds",
        "How long the instrument stays powered per activation in this deployment, in seconds."
      )

      # --- public.locations_metadata_instrument_timeseries ----------------
      DBI::dbExecute(
        con,
        "ALTER TABLE public.locations_metadata_instrument_timeseries
           ADD COLUMN IF NOT EXISTS correction_method TEXT"
      )
      comment_on(
        "COLUMN public.locations_metadata_instrument_timeseries.correction_method",
        "Standing correction applied to data from this deployment for this timeseries (automated formula and/or recurring manual corrections), e.g. 'offset/drift correction to field readings'."
      )

      # --- continuous.transmission_timeseries_mappings --------------------
      DBI::dbExecute(
        con,
        "ALTER TABLE continuous.transmission_timeseries_mappings
           ADD COLUMN IF NOT EXISTS publish_direct BOOLEAN,
           ADD COLUMN IF NOT EXISTS publish_direct_note TEXT"
      )
      comment_on(
        "COLUMN continuous.transmission_timeseries_mappings.publish_direct",
        "Whether values from this transmitted field may be published as received, without correction. NULL = not assessed."
      )
      comment_on(
        "COLUMN continuous.transmission_timeseries_mappings.publish_direct_note",
        "Rationale for publish_direct, e.g. 'corrected before publication', 'internal use'."
      )

      # --- public.locations -----------------------------------------------
      DBI::dbExecute(
        con,
        "ALTER TABLE public.locations
           ADD COLUMN IF NOT EXISTS date_established DATE,
           ADD COLUMN IF NOT EXISTS date_discontinued DATE,
           ADD COLUMN IF NOT EXISTS major_drainage TEXT,
           ADD COLUMN IF NOT EXISTS sub_drainage TEXT"
      )
      if (!exists_constraint("public.locations", "locations_established_before_discontinued")) {
        DBI::dbExecute(
          con,
          "ALTER TABLE public.locations
             ADD CONSTRAINT locations_established_before_discontinued CHECK (
               date_established IS NULL OR date_discontinued IS NULL OR
               date_established <= date_discontinued
             )"
        )
      }
      location_comments <- c(
        date_established = "Date the monitoring station was established at this location.",
        date_discontinued = "Date the station was decommissioned. NULL while operating.",
        major_drainage = "Major drainage basin, e.g. 'Yukon', 'Arctic', 'Alsek'.",
        sub_drainage = "Sub-drainage within the major drainage, e.g. 'Southern Lakes', 'Pelly'."
      )
      for (column in names(location_comments)) {
        comment_on(
          paste0("COLUMN public.locations.", column),
          location_comments[[column]]
        )
      }

      # --- public.location_associations -----------------------------------
      new_associations <- !exists_table("public.location_associations")
      DBI::dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS public.location_associations (
           association_id INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
           location_id INTEGER NOT NULL
             REFERENCES public.locations(location_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           associated_location_id INTEGER
             REFERENCES public.locations(location_id)
             ON UPDATE CASCADE ON DELETE CASCADE,
           external_station_name TEXT,
           external_station_code TEXT,
           external_organization INTEGER
             REFERENCES public.organizations(organization_id)
             ON UPDATE CASCADE ON DELETE SET NULL,
           association_type TEXT,
           note TEXT,
           created_by TEXT NOT NULL DEFAULT CURRENT_USER,
           modified_by TEXT,
           created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
           modified TIMESTAMPTZ,
           CONSTRAINT location_associations_target CHECK (
             associated_location_id IS NOT NULL OR
             external_station_name IS NOT NULL OR
             external_station_code IS NOT NULL
           ),
           CONSTRAINT location_associations_not_self CHECK (
             associated_location_id IS DISTINCT FROM location_id
           )
         )"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS location_associations_location_id_idx
           ON public.location_associations (location_id)"
      )
      DBI::dbExecute(
        con,
        "CREATE INDEX IF NOT EXISTS location_associations_associated_location_id_idx
           ON public.location_associations (associated_location_id)"
      )
      comment_on(
        "TABLE public.location_associations",
        "Relationships between a location and another station: another AquaCache location (associated_location_id) or an external station (external_station_name/code), such as a co-located station operated by another agency or the historical location of a moved station."
      )
      comment_on(
        "COLUMN public.location_associations.association_type",
        "Kind of relationship, e.g. 'co-located', 'historical location', 'paired station', 'replaced by'."
      )

      # Same row-level security as other location child tables (e.g.
      # public.locations_projects): rows follow the parent location's visibility.
      DBI::dbExecute(
        con,
        "ALTER TABLE public.location_associations ENABLE ROW LEVEL SECURITY"
      )
      parent_visible <- "((location_id IS NULL) OR (EXISTS (
           SELECT 1 FROM public.locations l
           WHERE l.location_id = location_associations.location_id
             AND ((l.share_with @> ARRAY['public_reader'::text])
               OR (EXISTS (
                 SELECT 1 FROM unnest(l.share_with) r(role_name)
                 WHERE pg_has_role(CURRENT_USER, (r.role_name)::name, 'member'::text)
               ))))))"
      policies <- c(
        parent_visibility_allow_select = "FOR SELECT USING (true)",
        parent_visibility_allow_insert = "FOR INSERT WITH CHECK (true)",
        parent_visibility_allow_update = "FOR UPDATE USING (true) WITH CHECK (true)",
        parent_visibility_allow_delete = "FOR DELETE USING (true)",
        parent_visibility_restrict = paste(
          "AS RESTRICTIVE FOR SELECT USING", parent_visible
        ),
        parent_visibility_restrict_insert = paste(
          "AS RESTRICTIVE FOR INSERT WITH CHECK", parent_visible
        ),
        parent_visibility_restrict_update = paste(
          "AS RESTRICTIVE FOR UPDATE USING", parent_visible,
          "WITH CHECK", parent_visible
        ),
        parent_visibility_restrict_delete = paste(
          "AS RESTRICTIVE FOR DELETE USING", parent_visible
        )
      )
      for (policy in names(policies)) {
        DBI::dbExecute(
          con,
          paste0("DROP POLICY IF EXISTS ", policy, " ON public.location_associations")
        )
        DBI::dbExecute(
          con,
          paste0(
            "CREATE POLICY ", policy, " ON public.location_associations ",
            policies[[policy]]
          )
        )
      }

      # --- Triggers, grants and audit registration for new tables ---------
      add_standard_triggers("instruments", "instrument_costs")
      add_standard_triggers("instruments", "instrument_documents")
      add_standard_triggers("public", "location_associations")

      if (new_costs) {
        copy_grants(
          "instruments.instruments",
          "instruments.instrument_costs",
          "instruments.instrument_costs_cost_id_seq"
        )
      }
      if (new_documents) {
        copy_grants("instruments.instruments", "instruments.instrument_documents")
      }
      if (new_associations) {
        copy_grants(
          "public.locations_projects",
          "public.location_associations",
          "public.location_associations_association_id_seq"
        )
      }

      DBI::dbExecute(
        con,
        "INSERT INTO audit.table_registry (
           schema_name, table_name, capture_mode, rationale,
           history_started_at, updated_at
         ) VALUES
           ('instruments', 'instrument_costs',
            'generic_insert_update_delete',
            'Hand-entered asset cost line items; history shows who changed financial records.',
            clock_timestamp(), clock_timestamp()),
           ('instruments', 'instrument_documents',
            'generic_insert_update_delete',
            'Hand-entered links between instruments and documents.',
            clock_timestamp(), clock_timestamp()),
           ('public', 'location_associations',
            'generic_insert_update_delete',
            'Hand-entered relationships between stations.',
            clock_timestamp(), clock_timestamp()),
           ('public', 'models',
            'generic_insert_update_delete',
            'Hand-entered catalogue of forecast and other numerical models.',
            clock_timestamp(), clock_timestamp()),
           ('continuous', 'forecast_timeseries',
            'generic_insert_update_delete',
            'Configuration of forecast timeseries: model, observed series and retention.',
            clock_timestamp(), clock_timestamp())
         ON CONFLICT (schema_name, table_name) DO UPDATE
         SET capture_mode = EXCLUDED.capture_mode,
             rationale = EXCLUDED.rationale,
             updated_at = EXCLUDED.updated_at"
      )

      # ==== Source adapters ================================================
      register_adapters()
      prognos <- add_prognos_series()

      if (last_patch == "78") {
        DBI::dbExecute(
          con,
          "UPDATE information.version_info
           SET version = '79'
           WHERE item = 'Last patch number'"
        )
        DBI::dbExecute(
          con,
          "UPDATE information.version_info
           SET version = $1
           WHERE item = 'AquaCache R package used for last patch'",
          params = list(as.character(utils::packageVersion("AquaCache")))
        )
      }
    }
    last_patch == "78"
  })

  if (exists("legacy_forecast_series", inherits = FALSE) &&
    nrow(legacy_forecast_series)) {
    message(
      "continuous.forecasts still holds values for ",
      nrow(legacy_forecast_series), " timeseries that are not of type ",
      "'forecast' (timeseries_id ",
      paste(legacy_forecast_series$timeseries_id, collapse = ", "),
      "). They are kept, but new values for those series are refused: move ",
      "them to forecast timeseries or let them expire."
    )
  }
  if (length(generated_codes)) {
    message(
      "Patch 79 set organization_code to the organization name for ",
      length(generated_codes), " existing organization(s). Replace these with ",
      "short codes (acronyms) in public.organizations."
    )
  }
  if (prognos$created) {
    message("Patch 79 created ", prognos$created, " PROGNOS forecast series.")
  }
  if (length(prognos$skipped) == nrow(prognos_stations)) {
    message(
      "No PROGNOS series were created: this database has no matching observed ",
      "air temperature series for the Yukon stations."
    )
  } else if (length(prognos$skipped)) {
    warning(
      "No PROGNOS series were created for ",
      paste(prognos$skipped, collapse = ", "),
      ": no single observed air temperature series was found within 10 km. ",
      "The rest of Patch 79 was applied.",
      call. = FALSE
    )
  }
  if (changed) {
    message(
      "Patch 79 applied: WSC field visit links and rating curve sources, ",
      "organization codes, forecast models and timeseries, station asset lifecycle ",
      "metadata, and the PROGNOS and WSC field visit adapters."
    )
  } else {
    message("Patch 79 is already applied; any missing additions were brought up to date.")
  }
})
