# Apply and check patch 79 on a database on the dev server (testdb by default).
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacachePostgresUser, aquacachePostgresPass. Set DB_NAME before sourcing to
# use another database; only "testdb" and "aquacache" on the dev host are
# allowed, and the script stops if the dev host is the production host.
#
# - At patch 75: applies patch 76 first.
# - At patch 76: reruns patch 76 (at 76 it only refreshes the shared forecast
#   adapter routing), then applies 77, 78 and 79.
#   A database still carrying the withdrawn WSC draft of 76 stops here and must
#   be reverted first (dev/revert_patch76_wsc.R).
# - At any level: a database patched with an older draft of 76 (no
#   qualifier_types_placeholder_ids_chk constraint) gets a warning, and the forecast
#   routing column PROGNOS needs (source_adapter_capabilities.forecast_update_fx)
#   is added from patch 76's own SQL if missing.
# - At 77: applies 78 (standard lab workbook profile), then 79.
# - At 78: reruns 78 (safe; refreshes the guideline validator), then applies 79.
#   Stops if the database got to 78 through the old local draft of this patch,
#   which was numbered 78 before it became 79.
# - At 79: patch 79 reports "already applied".
# - Runs patch 79 a second time to check it is safe to rerun.
# - Then runs the provider DEV patches: DEV_patch_prognos.R (ECCC PROGNOS
#   adapter) and DEV_patch_wsc_field_visits.R (WSC field visit adapter).
# - The behaviour checks write test rows and roll them back.

AQUACACHE_DIR <- "C:/Users/esniede/Documents/github/AquaCache"
DB_NAME <- get0("DB_NAME", ifnotfound = "testdb")
stopifnot(DB_NAME %in% c("testdb", "aquacache"))
if (!nzchar(Sys.getenv("aquacacheHostDev")) ||
  identical(Sys.getenv("aquacacheHostDev"), Sys.getenv("aquacacheHostProd"))) {
  stop("aquacacheHostDev is unset or is the production host; not connecting.")
}

pkgload::load_all(AQUACACHE_DIR, quiet = TRUE)
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = DB_NAME,
  host = Sys.getenv("aquacacheHostDev"),
  port = Sys.getenv("aquacachePortDev"),
  user = trimws(Sys.getenv("aquacachePostgresUser")),
  password = Sys.getenv("aquacachePostgresPass")
)
stopifnot(DBI::dbGetQuery(con, "SELECT current_database()")[[1]] == DB_NAME)

q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
patch_level <- function() {
  q("SELECT version FROM information.version_info WHERE item = 'Last patch number'")$version
}

# ---- Apply ----------------------------------------------------------------------
message(DB_NAME, " is at patch ", patch_level())
if (patch_level() == "76") {
  # The withdrawn WSC draft of 76 added these parameters and none of 76's tables.
  wsc_draft <- q(
    "SELECT to_regclass('information.qualifier_overlap_writes') IS NULL
            AND NOT EXISTS (SELECT 1 FROM pg_constraint
                            WHERE conname = 'qualifier_types_placeholder_ids_chk')
            AND EXISTS (SELECT 1 FROM public.parameters
                        WHERE param_name = 'discharge deviation from rating curve') AS found"
  )$found
  if (isTRUE(wsc_draft)) {
    DBI::dbDisconnect(con)
    stop(
      DB_NAME, " carries the withdrawn WSC draft of patch 76. Run ",
      "dev/revert_patch76_wsc.R (DB_NAME = \"", DB_NAME, "\") to set it back to 75, ",
      "then rerun this script."
    )
  }
}
if (patch_level() %in% c("75", "76")) {
  source(file.path(AQUACACHE_DIR, "inst/patches/patch_76.R"), local = TRUE)
}
if (patch_level() == "76") {
  source(file.path(AQUACACHE_DIR, "inst/patches/patch_77.R"), local = TRUE)
}
# public.models comes from patch 79. Finding it at 78 means the old local draft,
# then numbered 78, was applied, so the real patch 78 would skip its profile.
if (patch_level() == "78" && !is.na(q("SELECT to_regclass('public.models')::text AS t")$t)) {
  DBI::dbDisconnect(con)
  stop(
    DB_NAME, " is at 78 from the old local draft of patch 79, not the real patch 78. ",
    "Rebuild the database, then rerun this script."
  )
}
if (patch_level() %in% c("77", "78")) {
  source(file.path(AQUACACHE_DIR, "inst/patches/patch_78.R"), local = TRUE)
}
stopifnot(patch_level() %in% c("78", "79"))
source(file.path(AQUACACHE_DIR, "inst/patches/patch_79.R"), local = TRUE)
source(file.path(AQUACACHE_DIR, "inst/patches/patch_79.R"), local = TRUE) # rerun
stopifnot(patch_level() == "79")
# A database whose patch 76 came from an older draft lacks the forecast
# updater routing that the PROGNOS adapter needs (forecast_update_fx). Add it
# from patch 76's own idempotent SQL; the rest of 76 needs a rebuild.
if (!nrow(q("SELECT 1 FROM pg_constraint WHERE conname = 'qualifier_types_placeholder_ids_chk'"))) {
  warning(
    DB_NAME, " lacks checks the current patch 76 adds (e.g. ",
    "qualifier_types_placeholder_ids_chk): its patch 76 came from an older draft. ",
    "Forecast routing is added below; rebuild it from production to get the rest of 76."
  )
}
if (!nrow(q(
  "SELECT 1 FROM information_schema.columns
   WHERE table_schema = 'public' AND table_name = 'source_adapter_capabilities'
     AND column_name = 'forecast_update_fx'"
))) {
  DBI::dbExecute(
    con,
    paste(readLines(
      file.path(AQUACACHE_DIR, "inst/patches/patch_76/forecast_adapters.sql"),
      warn = FALSE
    ), collapse = "\n"),
    immediate = TRUE
  )
  message("Added public.source_adapter_capabilities.forecast_update_fx (patch 76 forecast routing).")
}
source(file.path(AQUACACHE_DIR, "inst/patches/DEV_patch_prognos.R"), local = TRUE)
source(file.path(AQUACACHE_DIR, "inst/patches/DEV_patch_wsc_field_visits.R"), local = TRUE)
message(DB_NAME, " is now at patch ", patch_level())

# ---- Schema checks --------------------------------------------------------------
print(q(
  "SELECT table_schema || '.' || table_name AS tbl, column_name, is_nullable, column_default
   FROM information_schema.columns
   WHERE (table_schema, table_name, column_name) IN (
     ('discrete', 'cross_sections', 'field_visit_id'),
     ('continuous', 'rating_curves', 'source_system'),
     ('continuous', 'rating_curves', 'source_curve_id'),
     ('continuous', 'forecasts', 'issue_datetime'),
     ('continuous', 'forecasts', 'expiry_datetime'),
     ('continuous', 'forecasts', 'q50'),
     ('instruments', 'instruments', 'serial_no'),
     ('instruments', 'instrument_models', 'type_id'),
     ('public', 'locations', 'date_established'),
     ('public', 'locations_metadata_instruments', 'activation_interval_seconds'),
     ('public', 'locations_metadata_instrument_timeseries', 'correction_method'),
     ('continuous', 'transmission_timeseries_mappings', 'publish_direct'))
   ORDER BY 1, 2"
)) # q50 should be absent
print(q("SELECT pg_get_constraintdef(oid) AS forecasts_pkey FROM pg_constraint WHERE conname = 'forecasts_pkey'"))
print(q(
  "SELECT tgname FROM pg_trigger
   WHERE tgrelid = 'continuous.forecasts'::regclass AND NOT tgisinternal ORDER BY 1"
)) # delete_expired_forecasts_trigger, no delete_old_forecasts_trigger
print(q(
  "SELECT to_regclass('instruments.instrument_costs') AS costs,
          to_regclass('instruments.instrument_documents') AS documents,
          to_regclass('public.location_associations') AS associations,
          to_regclass('continuous.forecasts_latest') AS latest_view"
))
print(q("SELECT organization_code, name FROM public.organizations ORDER BY organization_code"))
print(q(
  "SELECT source_fx, data_domain, enabled FROM public.source_adapter_capabilities
   WHERE source_fx IN ('downloadWSCFieldVisits', 'downloadECCCPrognos')"
))

# ---- Behaviour checks (rolled back) ---------------------------------------------
check <- function(label, ok) message(sprintf("%-45s %s", label, if (isTRUE(ok)) "OK" else "FAILED"))

DBI::dbExecute(con, "BEGIN")
tryCatch(
  {
    ts <- q("SELECT timeseries_id FROM continuous.timeseries ORDER BY 1 LIMIT 1")$timeseries_id

    # A forecast timeseries to hold test values (forecasts accept no other kind).
    fts <- q(
      "INSERT INTO continuous.timeseries (
         parameter_id, media_id, aggregation_type_id, location_id, z_id,
         sub_location_id, matrix_state_id, record_rate, share_with,
         sensor_priority, timezone_daily_calc, sync_remote, active,
         timeseries_type, default_show, note
       )
       SELECT parameter_id, media_id, aggregation_type_id, location_id, z_id,
              sub_location_id, matrix_state_id, INTERVAL '1 hour', share_with,
              (SELECT max(sensor_priority) + 1 FROM continuous.timeseries),
              timezone_daily_calc, FALSE, TRUE, 'forecast', FALSE,
              'patch 79 test forecast series'
       FROM continuous.timeseries WHERE timeseries_id = $1
       RETURNING timeseries_id, record_rate",
      params = list(ts)
    )
    check("Forecast series keeps its record rate", !is.na(fts$record_rate))

    # Two issues for the same valid time are both kept; the view shows the newer.
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value) VALUES
         ($1, '2030-01-01 00:00Z', '2030-01-02 00:00Z', 1),
         ($1, '2030-01-01 12:00Z', '2030-01-02 00:00Z', 2)",
      params = list(fts$timeseries_id)
    )
    n <- q(
      "SELECT count(*) AS n FROM continuous.forecasts
       WHERE timeseries_id = $1 AND datetime = '2030-01-02 00:00Z'",
      params = list(fts$timeseries_id)
    )$n
    latest <- q(
      "SELECT value, expiry_datetime = datetime + interval '2 weeks' AS expiry_ok
       FROM continuous.forecasts_latest
       WHERE timeseries_id = $1 AND datetime = '2030-01-02 00:00Z'",
      params = list(fts$timeseries_id)
    )
    check("Both forecast issues kept", n == 2)
    check("Latest view returns newest issue", latest$value == 2)
    check("Default expiry is valid time + 2 weeks", latest$expiry_ok)

    # An expired row is deleted by the statement trigger.
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value, expiry_datetime)
       VALUES ($1, '2030-01-03 00:00Z', '2030-01-04 00:00Z', 3, now() - interval '1 minute')",
      params = list(fts$timeseries_id)
    )
    gone <- q(
      "SELECT count(*) AS n FROM continuous.forecasts
       WHERE timeseries_id = $1 AND issue_datetime = '2030-01-03 00:00Z'",
      params = list(fts$timeseries_id)
    )$n == 0
    check("Expired forecast deleted", gone)

    # A forecast without an issue time is rejected.
    DBI::dbExecute(con, "SAVEPOINT no_issue")
    rejected <- tryCatch(
      {
        DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecasts (timeseries_id, datetime, value) VALUES ($1, '2030-01-05', 1)",
          params = list(fts$timeseries_id)
        )
        FALSE
      },
      error = function(e) TRUE
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT no_issue")
    check("Forecast without issue_datetime rejected", rejected)

    # A second curve with the same WSC id at the same location is rejected.
    loc <- q("SELECT location_id FROM public.locations ORDER BY 1 LIMIT 1")$location_id
    pid <- q("SELECT parameter_id FROM public.parameters ORDER BY 1 LIMIT 2")$parameter_id
    add_curve <- function(from, to) {
      DBI::dbExecute(
        con,
        "INSERT INTO continuous.rating_curves (
           location_id, input_parameter_id, output_parameter_id, valid_from, valid_to,
           source_system, source_curve_id, description
         ) VALUES ($1, $2, $3, $4, $5, 'WSC wateroffice', '99.00', 'patch 79 test')",
        params = list(
          loc, pid[1], pid[2],
          as.POSIXct(from, tz = "UTC"), as.POSIXct(to, tz = "UTC")
        )
      )
    }
    add_curve("1901-01-01", "1901-06-01")
    DBI::dbExecute(con, "SAVEPOINT dup_curve")
    dup <- tryCatch(
      {
        add_curve("1902-01-01", "1902-06-01")
        ""
      },
      error = function(e) conditionMessage(e)
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT dup_curve")
    check("Duplicate WSC rating curve id rejected", grepl("rating_curves_source_uidx", dup))

    # Model link, retention, ensemble members, adapter.
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.forecast_timeseries (timeseries_id, model_id, observed_timeseries_id, retention)
       SELECT $1, model_id, $2, INTERVAL '30 days' FROM public.models WHERE model_code = 'PROGNOS-HRDPS'",
      params = list(fts$timeseries_id, ts)
    )
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, member, value) VALUES
         ($1, '2030-02-01 00:00Z', '2030-02-02 00:00Z', 0, 1),
         ($1, '2030-02-01 12:00Z', '2030-02-02 00:00Z', 0, 2),
         ($1, '2030-02-01 12:00Z', '2030-02-02 00:00Z', 1, 3)",
      params = list(fts$timeseries_id)
    )
    members <- q(
      "SELECT count(*) AS n, min(issue_datetime) = '2030-02-01 12:00Z' AS newest
       FROM continuous.forecasts_latest
       WHERE timeseries_id = $1 AND datetime = '2030-02-02 00:00Z'",
      params = list(fts$timeseries_id)
    )
    check("Latest view keeps all members of newest issue", members$n == 2 && members$newest)
    retention_ok <- q(
      "SELECT bool_and(expiry_datetime = datetime + INTERVAL '30 days') AS ok
       FROM continuous.forecasts WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$ok
    check("Expiry follows series retention (30 days)", retention_ok)
    DBI::dbExecute(
      con,
      "UPDATE continuous.forecast_timeseries SET retention = INTERVAL '60 days' WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )
    rechanged <- q(
      "SELECT bool_and(expiry_datetime = datetime + INTERVAL '60 days') AS ok
       FROM continuous.forecasts WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$ok
    check("Changing retention re-dates stored values", rechanged)
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.timeseries_source_adapters (
         timeseries_id, source_fx, source_fx_args, fetch_priority, synchronize_priority, active
       ) VALUES ($1, 'downloadECCCPrognos', '{\"model\": \"HRDPS\"}'::jsonb, 50, 50, TRUE)",
      params = list(fts$timeseries_id)
    )
    DBI::dbExecute(
      con,
      "UPDATE continuous.timeseries SET active = FALSE WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )
    DBI::dbExecute(con, "SET CONSTRAINTS ALL IMMEDIATE")
    kept <- q(
      "SELECT count(*) AS n FROM continuous.timeseries_source_adapters WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$n == 1
    check("Forecast series keeps adapter when deactivated", kept)
    DBI::dbExecute(con, "SAVEPOINT bad_link")
    bad_link <- tryCatch(
      {
        DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecast_timeseries (timeseries_id, model_id)
           SELECT $1, model_id FROM public.models WHERE model_code = 'GDPS'",
          params = list(ts)
        )
        FALSE
      },
      error = function(e) TRUE
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT bad_link")
    check("Basic series rejected in forecast_timeseries", bad_link)
    no_audit <- q(
      "SELECT NOT EXISTS (SELECT 1 FROM pg_trigger WHERE tgname = 'audit_forecasts_trigger')
         AND (SELECT capture_mode FROM audit.table_registry
              WHERE schema_name = 'continuous' AND table_name = 'forecasts') = 'excluded_reconstructible' AS ok"
    )$ok
    check("Forecasts excluded from auditing", no_audit)
    check("public.models seeded with HRDPS, RDPS, GDPS", q(
      "SELECT count(*) AS n FROM public.models WHERE model_code IN ('HRDPS', 'RDPS', 'GDPS')"
    )$n == 3)
    check("PROGNOS models point to their base model", q(
      "SELECT count(*) AS n FROM public.models p
       JOIN public.models b ON b.model_id = p.base_model_id
       WHERE p.model_code = 'PROGNOS-' || b.model_code"
    )$n == 3)

    # As in measurements_continuous: value required, period filled from the
    # record rate, series start/end/last_new_data follow the stored values.
    check("Forecast period defaults to the record rate", q(
      "SELECT bool_and(period = INTERVAL '1 hour') AS ok FROM continuous.forecasts
       WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$ok)
    DBI::dbExecute(con, "SAVEPOINT null_value")
    null_value <- tryCatch(
      {
        DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value)
           VALUES ($1, '2030-05-01 00:00Z', '2030-05-02 00:00Z', NULL)",
          params = list(fts$timeseries_id)
        )
        FALSE
      },
      error = function(e) TRUE
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT null_value")
    check("Forecast without a value rejected", null_value)
    check("Series start/end/last_new_data follow forecasts", q(
      "SELECT t.start_datetime = r.first_dt AND t.end_datetime = r.last_dt
              AND t.last_new_data IS NOT NULL AS ok
       FROM continuous.timeseries t
       JOIN (SELECT min(datetime) AS first_dt, max(datetime) AS last_dt
             FROM continuous.forecasts WHERE timeseries_id = $1) r ON TRUE
       WHERE t.timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$ok)
    DBI::dbExecute(
      con,
      "DELETE FROM continuous.forecasts WHERE timeseries_id = $1 AND datetime < '2030-02-01'",
      params = list(fts$timeseries_id)
    )
    check("Series start moves up when values go", q(
      "SELECT start_datetime = '2030-02-02 00:00Z' AS ok FROM continuous.timeseries
       WHERE timeseries_id = $1",
      params = list(fts$timeseries_id)
    )$ok)

    # Values for a basic series are refused.
    DBI::dbExecute(con, "SAVEPOINT basic_values")
    basic_values <- tryCatch(
      {
        DBI::dbExecute(
          con,
          "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value)
           VALUES ($1, '2030-03-01 00:00Z', '2030-03-02 00:00Z', 1)",
          params = list(ts)
        )
        ""
      },
      error = function(e) conditionMessage(e)
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT basic_values")
    check("Forecast values rejected for a basic series", grepl("only holds values of forecast", basic_values))

    # Expired values the cleanup has not reached yet are hidden by the latest
    # view (triggers are paused to leave one in place).
    DBI::dbExecute(con, "SET LOCAL session_replication_role = replica")
    DBI::dbExecute(
      con,
      "INSERT INTO continuous.forecasts (timeseries_id, issue_datetime, datetime, value, expiry_datetime)
       VALUES ($1, '2030-04-01 00:00Z', '2030-04-02 00:00Z', 9, now() - interval '1 minute')",
      params = list(fts$timeseries_id)
    )
    DBI::dbExecute(con, "SET LOCAL session_replication_role = origin")
    check("Latest view hides expired values", q(
      "SELECT count(*) = 0 AS ok FROM continuous.forecasts_latest
       WHERE timeseries_id = $1 AND datetime = '2030-04-02 00:00Z'",
      params = list(fts$timeseries_id)
    )$ok)

    # Organizations: code optional and unique; no 'model' schema left.
    org_col <- q(
      "SELECT is_nullable FROM information_schema.columns
       WHERE table_schema = 'public' AND table_name = 'organizations'
         AND column_name = 'organization_code'"
    )$is_nullable
    check("organization_code is optional", identical(org_col, "YES"))
    DBI::dbExecute(con, "SAVEPOINT org_code")
    no_code <- tryCatch(
      {
        DBI::dbExecute(con, "INSERT INTO public.organizations (name) VALUES ('patch 79 no code')")
        TRUE
      },
      error = function(e) FALSE
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT org_code")
    check("Organization without code accepted", no_code)
    DBI::dbExecute(
      con,
      "INSERT INTO public.organizations (name, organization_code) VALUES ('patch 79 test org', 'P79TEST')"
    )
    DBI::dbExecute(con, "SAVEPOINT org_dup")
    dup_code <- tryCatch(
      {
        DBI::dbExecute(
          con,
          "INSERT INTO public.organizations (name, organization_code) VALUES ('patch 79 other org', 'p79test')"
        )
        FALSE
      },
      error = function(e) TRUE
    )
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT org_dup")
    check("Duplicate code (any case) rejected", dup_code)
    check("Models live in public; no model schema", q(
      "SELECT to_regclass('public.models') IS NOT NULL
         AND NOT EXISTS (SELECT 1 FROM pg_namespace WHERE nspname = 'model') AS ok"
    )$ok)

    # A cross section can be linked to a field visit (needs one of each).
    fv <- q("SELECT field_visit_id FROM field.field_visits ORDER BY 1 LIMIT 1")$field_visit_id
    xs <- q("SELECT xsection_id FROM discrete.cross_sections ORDER BY 1 LIMIT 1")$xsection_id
    if (length(fv) && length(xs)) {
      DBI::dbExecute(
        con,
        "UPDATE discrete.cross_sections SET field_visit_id = $1 WHERE xsection_id = $2",
        params = list(fv, xs)
      )
      linked <- q(
        "SELECT field_visit_id FROM discrete.cross_sections WHERE xsection_id = $1",
        params = list(xs)
      )$field_visit_id == fv
      check("Cross section linked to field visit", linked)
    } else {
      message("Skipped cross section link: ", DB_NAME, " has no field visits or cross sections.")
    }
  },
  error = function(e) message("Check stopped: ", conditionMessage(e)),
  finally = DBI::dbExecute(con, "ROLLBACK")
)

DBI::dbDisconnect(con)
