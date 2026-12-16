# Apply patch 79 to a dev database, check it, and try the PROGNOS and WSC field
# visit loaders against it. Runs on the dev host only.
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacachePostgresUser, aquacachePostgresPass, and WS_USRNM, WS_PWD for the
# WSC wateroffice login.
#
# Steps
#   1. Patch 79, including the adapters and the PROGNOS series: applied if the
#      database is at 78, then run again to check it is
#      safe to rerun (commits). Schema checks follow; they write test rows and
#      roll them back. Earlier patches must be in place already:
#      AquaConnect(check = TRUE) offers them.
#   2. PROGNOS fetch: a dry run, a live unit check, then (if COMMIT_FORECASTS)
#      a real load through getNewContinuousForecasts() for PROGNOS_MODELS,
#      followed by checks on issue/expiry times, series start/end/last_new_data
#      and continuous.forecasts_latest.
#   3. WSC field visits (dev/wsc_dev_load.R) for WSC_STATIONS: field visits,
#      discharge samples, cross sections linked to visits, rating curves.
#      Committed only if COMMIT_WSC.

# ---- Settings -------------------------------------------------------------------
DB_NAME <- "aquacache" # database on the dev host
RUN_PROGNOS <- TRUE
PROGNOS_MODELS <- "HRDPS" # c("HRDPS", "RDPS", "GDPS") for all three
COMMIT_FORECASTS <- TRUE # FALSE = dry run only
RUN_WSC <- TRUE
WSC_STATIONS <- c("09AH001", "09AC001", "09AB001") # NULL = every WSC station in AquaCache (slow)
COMMIT_WSC <- TRUE # FALSE = dry run (rolled back); TRUE = keep the data

AQUACACHE_DIR <- "C:/Users/esniede/Documents/github/AquaCache"
if (file.exists("~/.Renviron")) {
  readRenviron("~/.Renviron")
}
stopifnot(DB_NAME %in% c("testdb", "aquacache"))
if (
  !nzchar(Sys.getenv("aquacacheHostDev")) ||
    identical(Sys.getenv("aquacacheHostDev"), Sys.getenv("aquacacheHostProd"))
) {
  stop("aquacacheHostDev is unset or is the production host; not connecting.")
}
pkgload::load_all(AQUACACHE_DIR, quiet = TRUE)

connect_dev <- function() {
  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = DB_NAME,
    host = Sys.getenv("aquacacheHostDev"),
    port = Sys.getenv("aquacachePortDev"),
    user = trimws(Sys.getenv("aquacachePostgresUser")),
    password = Sys.getenv("aquacachePostgresPass")
  )
  stopifnot(DBI::dbGetQuery(con, "SELECT current_database()")[[1]] == DB_NAME)
  con
}
check <- function(label, ok) {
  message(sprintf("%-50s %s", label, if (isTRUE(ok)) "OK" else "FAILED"))
}

# ---- Patch 79 and its checks ----------------------------------------------------
apply_patch79 <- function(con) {
  patch_level <- function() {
    DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info WHERE item = 'Last patch number'"
    )$version
  }
  message(DB_NAME, " is at patch ", patch_level())
  if (!patch_level() %in% c("78", "79")) {
    stop("Patch 79 needs patch 78. Apply the earlier patches first.")
  }
  # public.models comes from patch 79. Finding it at 78 means the old local draft,
  # then numbered 78, was applied, so the real patch 78 never was.
  models <- DBI::dbGetQuery(con, "SELECT to_regclass('public.models')::text AS t")$t
  if (patch_level() == "78" && !is.na(models)) {
    stop(
      DB_NAME, " is at 78 from the old local draft of patch 79, not the real ",
      "patch 78. Rebuild the database, then rerun this script."
    )
  }
  source(file.path(AQUACACHE_DIR, "inst/patches/patch_79.R"), local = TRUE)
  source(file.path(AQUACACHE_DIR, "inst/patches/patch_79.R"), local = TRUE) # rerun
  stopifnot(patch_level() == "79")
  message(DB_NAME, " is now at patch ", patch_level())
}

check_patch79 <- function(con) {
  q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)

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

  adapters <- q(
    "SELECT source_fx, forecast_update_fx, argument_schema IS NOT NULL AS has_arguments
     FROM public.source_adapter_capabilities
     WHERE (source_fx, data_domain) IN (
       ('downloadECCCPrognos', 'continuous'), ('downloadWSCFieldVisits', 'discrete'))
     ORDER BY source_fx"
  )
  check(
    "PROGNOS and WSC adapters registered",
    nrow(adapters) == 2 && all(adapters$has_arguments) &&
      identical(adapters$forecast_update_fx[[1]], "updateECCCPrognos")
  )

  series <- q(
    "SELECT count(*)::int AS n,
            count(DISTINCT (a.source_fx_args ->> 'prognos_station_id',
                            a.source_fx_args ->> 'model'))::int AS pairs
     FROM continuous.timeseries_source_adapters a
     JOIN continuous.timeseries t USING (timeseries_id)
     JOIN continuous.forecast_timeseries f USING (timeseries_id)
     WHERE a.source_fx = 'downloadECCCPrognos' AND t.timeseries_type = 'forecast'"
  )
  message(series$n, " PROGNOS forecast series; 39 if every station matched")
  check("One PROGNOS series per station and model", series$n == series$pairs)

  # ---- Behaviour checks (rolled back) ---------------------------------------------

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

}

# Everything below is one expression, so the first error stops the whole run even
# when the file is run from the editor instead of with Rscript or source().
# Patch 79 is one transaction: if it fails it leaves nothing behind, and the script
# can be rerun as is.
local({
  # ---- 0. admin's access ------------------------------------------------------------
  # Saving a sample fires a trigger that runs as admin. Without access to
  # sample_types every WSC station fails, so find out before doing anything else.
  if (RUN_WSC) {
    con <- connect_dev()
    admin_ok <- tryCatch(
      DBI::dbGetQuery(
        con,
        "SELECT has_table_privilege('admin', 'discrete.sample_types', 'SELECT') AS ok"
      )$ok,
      finally = DBI::dbDisconnect(con)
    )
    if (!isTRUE(admin_ok)) {
      stop(
        "admin cannot read discrete.sample_types on ",
        DB_NAME,
        ", so the WSC step would ",
        "fail. Run dev/repair_admin_grants_dev.R --apply first. Nothing was changed.",
        call. = FALSE
      )
    }
    message("admin can read discrete.sample_types.")
  }

  # ---- 1. Patch 79 and schema checks ------------------------------------------------
  message("\n==== 1. Patch 79 on ", DB_NAME, " ====")
  con <- connect_dev()
  tryCatch(
    {
      apply_patch79(con)
      check_patch79(con)
    },
    error = function(e) {
      stop(
        "Step 1 failed and steps 2 and 3 were not run. If patch 79 itself failed, it ",
        "was rolled back. Cause: ",
        conditionMessage(e),
        call. = FALSE
      )
    },
    finally = DBI::dbDisconnect(con)
  )

  # ---- 2. PROGNOS fetch -------------------------------------------------------------
  if (RUN_PROGNOS) {
    message(
      "\n==== 2. PROGNOS fetch (",
      paste(PROGNOS_MODELS, collapse = ", "),
      ") ===="
    )
    con <- connect_dev()
    series <- DBI::dbGetQuery(
      con,
      "SELECT ft.timeseries_id, m.model_code, ft.observed_timeseries_id, ft.retention
     FROM continuous.forecast_timeseries ft
     JOIN public.models m USING (model_id)
     JOIN continuous.timeseries_source_adapters a
       ON a.timeseries_id = ft.timeseries_id AND a.source_fx = 'downloadECCCPrognos'
     WHERE m.model_code = ANY($1::text[])
     ORDER BY 1",
      params = list(paste0(
        "{",
        paste0("PROGNOS-", PROGNOS_MODELS, collapse = ","),
        "}"
      ))
    )
    message(
      nrow(series),
      " PROGNOS forecast series for ",
      paste(PROGNOS_MODELS, collapse = ", ")
    )
    check("PROGNOS series registered as forecast series", nrow(series) > 0)
    check(
      "PROGNOS series linked to PROGNOS-<model> rows",
      all(startsWith(series$model_code, "PROGNOS-"))
    )

    dry <- updateECCCPrognos(
      con,
      models = PROGNOS_MODELS,
      timeseries_ids = series$timeseries_id,
      dry_run = TRUE
    )
    print(dry)
    check(
      "Dry run downloaded forecasts for every series",
      nrow(dry) > 0 && all(dry$rows_downloaded > 0)
    )

    # Unit check on live data, for one series: the unit ECCC sends must be the
    # one the assignment expects (K), and a wrong expectation must be refused.
    if (nrow(series)) {
      args <- jsonlite::fromJSON(
        DBI::dbGetQuery(
          con,
          "SELECT source_fx_args::text AS a FROM continuous.timeseries_source_adapters
       WHERE timeseries_id = $1 AND source_fx = 'downloadECCCPrognos' LIMIT 1",
          params = list(series$timeseries_id[[1]])
        )$a
      )
      one_station <- function(unit) {
        downloadECCCPrognos(
          model = args$model,
          variable = args$variable,
          prognos_station_id = args$prognos_station_id,
          iata_id = args$iata_id,
          wmo_id = args$wmo_id,
          longitude = args$longitude,
          latitude = args$latitude,
          expected_unit = unit,
          quiet = TRUE
        )
      }
      raw <- tryCatch(one_station(NULL), error = function(e) data.frame())
      message(
        "ECCC sends ",
        args$variable,
        " in: ",
        paste(unique(raw$unit), collapse = ", ")
      )
      check(
        "Assignment expects K; ECCC sends K",
        identical(args$expected_unit, "K") &&
          tryCatch(nrow(one_station("K")) > 0, error = function(e) FALSE)
      )
      check(
        "Values in an unexpected unit are refused",
        inherits(tryCatch(one_station("deg C"), error = function(e) e), "error")
      )
    }

    if (COMMIT_FORECASTS && nrow(series)) {
      before <- DBI::dbGetQuery(
        con,
        "SELECT count(*)::int AS n FROM continuous.forecasts"
      )$n
      fetched <- getNewContinuousForecasts(
        con,
        timeseries_id = series$timeseries_id
      )
      print(fetched[, c(
        "timeseries_id",
        "state",
        "rows_downloaded",
        "rows_written",
        "message"
      )])
      # On a rerun ECCC may have no newer run: "no_new_data" is then correct.
      check(
        "Every series updated or already current",
        all(fetched$state %in% c("updated", "no_new_data")) &&
          isTRUE(all(fetched$rows_downloaded > 0))
      )
      stored <- DBI::dbGetQuery(
        con,
        "SELECT f.timeseries_id,
              count(*)::int AS n_values,
              count(DISTINCT f.issue_datetime)::int AS n_issues,
              max(f.issue_datetime) AS latest_issue,
              min(f.datetime) AS first_valid,
              max(f.datetime) AS last_valid,
              bool_and(f.expiry_datetime = f.datetime + ft.retention) AS expiry_ok,
              bool_and(f.member = 0) AS deterministic
       FROM continuous.forecasts f
       JOIN continuous.forecast_timeseries ft USING (timeseries_id)
       WHERE f.timeseries_id = ANY($1::int[])
       GROUP BY f.timeseries_id ORDER BY 1",
        params = list(paste0(
          "{",
          paste(series$timeseries_id, collapse = ","),
          "}"
        ))
      )
      print(stored)
      after <- DBI::dbGetQuery(
        con,
        "SELECT count(*)::int AS n FROM continuous.forecasts"
      )$n
      message(
        "continuous.forecasts: ",
        before,
        " rows before, ",
        after,
        " after"
      )
      check("Every series has stored forecasts", nrow(stored) == nrow(series))
      check("Expiry = valid time + series retention", all(stored$expiry_ok))
      dates_ok <- DBI::dbGetQuery(
        con,
        "SELECT bool_and(t.start_datetime = r.first_dt AND t.end_datetime = r.last_dt
                       AND t.last_new_data IS NOT NULL
                       AND (t.timeseries_id <> ALL($2::int[])
                            OR t.last_new_data > now() - interval '1 hour')) AS ok
       FROM continuous.timeseries t
       JOIN (SELECT timeseries_id, min(datetime) AS first_dt, max(datetime) AS last_dt
             FROM continuous.forecasts GROUP BY 1) r USING (timeseries_id)
       WHERE t.timeseries_id = ANY($1::int[])",
        params = list(
          paste0("{", paste(series$timeseries_id, collapse = ","), "}"),
          # Only series that gained rows in this run must have a fresh last_new_data.
          paste0(
            "{",
            if (after > before) {
              paste(
                fetched$timeseries_id[fetched$state == "updated"],
                collapse = ","
              )
            },
            "}"
          )
        )
      )$ok
      check("Series start/end/last_new_data follow forecasts", dates_ok)
      check(
        "No stored value is already expired",
        DBI::dbGetQuery(
          con,
          "SELECT NOT EXISTS (SELECT 1 FROM continuous.forecasts WHERE expiry_datetime <= now()) AS ok"
        )$ok
      )
      # The view holds the newest unexpired issue for each valid time. Once several
      # runs are stored, hours before the newest run still come from older ones, so
      # a series can show more than one issue, but a valid time never can.
      latest <- DBI::dbGetQuery(
        con,
        "WITH expected AS (
           SELECT timeseries_id, datetime, max(issue_datetime) AS issue_datetime
           FROM continuous.forecasts
           WHERE expiry_datetime > CURRENT_TIMESTAMP AND timeseries_id = ANY($1::int[])
           GROUP BY timeseries_id, datetime
         ), shown AS (
           SELECT timeseries_id, datetime, min(issue_datetime) AS issue_datetime,
                  count(DISTINCT issue_datetime)::int AS issues
           FROM continuous.forecasts_latest
           WHERE timeseries_id = ANY($1::int[])
           GROUP BY timeseries_id, datetime
         )
         SELECT count(shown.datetime)::int AS n,
                count(*) FILTER (
                  WHERE shown.issues IS DISTINCT FROM 1
                    OR shown.issue_datetime IS DISTINCT FROM expected.issue_datetime
                )::int AS wrong
         FROM expected
         FULL JOIN shown USING (timeseries_id, datetime)",
        params = list(paste0(
          "{",
          paste(series$timeseries_id, collapse = ","),
          "}"
        ))
      )
      check(
        "forecasts_latest has the newest issue per valid time",
        latest$n > 0 && latest$wrong == 0
      )

      # A second load should change nothing unless ECCC has published a new run.
      invisible(getNewContinuousForecasts(
        con,
        timeseries_id = series$timeseries_id
      ))
      again <- DBI::dbGetQuery(
        con,
        "SELECT count(*)::int AS n FROM continuous.forecasts"
      )$n
      message(
        "After a second load: ",
        again,
        " rows (more only if a newer run came out)"
      )
    }
    DBI::dbDisconnect(con)
  }

  # ---- 3. WSC field visits ------------------------------------------------------------
  if (RUN_WSC) {
    message(
      "\n==== 3. WSC field visits (",
      if (COMMIT_WSC) "committed" else "dry run",
      ") ===="
    )
    step3 <- new.env()
    assign("DB_NAME", DB_NAME, envir = step3)
    assign("STATIONS", WSC_STATIONS, envir = step3)
    assign("COMMIT_DATA", COMMIT_WSC, envir = step3)
    source(file.path(AQUACACHE_DIR, "dev/wsc_dev_load.R"), local = step3)
  }

  message("\nDone.")
})
