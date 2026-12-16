# Apply patch 79 to the dev database and try the PROGNOS and WSC field visit
# loaders against it.
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacachePostgresUser, aquacachePostgresPass, and WS_USRNM, WS_PWD for the
# WSC wateroffice login. Everything goes to DB_NAME on the dev host only.
#
# Steps
#   1. Patches and checks (dev/test_patch79_testdb.R with DB_NAME): brings the
#      database from 75, 76, 77 or 78 up to 79, reruns 79, registers the PROGNOS
#      and WSC field visit adapters (DEV patches), then runs the rolled-back
#      schema checks. The patches commit; the checks don't.
#   2. PROGNOS setup (dev/setup_prognos_workflow_dev.R): creates the 39
#      forecast series (13 Yukon stations x HRDPS/RDPS/GDPS), their adapters and
#      continuous.forecast_timeseries rows. Commits.
#   3. PROGNOS fetch: a dry run, a live unit check, then (if COMMIT_FORECASTS)
#      a real load through getNewContinuousForecasts() for PROGNOS_MODELS,
#      followed by checks on issue/expiry times, series start/end/last_new_data
#      and continuous.forecasts_latest.
#   4. WSC field visits (dev/wsc_dev_load.R) for WSC_STATIONS: field visits,
#      discharge samples, cross sections linked to visits, rating curves.
#      Committed only if COMMIT_WSC.
#
# If the database carries the withdrawn WSC draft of patch 76, step 1 stops and
# says so: run dev/revert_patch76_wsc.R (it reads DB_NAME too), then rerun this.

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

# Everything below is one expression, so the first error stops the whole run even
# when the file is run from the editor instead of with Rscript or source().
# Each patch is its own transaction: one that fails leaves nothing behind, and the
# script can be rerun as is.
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

  # ---- 1. Patches and schema checks -------------------------------------------------
  message("\n==== 1. Patch 79 on ", DB_NAME, " ====")
  step1 <- new.env()
  assign("DB_NAME", DB_NAME, envir = step1)
  tryCatch(
    source(
      file.path(AQUACACHE_DIR, "dev/test_patch79_testdb.R"),
      local = step1
    ),
    error = function(e) {
      level <- tryCatch(step1$patch_level(), error = function(e) "unknown")
      try(DBI::dbDisconnect(step1$con), silent = TRUE)
      stop(
        "Step 1 failed and its patch was rolled back; ",
        DB_NAME,
        " is at patch ",
        level,
        ". Steps 2-4 were not run. Cause: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  # ---- 2 and 3. PROGNOS -------------------------------------------------------------
  if (RUN_PROGNOS) {
    message("\n==== 2. PROGNOS series setup ====")
    # setup_prognos_workflow_dev.R connects to aquacacheName; point it at DB_NAME.
    Sys.setenv(aquacacheName = DB_NAME)
    step2 <- new.env()
    source(
      file.path(AQUACACHE_DIR, "dev/setup_prognos_workflow_dev.R"),
      local = step2
    )
    step2$apply_prognos_workflow_dev(TRUE)

    message(
      "\n==== 3. PROGNOS fetch (",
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

  # ---- 4. WSC field visits ------------------------------------------------------------
  if (RUN_WSC) {
    message(
      "\n==== 4. WSC field visits (",
      if (COMMIT_WSC) "committed" else "dry run",
      ") ===="
    )
    step4 <- new.env()
    assign("DB_NAME", DB_NAME, envir = step4)
    assign("STATIONS", WSC_STATIONS, envir = step4)
    assign("APPLY_PATCH", FALSE, envir = step4) # step 1 applied it
    assign("REGISTER_ADAPTER", FALSE, envir = step4) # step 1 registered it
    assign("COMMIT_DATA", COMMIT_WSC, envir = step4)
    source(file.path(AQUACACHE_DIR, "dev/wsc_dev_load.R"), local = step4)
  }

  message("\nDone.")
})
