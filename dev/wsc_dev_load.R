# Fetch WSC field visits and rating curves and write them to AquaCache on the dev
# server:
#   - field.field_visits, one per visit
#   - discrete samples with water flow / water level results, linked to the visit
#   - discrete.cross_sections, one per discharge measurement (inserted, or updated if
#     WSC's values changed), linked to the visit via field_visit_id (patch 76)
#   - continuous.rating_curves with their points
#
# Credentials come from ~/.Renviron:
#   aquacacheHostDev, aquacachePortDev            dev server
#   aquacachePostgresUser, aquacachePostgresPass  postgres role
#   WS_USRNM, WS_PWD                              WSC wateroffice login
#
# The data write is a dry run (rolled back) until COMMIT_DATA is TRUE. The patch
# and adapter-registration steps commit on their own (APPLY_PATCH, REGISTER_ADAPTER).

# ---- Settings -------------------------------------------------------------------
DB_NAME <- "aquacache"
# WSC stations to load. NULL = every WSC station number in AquaCache (a
# location_code or alias shaped like 09AC001, or the station of a downloadWSC
# timeseries adapter). Or give a vector, e.g. c("09AC001", "09AB001").
STATIONS <- NULL
APPLY_PATCH <- TRUE # add cross_sections.field_visit_id (patch 76) if at patch 75
REGISTER_ADAPTER <- TRUE # register downloadWSCFieldVisits in public.source_adapter_capabilities (commits)
COMMIT_DATA <- TRUE # FALSE = dry run; TRUE = keep it

# AquaCache sample/result settings (WSC has no equivalent), by name or numeric id.
# Leave NA to have the script list the options.
COLLECTION_METHOD <- "Observation"
SAMPLE_TYPE <- "sample-field msr/obs - no lab results expected"
RESULT_TYPE <- "field"

AQUACACHE_DIR <- "C:/Users/esniede/Documents/github/AquaCache"
OUT_DIR <- "C:/Users/esniede/Documents/github/YGforecast"

# ---- Setup ----------------------------------------------------------------------
pkgload::load_all(AQUACACHE_DIR, quiet = TRUE)

env <- c(
  "aquacacheHostDev",
  "aquacachePortDev",
  "aquacachePostgresUser",
  "aquacachePostgresPass",
  "WS_USRNM",
  "WS_PWD"
)
missing_env <- env[!nzchar(Sys.getenv(env))]
if (length(missing_env)) {
  stop(
    "Not set in ~/.Renviron: ",
    paste(missing_env, collapse = ", "),
    ". (Check 'aquacachePostgresUser =' has no space before '='.)"
  )
}

con <- AquaConnect(
  name = DB_NAME,
  host = Sys.getenv("aquacacheHostDev"),
  port = Sys.getenv("aquacachePortDev"),
  username = Sys.getenv("aquacachePostgresUser"),
  password = Sys.getenv("aquacachePostgresPass"),
  silent = TRUE,
  check = FALSE # don't prompt for the package's numbered patches
)

db <- DBI::dbGetQuery(
  con,
  "SELECT current_database() AS db, session_user AS usr"
)
if (db$db != DB_NAME) {
  stop("Connected to ", db$db, ", expected ", DB_NAME)
}
message("Connected to ", db$db, " as ", db$usr)

if (is.null(STATIONS)) {
  STATIONS <- DBI::dbGetQuery(
    con,
    "SELECT DISTINCT station FROM (
       SELECT location_code AS station FROM public.locations
       UNION SELECT alias FROM public.locations
       UNION SELECT tsa.source_fx_args->>'location'
       FROM continuous.timeseries_source_adapters tsa
       WHERE tsa.source_fx = 'downloadWSC'
     ) s
     WHERE station ~ '^[0-9]{2}[A-Z]{2}[0-9]{3}$'
     ORDER BY 1"
  )$station
  message(length(STATIONS), " WSC stations found in AquaCache.")
}

# Every station needs an AquaCache location (location_code, alias or downloadWSC adapter).
locs <- .ac_wsc_locations(con, STATIONS)
print(locs)
missing_stn <- setdiff(STATIONS, locs$station)
if (length(missing_stn)) {
  message(
    "Skipping, no AquaCache location for: ",
    paste(missing_stn, collapse = ", ")
  )
  STATIONS <- intersect(STATIONS, locs$station)
}

# ---- 1. Patch 76: cross_sections.field_visit_id -------------------------------
has_visit_link <- function() {
  nrow(DBI::dbGetQuery(
    con,
    "SELECT 1 FROM information_schema.columns
     WHERE table_schema = 'discrete' AND table_name = 'cross_sections'
       AND column_name = 'field_visit_id'"
  )) > 0
}
last_patch <- DBI::dbGetQuery(
  con,
  "SELECT version FROM information.version_info WHERE item = 'Last patch number'"
)$version
message(
  DB_NAME, " is at patch ", last_patch, "; cross_sections.field_visit_id ",
  if (has_visit_link()) "exists." else "is missing."
)
if (!has_visit_link()) {
  if (!APPLY_PATCH) {
    stop("cross_sections.field_visit_id is missing and APPLY_PATCH is FALSE.")
  }
  if (last_patch == "76") {
    stop(
      "Patch 76 here is the withdrawn WSC-parameters draft. Run ",
      "dev/revert_patch76_wsc.R with COMMIT <- TRUE, then run this script again."
    )
  }
  if (last_patch != "75") {
    stop(
      "Patch 76 expects patch 75, but ", DB_NAME, " is at ", last_patch,
      ". Check inst/patches before applying patch 76."
    )
  }
  source(
    file.path(AQUACACHE_DIR, "inst/patches/patch_76.R"),
    local = new.env()
  ) # uses `con`; commits itself
  if (!has_visit_link()) stop("Patch 76 ran but cross_sections.field_visit_id is still missing.")
}

# ---- 1b. Register the discrete source adapter ------------------------------------
# Lets samples carry WSC's measurement id (external_sample_id), so reruns match on it.
# Registration only: no sample series is assigned, so no scheduled sync calls it.
if (REGISTER_ADAPTER) {
  DBI::dbExecute(
    con,
    "INSERT INTO public.source_adapter_capabilities (
       source_fx, data_domain, adapter_kind, enabled, note
     ) VALUES (
       'downloadWSCFieldVisits', 'discrete', 'standard', TRUE,
       'WSC wateroffice field visits (discharge and water level), loaded by wscWriteToAC().'
     )
     ON CONFLICT (source_fx, data_domain) DO UPDATE SET enabled = TRUE"
  )
  message("downloadWSCFieldVisits is registered as an enabled discrete adapter.")
}

# ---- 2. Sample ids --------------------------------------------------------------
# Resolve a name (matched exactly, case-insensitive, in any text column) or a
# numeric id to the table's id (its first column). NA if unset or no unique match;
# the options are then printed.
resolve_id <- function(table, value) {
  rows <- DBI::dbGetQuery(con, paste("SELECT * FROM", table, "ORDER BY 1"))
  if (length(value) == 1 && !is.na(value)) {
    if (is.numeric(value) && value %in% rows[[1]]) {
      return(as.integer(value))
    }
    text_cols <- names(rows)[vapply(rows, is.character, logical(1))]
    hit <- Reduce(
      `|`,
      lapply(text_cols, function(cl) {
        !is.na(rows[[cl]]) &
          tolower(trimws(rows[[cl]])) == tolower(trimws(value))
      }),
      FALSE
    )
    if (sum(hit) == 1) {
      message(table, ": '", value, "' -> id ", rows[[1]][hit])
      return(as.integer(rows[[1]][hit]))
    }
    message(table, ": '", value, "' matched ", sum(hit), " rows.")
  }
  message("\n", table, " options:")
  print(rows)
  NA_integer_
}
COLLECTION_METHOD_ID <- resolve_id(
  "discrete.collection_methods",
  COLLECTION_METHOD
)
SAMPLE_TYPE_ID <- resolve_id("discrete.sample_types", SAMPLE_TYPE)
RESULT_TYPE_ID <- resolve_id("discrete.result_types", RESULT_TYPE)
if (anyNA(c(COLLECTION_METHOD_ID, SAMPLE_TYPE_ID, RESULT_TYPE_ID))) {
  stop(
    "Set COLLECTION_METHOD, SAMPLE_TYPE and RESULT_TYPE at the top ",
    "(options listed above), then run again."
  )
}

# ---- 3. Fetch, shape and write, one station at a time ----------------------------
# Each station is its own transaction: a station that fails (no access, page
# change, constraint) is reported and the loop moves on.
wsc <- wscSession() # WS_USRNM / WS_PWD
downloads <- list()
results <- list()

for (k in seq_along(STATIONS)) {
  stn <- STATIONS[k]
  message("
==== ", stn, " (", k, "/", length(STATIONS), ") ====")
  res <- tryCatch(
    {
      fetch <- function() {
        list(
          visits = downloadWSCFieldVisits(stn, wsc),
          curves = downloadWSCRatingCurves(stn, wsc)
        )
      }
      d <- tryCatch(fetch(), error = function(e) {
        if (!grepl("not logged in", conditionMessage(e))) stop(e)
        message("WSC session expired; logging in again.")
        wsc <<- wscSession()
        fetch()
      })
      downloads[[stn]] <- d
      n_visits <- NROW(d$visits)
      n_curves <- NROW(d$curves$curves)
      message(
        n_visits, " field-visit rows, ", n_curves, " rating curves, ",
        NROW(d$curves$points), " curve points"
      )

      fv <- if (n_visits) {
        wscFieldVisitsToAC(
          d$visits,
          con,
          collection_method_id = COLLECTION_METHOD_ID,
          sample_type_id = SAMPLE_TYPE_ID,
          result_type_id = RESULT_TYPE_ID
        )
      }
      rc <- if (n_curves) wscRatingCurvesToAC(d$curves, con)

      n <- if (!is.null(fv) || !is.null(rc)) {
        wscWriteToAC(con, field_visits = fv, rating_curves = rc, commit = COMMIT_DATA)
      } else {
        message("Nothing to write.")
        integer()
      }
      data.frame(
        station = stn,
        visit_rows = n_visits,
        curves = n_curves,
        t(n),
        error = NA_character_,
        check.names = FALSE
      )
    },
    error = function(e) {
      message("FAILED ", stn, ": ", conditionMessage(e))
      if (dbTransCheck(con)) DBI::dbRollback(con)
      data.frame(station = stn, error = conditionMessage(e))
    }
  )
  results[[stn]] <- res
  Sys.sleep(1) # be gentle with wateroffice
}

saveRDS(
  downloads,
  file.path(OUT_DIR, paste0("wsc_download_", format(Sys.Date()), ".rds"))
)

# One row per station; columns from stations that failed or wrote nothing are NA.
all_cols <- unique(unlist(lapply(results, names)))
summary_tbl <- do.call(rbind, lapply(results, function(r) {
  r[setdiff(all_cols, names(r))] <- NA
  r[all_cols]
}))
rownames(summary_tbl) <- NULL
message("
==== Summary (", if (COMMIT_DATA) "committed" else "dry run, rolled back", ") ====")
print(summary_tbl)
failed <- summary_tbl$station[!is.na(summary_tbl$error)]
if (length(failed)) {
  message(length(failed), " station(s) failed: ", paste(failed, collapse = ", "))
}

linked <- nrow(DBI::dbGetQuery(
  con,
  "SELECT 1 FROM information_schema.columns
   WHERE table_schema = 'discrete' AND table_name = 'cross_sections' AND column_name = 'field_visit_id'"
)) >
  0
if (COMMIT_DATA && linked) {
  print(DBI::dbGetQuery(
    con,
    "SELECT l.location_code,
            count(DISTINCT v.field_visit_id) AS visits,
            count(DISTINCT s.sample_id) AS samples,
            count(DISTINCT x.xsection_id) AS cross_sections
     FROM field.field_visits v
     JOIN public.locations l USING (location_id)
     LEFT JOIN discrete.samples s ON s.field_visit_id = v.field_visit_id
     LEFT JOIN discrete.cross_sections x ON x.field_visit_id = v.field_visit_id
     WHERE v.purpose = 'WSC discharge measurement'
     GROUP BY l.location_code"
  ))
}

DBI::dbDisconnect(con)
