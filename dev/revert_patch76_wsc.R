# Undo the draft WSC patch 76 on a dev database: remove its four parameters and set
# the database back to patch 75. The draft patch file has been deleted.
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacachePostgresUser, aquacachePostgresPass.
#
# Dry run by default (rolled back); set COMMIT <- TRUE to keep it. Units the patch
# may have added to public.units (m2, m/s, %) are left in place: other parameters
# may use them and they are harmless if unused.

DB_NAME <- get0("DB_NAME", ifnotfound = "aquacache") # the database the patch went to; check before running
COMMIT <- TRUE

pkgload::load_all("C:/Users/esniede/Documents/github/AquaCache", quiet = TRUE)

con <- AquaConnect(
  name = DB_NAME,
  host = Sys.getenv("aquacacheHostDev"),
  port = Sys.getenv("aquacachePortDev"),
  username = Sys.getenv("aquacachePostgresUser"),
  password = Sys.getenv("aquacachePostgresPass"),
  silent = TRUE,
  check = FALSE
)
message("Connected to ", DBI::dbGetQuery(con, "SELECT current_database()")[[1]])

params <- c(
  "channel width",
  "channel cross-sectional area",
  "water velocity, mean",
  "discharge deviation from rating curve"
)

last_patch <- DBI::dbGetQuery(
  con,
  "SELECT version FROM information.version_info WHERE item = 'Last patch number'"
)$version
found <- DBI::dbGetQuery(
  con,
  "SELECT parameter_id, param_name FROM public.parameters WHERE param_name = ANY($1::text[])",
  params = list(paste0("{", paste0('"', params, '"', collapse = ","), "}"))
)
message(
  "Database is at patch ",
  last_patch,
  "; patch 76 parameters found: ",
  nrow(found)
)
print(found)

new_patch_applied <- nrow(DBI::dbGetQuery(
  con,
  "SELECT 1 FROM information_schema.columns
   WHERE table_schema = 'discrete' AND table_name = 'cross_sections'
     AND column_name = 'field_visit_id'"
)) >
  0

if (last_patch != "76") {
  message("Not at patch 76: nothing to revert.")
  if (nrow(found)) {
    message(
      "The parameters above exist anyway; they were not added by patch 76, so they are left alone."
    )
  }
} else if (new_patch_applied || !nrow(found)) {
  message(
    "At patch 76, but from the cross-section field_visit_id patch (or without the ",
    "withdrawn draft's parameters): nothing to revert."
  )
} else {
  dbTransBegin(con)
  tryCatch(
    {
      if (nrow(found)) {
        used <- DBI::dbGetQuery(
          con,
          "SELECT count(*) AS n FROM discrete.results WHERE parameter_id = ANY($1::int[])",
          params = list(paste0(
            "{",
            paste(found$parameter_id, collapse = ","),
            "}"
          ))
        )$n
        if (used > 0) {
          stop(
            used,
            " discrete results use these parameters; not removing them."
          )
        }
        # Any other reference (e.g. guidelines, mappings) makes this fail and roll back.
        DBI::dbExecute(
          con,
          "DELETE FROM public.parameters WHERE parameter_id = ANY($1::int[])",
          params = list(paste0(
            "{",
            paste(found$parameter_id, collapse = ","),
            "}"
          ))
        )
      }
      DBI::dbExecute(
        con,
        "UPDATE information.version_info SET version = '75' WHERE item = 'Last patch number'"
      )
      if (COMMIT) {
        DBI::dbExecute(con, "COMMIT;")
        message(
          "Reverted: removed ",
          nrow(found),
          " parameters, database back at patch 75."
        )
      } else {
        DBI::dbExecute(con, "ROLLBACK;")
        message("Dry run OK (rolled back). Set COMMIT <- TRUE to revert.")
      }
    },
    error = function(e) {
      DBI::dbExecute(con, "ROLLBACK;")
      message("Rolled back: ", conditionMessage(e))
    }
  )
}

DBI::dbDisconnect(con)
