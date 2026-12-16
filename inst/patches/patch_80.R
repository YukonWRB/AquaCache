# Location media defaults and stored sample-level derived parameters.
# Run with a postgres connection named con.
local({
  if (
    !isTRUE(
      DBI::dbGetQuery(
        con,
        "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
      )$allowed
    )
  ) {
    stop("Patch 80 requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying Patch 80.")
  }

  changed <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    if (length(last_patch) != 1L || !last_patch %in% c("79", "80")) {
      stop("Patch 80 requires a database at Patch 79.")
    }
    # Upgrade earlier test installations without replacing their definitions.
    needs_guards <- last_patch == "79" ||
      DBI::dbGetQuery(
        con,
        "SELECT to_regprocedure('discrete.guard_calculation_code()') IS NULL AS missing"
      )$missing
    needs_scope <- last_patch == "79" ||
      DBI::dbGetQuery(
        con,
        "SELECT to_regclass('discrete.derived_parameter_matrices') IS NULL AS missing"
      )$missing
    needs_ions <- needs_scope ||
      DBI::dbGetQuery(
        con,
        "SELECT NOT EXISTS (
           SELECT FROM pg_attribute
           WHERE attrelid='discrete.derived_parameter_inputs'::regclass
             AND attname='omit_unusable' AND NOT attisdropped
         ) AS missing"
      )$missing
    if (needs_guards || needs_ions) {
      files <- c(
        if (last_patch == "79") {
          c("location_media.sql", "derived_parameters.sql")
        },
        if (needs_guards) "calculation_catalogue.sql",
        if (needs_scope) "calculation_scope.sql",
        if (needs_ions) "ion_scope.sql",
        "refresh_derived_results.sql",
        if (needs_scope) "seed.sql",
        if (needs_ions) c("extended_ions.sql", "validate_derivations.sql")
      )
      for (file in files) {
        path <- system.file(
          "patches",
          "patch_80",
          file,
          package = "AquaCache",
          mustWork = TRUE
        )
        DBI::dbExecute(
          con,
          paste(readLines(path, warn = FALSE), collapse = "\n"),
          immediate = TRUE
        )
      }
      if (last_patch == "79") {
        DBI::dbExecute(
          con,
          "UPDATE information.version_info SET version = '80'
           WHERE item = 'Last patch number'"
        )
      }
      DBI::dbExecute(
        con,
        "UPDATE information.version_info SET version = $1
         WHERE item = 'AquaCache R package used for last patch'",
        params = list(as.character(utils::packageVersion("AquaCache")))
      )
    }
    needs_guards || needs_ions
  })
  message(if (changed) "Patch 80 applied." else "Patch 80 is already applied.")
})
