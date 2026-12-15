# Seed the standard discrete workbook profile and correct guideline validation.
# Instances that already ran the original patch need only the validator fix.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("Patch 78 requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying Patch 78.")
  }

  changed <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")

    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    if (length(last_patch) != 1L || !last_patch %in% c("77", "78")) {
      stop("Patch 78 requires a database at Patch 77 or 78.")
    }

    # Patch 55 mistook repeated $1 sample IDs for dollar-quoted text. A tag
    # must be empty or an identifier, and both delimiters must match. Keep
    # the existing function's other checks, ownership and trigger bindings.
    validator <- DBI::dbGetQuery(
      con,
      "SELECT pg_get_functiondef('criteria.validate_guideline_value_rule()'::regprocedure) AS definition"
    )$definition[[1L]]
    old_pattern <- "(?s)\\$[^$]*\\$.*?\\$[^$]*\\$"
    # PostgreSQL uses the first quantified atom to set overall greediness.
    # Match exactly one opening dollar lazily to stop at the first closing tag.
    new_pattern <- "(?s)[$]{1,1}?([[:alpha:]_][[:alnum:]_]*|)\\$.*?\\$\\1\\$"
    update_validator <- grepl(old_pattern, validator, fixed = TRUE)
    if (update_validator) {
      DBI::dbExecute(con, sub(old_pattern, new_pattern, validator, fixed = TRUE))
    } else if (!grepl(new_pattern, validator, fixed = TRUE)) {
      stop("Patch 78 found an unexpected guideline validator definition.")
    }

    if (last_patch == "77") {
      # The shared preprocessor contract describes its long output as csv.
      # The adapter itself restricts incoming files to .xlsx.
      AquaCache::upsertImportProfile(
        con = con,
        source_code = "aquacache_standard",
        source_name = "AquaCache standard",
        source_description = "One-off discrete workbooks with explicit analytical metadata.",
        profile_code = "standard_v1",
        profile_name = "Standard discrete workbook v1",
        profile_description = "Samples, Analytes and Results joined by workbook keys. Catalogue names and codes resolve at preview.",
        file_type = "csv",
        parser_type = "long",
        sheet_strategy = "first",
        timezone = "UTC",
        validation_rules = list(
          parser_family = "long",
          preprocessor_id = "aquacache_standard"
        ),
        column_map = list(
          station_code = "Station",
          sample_date = "CollectedAt",
          source_sample_id = "SampleKey",
          parameter_code = "AnalyteKey",
          parameter_name = "Parameter",
          unit = "Unit",
          result = "ResultText",
          lab_sample_id = "LabSampleNo",
          lab_report_no = "LabReportNo",
          analysis_datetime = "AnalyzedAt",
          sample_comment = "SampleNote",
          result_comment = "ResultNote"
        )
      )

      DBI::dbExecute(
        con,
        "UPDATE information.version_info
     SET version = '78'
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
    last_patch == "77" || update_validator
  })

  if (changed) {
    message("Patch 78 applied successfully.")
  } else {
    message("Patch 78 was already applied.")
  }
})
