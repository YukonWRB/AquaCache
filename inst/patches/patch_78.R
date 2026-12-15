# Manual seed for the Add discrete data workbook. Source with an explicit
# AquaCache connection named con. Requires the typed import profile schema.
# Re-running updates only this source and v1 profile. No catalogue IDs,
# contractor parameter mappings or location rules belong in this seed.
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
      stop("Patch 78 requires a database at Patch 77.")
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
    last_patch == "77"
  })

  if (changed) {
    message(
      "Patch 78 applied successfully: Import profile created for AquaCache standard discrete data workbooks."
    )
  } else {
    message("Patch 78 was already applied.")
  }
})
