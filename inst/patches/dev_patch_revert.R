# Patch 76: optional link from cross sections to the field visit they were measured on.
if (DBI::dbGetQuery(con, "SELECT SESSION_USER")$session_user != "postgres") {
  stop("Patch 76 requires a postgres connection.")
}
if (dbTransCheck(con)) {
  stop("Finish the current transaction before applying Patch 76.")
}

changed <- DBI::dbWithTransaction(con, {
  last_patch <- DBI::dbGetQuery(
    con,
    "SELECT version FROM information.version_info
     WHERE item = 'Last patch number' FOR UPDATE"
  )$version
  if (length(last_patch) != 1L || !last_patch %in% c("75", "76")) {
    stop("Patch 76 requires a database at Patch 75.")
  }
  if (last_patch == "75") {
    # Nullable, like discrete.samples.field_visit_id: existing cross sections have
    # no known visit, and deleting a visit keeps its cross sections.
    DBI::dbExecute(
      con,
      "ALTER TABLE discrete.cross_sections
         ADD COLUMN field_visit_id INTEGER
           REFERENCES field.field_visits(field_visit_id)
           ON DELETE SET NULL ON UPDATE CASCADE;

       CREATE INDEX cross_sections_field_visit_id_idx
         ON discrete.cross_sections (field_visit_id);

       COMMENT ON COLUMN discrete.cross_sections.field_visit_id IS
         'Optional field visit during which the cross section was measured.';",
      immediate = TRUE
    )
    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = '76' WHERE item = 'Last patch number'"
    )
    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = $1
       WHERE item = 'AquaCache R package used for last patch'",
      params = list(as.character(utils::packageVersion("AquaCache")))
    )
  }
  last_patch == "75"
})

if (changed) {
  message("Patch 76 applied: discrete.cross_sections.field_visit_id.")
} else {
  message("Patch 76 is already applied.")
}
