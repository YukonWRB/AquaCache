# Patch 74: calibration probes, deployment and telemetry history, and instrument catalogues.
if (DBI::dbGetQuery(con, "SELECT SESSION_USER")$session_user != "postgres") {
  stop("Patch 74 requires a postgres connection.")
}
if (dbTransCheck(con)) {
  stop("Finish the current transaction before applying Patch 74.")
}

DBI::dbWithTransaction(con, {
  last_patch <- DBI::dbGetQuery(
    con,
    "SELECT version FROM information.version_info
     WHERE item = 'Last patch number' FOR UPDATE"
  )$version
  if (!identical(last_patch, "73")) {
    stop("Patch 74 requires a database at Patch 73.")
  }
  # Existing records have no verified probe identity and remain NULL.
  for (table in c(
    "calibrate_depth",
    "calibrate_dissolved_oxygen",
    "calibrate_orp",
    "calibrate_ph",
    "calibrate_specific_conductance",
    "calibrate_temperature",
    "calibrate_turbidity"
  )) {
    relation <- DBI::dbQuoteIdentifier(
      con,
      DBI::Id(schema = "instruments", table = table)
    )
    DBI::dbExecute(
      con,
      sprintf(
        "ALTER TABLE %s
         ADD COLUMN sensor_id INTEGER REFERENCES instruments.sensors(sensor_id)
           ON UPDATE CASCADE ON DELETE RESTRICT",
        relation
      )
    )
    DBI::dbExecute(
      con,
      sprintf(
        "CREATE INDEX ON %s (sensor_id) WHERE sensor_id IS NOT NULL",
        relation
      )
    )
    DBI::dbExecute(
      con,
      sprintf(
        "COMMENT ON COLUMN %s.sensor_id IS
         'Replaceable probe tested in this section. NULL for an integral or unidentified sensor.'",
        relation
      )
    )
  }
  for (file in c("metadata.sql", "instrument_catalogues.sql")) {
    path <- system.file(
      "patches",
      "patch_74",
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

  DBI::dbExecute(
    con,
    "UPDATE information.version_info SET version = '74' WHERE item = 'Last patch number'"
  )
  DBI::dbExecute(
    con,
    "UPDATE information.version_info SET version = $1
     WHERE item = 'AquaCache R package used for last patch'",
    params = list(as.character(utils::packageVersion("AquaCache")))
  )
})

message(
  "Patch 74 applied: calibration, deployment, telemetry, and instrument catalogues."
)
