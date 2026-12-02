# Patch 75: add filterable EXIF metadata to stored images.
if (DBI::dbGetQuery(con, "SELECT SESSION_USER")$session_user != "postgres") {
  stop("Patch 75 requires a postgres connection.")
}
if (dbTransCheck(con)) {
  stop("Finish the current transaction before applying Patch 75.")
}

changed <- DBI::dbWithTransaction(con, {
  last_patch <- DBI::dbGetQuery(
    con,
    "SELECT version FROM information.version_info
     WHERE item = 'Last patch number' FOR UPDATE"
  )$version
  if (length(last_patch) != 1L || !last_patch %in% c("74", "75")) {
    stop("Patch 75 requires a database at Patch 74.")
  }
  if (last_patch == "74") {
    # Existing images have unknown values for these fields.
    DBI::dbExecute(
      con,
      "ALTER TABLE files.images
         ADD COLUMN gps_horizontal_accuracy_m NUMERIC
           CHECK (gps_horizontal_accuracy_m >= 0
                  AND gps_horizontal_accuracy_m < 'Infinity'::NUMERIC),
         ADD COLUMN position_source TEXT
           CHECK (position_source IN ('exif', 'location', 'manual')),
         ADD COLUMN camera_make TEXT,
         ADD COLUMN camera_model TEXT,
         ADD COLUMN azimuth_magnetic NUMERIC
           CHECK (azimuth_magnetic >= 0 AND azimuth_magnetic < 360),
         ADD COLUMN gps_ellipsoidal_height_m NUMERIC
           CHECK (abs(gps_ellipsoidal_height_m) < 'Infinity'::NUMERIC);

       COMMENT ON COLUMN files.images.gps_horizontal_accuracy_m IS
         'Horizontal GPS positioning error in meters reported by EXIF GPSHPositioningError.';
       COMMENT ON COLUMN files.images.position_source IS
         'Source of stored latitude and longitude. exif = image metadata, location = coordinates inherited from a linked location, manual = explicitly entered coordinates. NULL = unknown.';
       COMMENT ON COLUMN files.images.camera_make IS
         'Camera manufacturer reported by EXIF Make.';
       COMMENT ON COLUMN files.images.camera_model IS
         'Camera model reported by EXIF Model.';
       COMMENT ON COLUMN files.images.azimuth_magnetic IS
         'Direction of the camera in degrees clockwise from magnetic north, from EXIF GPSImgDirection with reference M.';
       COMMENT ON COLUMN files.images.gps_ellipsoidal_height_m IS
         'Signed EXIF GPS height in meters relative to the reference ellipsoid.';",
      immediate = TRUE
    )
    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = '75' WHERE item = 'Last patch number'"
    )
    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = $1
       WHERE item = 'AquaCache R package used for last patch'",
      params = list(as.character(utils::packageVersion("AquaCache")))
    )
  }
  last_patch == "74"
})

if (changed) {
  message("Patch 75 applied: filterable image EXIF metadata.")
} else {
  message("Patch 75 is already applied.")
}
