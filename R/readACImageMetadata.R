#' Read metadata for AquaCache images
#'
#' Reads original image files in a batch and returns one row per input path.
#' Use the result for an upload preview or pass one row to [insertACImage()]
#' when storing a converted copy of the image. ExifTool (via `exifr`) is
#' optional. Unreadable files and unavailable ExifTool are flagged in
#' `exif_read_failed`, with missing values for their metadata. ExifTool
#' initialization is checked once per R session.
#'
#' @param paths Character vector of paths to local images.
#' @return A data.table with capture timestamps, camera and GPS metadata, and
#'   image dimensions. `datetime` is UTC when the capture offset is known.
#'   `datetime_local` and `offset_hours` are available for upload forms that
#'   allow entering a missing UTC offset.
#' @export
readACImageMetadata <- function(paths) {
  paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)
  headers <- NULL
  readable <- file.exists(paths) & !dir.exists(paths)
  if (any(readable) && ac_image_exif_available()) {
    headers <- tryCatch(
      exifr::read_exif(
        paths[readable],
        tags = c(
          "GPSLatitude",
          "GPSLatitudeRef",
          "GPSLongitude",
          "GPSLongitudeRef",
          "GPSAltitude",
          "GPSAltitudeRef",
          "GPSImgDirection",
          "GPSImgDirectionRef",
          "GPSStatus",
          "GPSHPositioningError",
          "GPSCoordinates",
          "ExifVersion",
          "DateTimeOriginal",
          "OffsetTimeOriginal",
          "Make",
          "Model",
          "ImageWidth",
          "ImageHeight",
          "ImageDescription",
          "XPKeywords",
          "Error"
        ),
        args = "-G1"
      ),
      error = function(e) {
        message("Could not read image metadata: ", conditionMessage(e))
        NULL
      }
    )
  }
  row <- match(paths, chartr("\\", "/", as.character(headers$SourceFile)))
  tag <- function(...) {
    value <- rep(NA_character_, length(paths))
    for (name in intersect(c(...), names(headers))) {
      candidate <- trimws(as.character(headers[[name]][row]))
      take <- is.na(value) & !is.na(candidate) & nzchar(candidate)
      value[take] <- candidate[take]
    }
    value
  }
  number <- function(...) suppressWarnings(as.numeric(tag(...)))
  failed <- is.na(row) | !is.na(tag("ExifTool:Error", "Error"))
  valid_fix <- !failed & !tag("GPS:GPSStatus", "XMP-exif:GPSStatus") %in% "V"

  latitude <- number("GPS:GPSLatitude")
  longitude <- number("GPS:GPSLongitude")
  lat_ref <- tag("GPS:GPSLatitudeRef")
  lon_ref <- tag("GPS:GPSLongitudeRef")
  exif_coords <- is.finite(latitude) &
    is.finite(longitude) &
    latitude >= 0 &
    latitude <= 90 &
    longitude >= 0 &
    longitude <= 180 &
    lat_ref %in% c("N", "S") &
    lon_ref %in% c("E", "W")
  latitude[lat_ref %in% "S"] <- -latitude[lat_ref %in% "S"]
  longitude[lon_ref %in% "W"] <- -longitude[lon_ref %in% "W"]
  latitude[!exif_coords] <- NA_real_
  longitude[!exif_coords] <- NA_real_

  xmp_lat <- number("XMP-exif:GPSLatitude")
  xmp_lon <- number("XMP-exif:GPSLongitude")
  xmp_coords <- !exif_coords &
    is.finite(xmp_lat) &
    is.finite(xmp_lon) &
    abs(xmp_lat) <= 90 &
    abs(xmp_lon) <= 180
  latitude[xmp_coords] <- xmp_lat[xmp_coords]
  longitude[xmp_coords] <- xmp_lon[xmp_coords]

  # HEIC containers may carry a signed coordinate pair outside the EXIF IFD.
  container <- tag(
    "Keys:GPSCoordinates",
    "ItemList:GPSCoordinates",
    "UserData:GPSCoordinates",
    "QuickTime:GPSCoordinates"
  )
  container_lat <- suppressWarnings(as.numeric(sub(" .*", "", container)))
  container_lon <- suppressWarnings(as.numeric(sub(
    "^[^ ]+ +([^ ]+).*$",
    "\\1",
    container
  )))
  container_coords <- !exif_coords &
    !xmp_coords &
    grepl(" ", container) &
    is.finite(container_lat) &
    is.finite(container_lon) &
    abs(container_lat) <= 90 &
    abs(container_lon) <= 180
  latitude[container_coords] <- container_lat[container_coords]
  longitude[container_coords] <- container_lon[container_coords]
  latitude[!valid_fix] <- longitude[!valid_fix] <- NA_real_

  accuracy <- number(
    "GPS:GPSHPositioningError",
    "XMP-exifEX:GPSHPositioningError",
    "XMP-exif:GPSHPositioningError"
  )
  accuracy[!(valid_fix & is.finite(accuracy) & accuracy >= 0)] <- NA_real_
  azimuth <- number("GPS:GPSImgDirection")
  direction_ref <- tag("GPS:GPSImgDirectionRef")
  xmp_direction <- !is.finite(azimuth) | !direction_ref %in% c("T", "M")
  azimuth[xmp_direction] <- number("XMP-exif:GPSImgDirection")[xmp_direction]
  direction_ref[xmp_direction] <- tag("XMP-exif:GPSImgDirectionRef")[
    xmp_direction
  ]
  azimuth[
    !(valid_fix & is.finite(azimuth) & azimuth >= 0 & azimuth < 360)
  ] <- NA_real_

  elevation <- number("GPS:GPSAltitude")
  altitude_ref <- number("GPS:GPSAltitudeRef")
  version <- number("ExifIFD:ExifVersion")
  # EXIF 3.0 changed refs 0/1 to ellipsoidal height and added 2/3 for sea level.
  sea_level <- altitude_ref %in%
    c(2, 3) |
    (is.finite(version) &
      version > 0 &
      version <= 232 &
      altitude_ref %in% c(0, 1))
  ellipsoidal <- is.finite(version) & version >= 300 & altitude_ref %in% c(0, 1)
  xmp_elevation <- !is.finite(elevation) | !(sea_level | ellipsoidal)
  xmp_ref <- number("XMP-exifEX:GPSAltitudeRef")
  legacy_ref <- number("XMP-exif:GPSAltitudeRef")
  sea_level[xmp_elevation] <- (xmp_ref %in%
    c(2, 3) |
    (is.na(xmp_ref) & legacy_ref %in% c(0, 1)))[xmp_elevation]
  ellipsoidal[xmp_elevation] <- (xmp_ref %in% c(0, 1))[xmp_elevation]
  altitude_ref[xmp_elevation] <- data.table::fcoalesce(xmp_ref, legacy_ref)[
    xmp_elevation
  ]
  elevation[xmp_elevation] <- number("XMP-exif:GPSAltitude")[xmp_elevation]
  elevation[!(valid_fix & is.finite(elevation) & elevation >= 0)] <- NA_real_
  below_reference <- altitude_ref %in% c(1, 3)
  elevation[below_reference] <- -elevation[below_reference]

  capture <- tag(
    "ExifIFD:DateTimeOriginal",
    "IFD0:DateTimeOriginal",
    "XMP-exif:DateTimeOriginal"
  )
  offset <- tag("ExifIFD:OffsetTimeOriginal")
  suffix <- "(Z|[+-][0-9]{2}:?[0-9]{2})$"
  embedded_offset <- grepl(suffix, capture) & is.na(offset)
  offset[embedded_offset] <- sub(
    paste0("^.*", suffix),
    "\\1",
    capture[embedded_offset]
  )
  datetime_local <- sub("\\.[0-9]+$", "", sub(suffix, "", capture))
  datetime_local <- sub(
    "^([0-9]{4})-([0-9]{2})-([0-9]{2})T",
    "\\1:\\2:\\3 ",
    datetime_local
  )
  valid_time <- !failed &
    grepl(
      "^[1-9][0-9]{3}:[0-9]{2}:[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$",
      datetime_local
    )
  datetime_local[!valid_time] <- NA_character_
  offset <- sub("^Z$", "+0000", sub(":", "", offset))
  valid_offset <- grepl("^[+-](0[0-9]|1[0-4])[0-5][0-9]$", offset)
  offset[!valid_offset] <- NA_character_
  hours <- as.numeric(substr(offset, 2L, 3L)) +
    as.numeric(substr(offset, 4L, 5L)) / 60
  negative_offset <- substr(offset, 1L, 1L) %in% "-"
  hours[negative_offset] <- -hours[negative_offset]
  local_time <- as.POSIXct(
    datetime_local,
    format = "%Y:%m:%d %H:%M:%S",
    tz = "UTC"
  )
  datetime_local[is.na(local_time)] <- NA_character_
  datetime <- local_time - hours * 3600

  data.table::data.table(
    datetime = datetime,
    datetime_local = datetime_local,
    offset_hours = hours,
    latitude = latitude,
    longitude = longitude,
    gps_horizontal_accuracy_m = accuracy,
    azimuth_true = ifelse(direction_ref %in% "T", azimuth, NA_real_),
    azimuth_magnetic = ifelse(direction_ref %in% "M", azimuth, NA_real_),
    elevation_msl = ifelse(sea_level, elevation, NA_real_),
    gps_ellipsoidal_height_m = ifelse(ellipsoidal, elevation, NA_real_),
    camera_make = tag("IFD0:Make", "XMP-tiff:Make", "Keys:Make"),
    camera_model = tag("IFD0:Model", "XMP-tiff:Model", "Keys:Model"),
    description = tag("IFD0:ImageDescription", "XMP-tiff:ImageDescription"),
    keywords = tag("IFD0:XPKeywords"),
    image_width = number(grep(":ImageWidth$", names(headers), value = TRUE)),
    image_height = number(grep(":ImageHeight$", names(headers), value = TRUE)),
    exif_read_failed = failed
  )
}

ac_image_exif_available <- local({
  available <- NULL
  function() {
    if (is.null(available)) {
      # Loading exifr can attempt to install ExifTool. Cache failed setup as
      # well as success so unattended imports only try it once.
      available <<- requireNamespace("exifr", quietly = TRUE) &&
        tryCatch(
          {
            exifr::exiftool_command()
            TRUE
          },
          error = function(e) FALSE
        )
    }
    available
  }
})
