#' Add images to aquacache database
#'
#'@description
#'
#' Images auto-generated on a regular basis should be updated in the database using function [getNewImages()] instead of this function. For one-off images, read on.
#'
#' Stores one image in `files.images` and extracts available metadata with
#' [readACImageMetadata()]. Requires AquaCache database Patch 75. See
#' [YGwater::getImage()] to retrieve a stored image.
#'
#' @param object Image path (including the extension), or an object of class
#'   `response` such as that provided by [downloadWSCImages()]. The image bytes
#'   are stored as supplied.
#' @param datetime The capture time as POSIXct or a character timestamp in UTC.
#'   When omitted, uses the embedded capture time if its UTC offset is known.
#' @param image_type The image_type_id from table images_types corresponding to the image type. Pass as numeric, must match an entry in table 'image_types'
#' @param fetch_datetime The datetime the image was retrieved (optional). If not POSIXct timezone is assumed to be UTC.
#' @param img_series_id Optional identifier in `files.image_series`. The series
#'   determines the linked location. For a one-off image, provide a location or
#'   a coordinate pair if the image lacks usable GPS coordinates.
#' @param location Identifier in `public.locations` to link to a one-off image.
#'   Optional when image coordinates are available.
#' @param latitude,longitude An explicit coordinate pair in decimal degrees.
#'   For one-off images, a valid pair takes precedence over embedded coordinates
#'   and linked site coordinates. Image series use their linked site coordinates.
#' @param description Text description. When omitted, uses an embedded image
#'   description if available.
#' @param tags Character vector with one element per tag. When omitted, uses
#'   embedded EXIF keywords if available.
#' @param owner The owner of the image, matching the organization_id of table 'organizations'. Can be left NULL.
#' @param contributor The contributor of the image, matching the organization_id of table 'organizations'. Pass as text, can be left NULL.
#' @param share_with Which user groups should the image be shared with. Default is 'public_reader', the public group. Pass as a character vector, one element per group.
#' @param azimuth_true True-north camera direction in degrees. Defaults to the
#'   embedded true-north bearing, when available.
#' @param elevation_agl Optional: the elevation above ground level of the image in METERS. Pass as numeric.
#' @param elevation_msl Camera elevation in meters relative to mean sea level.
#'   Defaults to a sea-level height from metadata, then to the linked site elevation.
#' @param con A connection to the database. Default NULL uses AquaConnect() and close the connection afterwards.
#' @param return_id Return the saved image ID when `TRUE`.
#' @param metadata Optional single row from [readACImageMetadata()]. Use the
#'   original file's row when `object` is a converted image. When omitted, the
#'   function reads metadata from `object`.
#'
#' @return `TRUE` on success by default, or the saved image ID if `return_id` is `TRUE`.
#' @export

insertACImage <- function(
  object,
  datetime = NULL,
  image_type,
  fetch_datetime = NULL,
  img_series_id = NULL,
  description = NULL,
  tags = NULL,
  owner = NULL,
  contributor = NULL,
  share_with = "public_reader",
  location = NULL,
  latitude = NULL,
  longitude = NULL,
  azimuth_true = NULL,
  elevation_agl = NULL,
  elevation_msl = NULL,
  con = NULL,
  return_id = FALSE,
  metadata = NULL
) {
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  DBI::dbExecute(con, "SET timezone = 'UTC'")

  #Checks
  if (!inherits(share_with, "character")) {
    stop(
      "The 'share_with' parameter must be a character vector with one element per share with group."
    )
  }

  if (!is.null(owner)) {
    # Make sure it exists in the database table 'organizations'
    owner <- DBI::dbGetQuery(
      con,
      "SELECT organization_id FROM public.organizations WHERE organization_id = $1",
      params = list(owner)
    )[1, 1]
    if (is.na(owner)) {
      stop("The owner you specified does not exist. Try again.")
    }
  }

  if (!is.null(contributor)) {
    # Make sure it exists in the database table 'organizations'
    contributor <- DBI::dbGetQuery(
      con,
      "SELECT organization_id FROM public.organizations WHERE organization_id = $1",
      params = list(contributor)
    )[1, 1]
    if (is.na(contributor)) {
      stop("The contributor you specified does not exist. Try again.")
    }
  }

  if (!is.null(description)) {
    if (!inherits(description, "character")) {
      stop("The 'description' parameter must be a character vector.")
    }
    if (nchar(description) < 5) {
      stop("Minimum character length for 'description' is 5. Try harder.")
    }
  }
  if (!is.null(tags)) {
    if (!inherits(tags, "character")) {
      stop("The 'tags' parameter must be a character vector.")
    }
  }
  # Make sure it exists in the database table 'image_types'
  image_type <- DBI::dbGetQuery(
    con,
    "SELECT image_type_id FROM files.image_types WHERE image_type_id = $1",
    params = list(image_type)
  )[1, 1]
  if (is.na(image_type)) {
    stop("The image_type you specified does not exist. Try again.")
  }

  if (!is.null(latitude)) {
    if (!is.numeric(latitude)) {
      stop("The 'latitude' parameter must be a numeric value.")
    }
  }

  if (!is.null(longitude)) {
    if (!is.numeric(longitude)) {
      stop("The 'longitude' parameter must be a numeric value.")
    }
  }

  if (!is.null(azimuth_true)) {
    if (!is.numeric(azimuth_true)) {
      stop("The 'azimuth_true' parameter must be a numeric value.")
    }
  }

  if (!is.null(elevation_agl)) {
    if (!is.numeric(elevation_agl)) {
      stop("The 'elevation_agl' parameter must be a numeric value.")
    }
  }

  if (!is.null(elevation_msl)) {
    if (!is.numeric(elevation_msl)) {
      stop("The 'elevation_msl' parameter must be a numeric value.")
    }
  }

  if (inherits(object, "response")) {
    extension <- tolower(tools::file_ext(sub("[?#].*$", "", object$url)))
    file <- object$content
    if (is.null(metadata) && is.raw(file) && length(file)) {
      metadata_path <- tempfile(fileext = paste0(".", extension))
      on.exit(unlink(metadata_path), add = TRUE)
      writeBin(file, metadata_path)
    }
  } else if (is.character(object) && length(object) == 1L) {
    extension <- tolower(tools::file_ext(object))
    if (
      !extension %in%
        c("jpg", "jpeg", "png", "gif", "bmp", "tif", "tiff", "heic", "heif")
    ) {
      stop(
        "The file extension is not recognized as an image. Please provide a valid image file."
      )
    }
    metadata_path <- object
    file <- readBin(object, "raw", n = file.size(object))
  } else {
    stop("Provide an image path or a response containing image bytes.")
  }
  if (!is.raw(file) || !length(file)) {
    stop("The image file is empty or could not be read.")
  }
  if (is.null(metadata)) {
    metadata <- readACImageMetadata(metadata_path)
  } else if (!is.data.frame(metadata) || nrow(metadata) != 1L) {
    stop("Provide one metadata row from readACImageMetadata().")
  }

  if (is.null(datetime) || (length(datetime) == 1L && is.na(datetime))) {
    datetime <- metadata$datetime
  }
  if (is.character(datetime)) {
    datetime <- as.POSIXct(datetime, tz = "UTC")
  }
  if (
    !inherits(datetime, "POSIXct") ||
      length(datetime) != 1L ||
      !is.finite(datetime)
  ) {
    stop(
      "Supply a valid datetime when the image lacks a capture time with a UTC offset."
    )
  }
  datetime <- lubridate::floor_date(datetime, "second")

  if (!is.null(fetch_datetime)) {
    if (inherits(fetch_datetime, "character")) {
      fetch_datetime <- as.POSIXct(fetch_datetime, tz = "UTC")
    }
    if (!inherits(fetch_datetime, "POSIXct")) {
      stop(
        "fetch_datetime must be a POSIXct object or something that can be coerced to one."
      )
    }
  }

  explicit_coords <- length(latitude) == 1L &&
    length(longitude) == 1L &&
    is.finite(latitude) &&
    is.finite(longitude) &&
    abs(latitude) <= 90 &&
    abs(longitude) <= 180
  position_source <- if (explicit_coords) "manual" else NA_character_
  if (
    !explicit_coords && !is.na(metadata$latitude) && !is.na(metadata$longitude)
  ) {
    latitude <- metadata$latitude
    longitude <- metadata$longitude
    position_source <- "exif"
  }
  if (
    (is.null(azimuth_true) || is.na(azimuth_true)) &&
      !is.na(metadata$azimuth_true)
  ) {
    azimuth_true <- metadata$azimuth_true
  }
  if (
    (is.null(elevation_msl) || is.na(elevation_msl)) &&
      !is.na(metadata$elevation_msl)
  ) {
    elevation_msl <- metadata$elevation_msl
  }
  if (is.null(description) && !is.na(metadata$description)) {
    description <- metadata$description
  }
  if (is.null(tags) && !is.na(metadata$keywords)) {
    keywords <- trimws(strsplit(metadata$keywords, ";", fixed = TRUE)[[1]])
    tags <- unique(keywords[nzchar(keywords)])
  }

  series_id <- FALSE
  if (!is.null(img_series_id)) {
    series <- DBI::dbGetQuery(
      con,
      "SELECT s.img_series_id, s.location_id, l.latitude, l.longitude,
              dc.conversion_m
       FROM files.image_series s
       LEFT JOIN public.locations l ON l.location_id = s.location_id
       LEFT JOIN public.datum_conversions dc
         ON dc.location_id = s.location_id AND dc.current IS TRUE
       WHERE s.img_series_id = $1",
      params = list(img_series_id)
    )
    if (!nrow(series)) {
      stop(
        "The img_series_id you specified does not exist. Try again. If you need to create a new entry see the help file."
      )
    } else {
      img_series_id <- series$img_series_id[[1]]
      location <- series$location_id[[1]]
      latitude <- series$latitude[[1]]
      longitude <- series$longitude[[1]]
      position_source <- "location"
      if (is.null(elevation_msl)) {
        elevation_msl <- series$conversion_m[[1]]
      }
      if (is.na(location)) {
        stop(
          "The img_series_id you specified does not have a location_id associated with it. Try again."
        )
      }
    }
    series_id <- TRUE
  } else {
    # No image_series_id, so we need to make sure a location is associated OR that a lat/long is provided

    if (is.null(location)) {
      if (is.na(position_source)) {
        stop(
          "Supply a linked location or a valid coordinate pair when the image has no usable GPS coordinates."
        )
      }
    } else {
      # Make sure the location_id exists in the database
      if (length(location) > 1) {
        stop("You can only specify one location at a time.")
      }
      location_id <- DBI::dbGetQuery(
        con,
        "SELECT l.location_id, l.latitude, l.longitude, dc.conversion_m
         FROM public.locations l
         LEFT JOIN public.datum_conversions dc
           ON dc.location_id = l.location_id AND dc.current IS TRUE
         WHERE l.location_id = $1",
        params = list(location)
      )
      if (!nrow(location_id)) {
        stop("The location_id you specified does not exist.")
      }
      # A one-off photo can be taken away from the site it documents. Keep a
      # complete camera coordinate pair and use the site when it is missing.
      if (is.na(position_source)) {
        latitude <- location_id$latitude[[1]]
        longitude <- location_id$longitude[[1]]
        position_source <- "location"
      }
      if (is.null(elevation_msl)) {
        elevation_msl <- location_id$conversion_m[[1]]
      }
    }
  }

  file_hex <- paste0(file, collapse = "")
  share_with_json <- jsonlite::toJSON(
    as.character(share_with),
    auto_unbox = FALSE
  )
  tags_json <- jsonlite::toJSON(tags, auto_unbox = FALSE, null = "null")
  fetch_datetime_db <- if (is.null(fetch_datetime)) {
    as.POSIXct(NA, tz = "UTC")
  } else {
    fetch_datetime
  }
  description_db <- if (is.null(description)) NA_character_ else description
  owner_db <- if (is.null(owner)) NA_integer_ else as.integer(owner)
  contributor_db <- if (is.null(contributor)) {
    NA_integer_
  } else {
    as.integer(contributor)
  }
  series_db <- if (series_id) as.integer(img_series_id) else NA_integer_
  location_db <- if (is.null(location)) NA_integer_ else as.integer(location)
  azimuth_db <- if (is.null(azimuth_true)) NA_real_ else azimuth_true
  elevation_agl_db <- if (is.null(elevation_agl)) NA_real_ else elevation_agl
  elevation_msl_db <- if (is.null(elevation_msl)) NA_real_ else elevation_msl
  metadata_params <- list(
    metadata$gps_horizontal_accuracy_m,
    position_source,
    metadata$camera_make,
    metadata$camera_model,
    metadata$azimuth_magnetic,
    metadata$gps_ellipsoidal_height_m
  )

  activeTrans <- FALSE
  tryCatch(
    {
      # dbTransBegin returns TRUE only when this function opened the transaction.
      activeTrans <- dbTransBegin(con)

      existing_id <- integer()
      if (series_id) {
        existing_id <- DBI::dbGetQuery(
          con,
          "SELECT image_id
           FROM files.images
           WHERE datetime = $1 AND img_series_id = $2",
          params = list(datetime, img_series_id)
        )$image_id
      }

      saved <- if (length(existing_id)) {
        warning(
          "There is already an image in the database for this img_series_id and datetime ",
          datetime,
          ". Updating the image, keeping the same img_id."
        )
        DBI::dbGetQuery(
          con,
          "UPDATE files.images
           SET fetch_datetime = COALESCE($1, fetch_datetime),
               description = COALESCE($2, description),
               owner = COALESCE($3, owner),
               contributor = COALESCE($4, contributor),
               share_with = ARRAY(
                 SELECT jsonb_array_elements_text($5::jsonb)
               ),
               format = $6,
               file = decode($7, 'hex'),
               tags = CASE WHEN $8::jsonb = 'null'::jsonb THEN tags
                           ELSE ARRAY(
                             SELECT jsonb_array_elements_text($8::jsonb)
                           ) END,
               azimuth_true = COALESCE($9, azimuth_true),
               elevation_agl_m = COALESCE($10, elevation_agl_m),
               elevation_msl_m = COALESCE($11, elevation_msl_m),
               gps_horizontal_accuracy_m = $12,
               position_source = COALESCE(position_source, $13),
               camera_make = $14,
               camera_model = $15,
               azimuth_magnetic = $16,
               gps_ellipsoidal_height_m = $17
           WHERE image_id = $18
           RETURNING image_id",
          params = c(
            list(
              fetch_datetime_db,
              description_db,
              owner_db,
              contributor_db,
              share_with_json,
              extension,
              file_hex,
              tags_json,
              azimuth_db,
              elevation_agl_db,
              elevation_msl_db
            ),
            metadata_params,
            list(existing_id[[1]])
          )
        )
      } else {
        DBI::dbGetQuery(
          con,
          "INSERT INTO files.images (
             img_series_id, datetime, fetch_datetime, description, share_with,
             location_id, latitude, longitude, format, file, image_type_id,
             owner, contributor, tags, azimuth_true, elevation_agl_m,
             elevation_msl_m, gps_horizontal_accuracy_m, position_source,
             camera_make, camera_model, azimuth_magnetic, gps_ellipsoidal_height_m
           )
           VALUES (
             $1, $2, $3, $4,
             ARRAY(SELECT jsonb_array_elements_text($5::jsonb)),
             $6, $7, $8, $9, decode($10, 'hex'), $11, $12, $13,
             CASE WHEN $14::jsonb = 'null'::jsonb THEN NULL
                  ELSE ARRAY(
                    SELECT jsonb_array_elements_text($14::jsonb)
                  ) END,
             $15, $16, $17, $18, $19, $20, $21, $22, $23
           )
           ON CONFLICT (file_hash) DO UPDATE SET
             img_series_id = COALESCE(EXCLUDED.img_series_id, files.images.img_series_id),
             datetime = EXCLUDED.datetime,
             fetch_datetime = COALESCE(EXCLUDED.fetch_datetime, files.images.fetch_datetime),
             description = COALESCE(EXCLUDED.description, files.images.description),
             share_with = EXCLUDED.share_with,
             location_id = COALESCE(EXCLUDED.location_id, files.images.location_id),
             latitude = EXCLUDED.latitude,
             longitude = EXCLUDED.longitude,
             format = EXCLUDED.format,
             image_type_id = EXCLUDED.image_type_id,
             owner = COALESCE(EXCLUDED.owner, files.images.owner),
             contributor = COALESCE(EXCLUDED.contributor, files.images.contributor),
             tags = COALESCE(EXCLUDED.tags, files.images.tags),
             azimuth_true = COALESCE(EXCLUDED.azimuth_true, files.images.azimuth_true),
             elevation_agl_m = COALESCE(EXCLUDED.elevation_agl_m, files.images.elevation_agl_m),
             elevation_msl_m = COALESCE(EXCLUDED.elevation_msl_m, files.images.elevation_msl_m),
             gps_horizontal_accuracy_m = COALESCE(EXCLUDED.gps_horizontal_accuracy_m, files.images.gps_horizontal_accuracy_m),
             position_source = EXCLUDED.position_source,
             camera_make = COALESCE(EXCLUDED.camera_make, files.images.camera_make),
             camera_model = COALESCE(EXCLUDED.camera_model, files.images.camera_model),
             azimuth_magnetic = COALESCE(EXCLUDED.azimuth_magnetic, files.images.azimuth_magnetic),
             gps_ellipsoidal_height_m = COALESCE(EXCLUDED.gps_ellipsoidal_height_m, files.images.gps_ellipsoidal_height_m)
           RETURNING image_id",
          params = c(
            list(
              series_db,
              datetime,
              fetch_datetime_db,
              description_db,
              share_with_json,
              location_db,
              latitude,
              longitude,
              extension,
              file_hex,
              image_type,
              owner_db,
              contributor_db,
              tags_json,
              azimuth_db,
              elevation_agl_db,
              elevation_msl_db
            ),
            metadata_params
          )
        )
      }

      if (nrow(saved) != 1L) {
        stop("Could not obtain the saved image ID.")
      }

      if (series_id) {
        DBI::dbExecute(
          con,
          "UPDATE files.image_series
           SET first_img = LEAST(COALESCE(first_img, $1), $1),
               last_img = GREATEST(COALESCE(last_img, $1), $1),
               last_new_img = NOW()
           WHERE img_series_id = $2",
          params = list(datetime, img_series_id)
        )
      }

      if (activeTrans) {
        DBI::dbExecute(con, "COMMIT;")
      }
      if (isTRUE(return_id)) saved$image_id[[1]] else TRUE
    },
    error = function(e) {
      if (activeTrans) {
        DBI::dbExecute(con, "ROLLBACK")
      }
      stop("An error occurred while inserting the image: ", e$message)
    }
  )
}
