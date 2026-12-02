#' Get HRDPA rasters
#'
#' @param parameter The parameter for which to get new rasters. Currently only "APCP_Sfc" (accumulation at surface) are output by ECCC; you can specify either 'APCP-Accum6h_Sfc' or 'APCP_Accum24h_Sfc'.
#' @param start_datetime The datetime from which to start looking for new rasters. Coerced to POSIXct, timezone UTC. At present, HRDPA rasters are only available for 30 days in the past, so earlier start datetimes will be adjusted to 30 days ago for speed.
#' @param clip The area with which to clip the rasters. Supply one or more
#'   two-letter province or territory abbreviations as per the [Canadian Census](https://www12.statcan.gc.ca/census-recensement/2021/ref/dict/tab/index-eng.cfm?ID=t1_8)
#'   to use their combined 300 km buffered boundary. Alternatively, supply an
#'   unnamed numeric EPSG:4326 vector in `north`, `west`, `south`, `east` order, a named
#'   numeric vector or named list using either those names or `xmin`, `xmax`,
#'   `ymin`, and `ymax`, or a [terra::SpatExtent]. JSON arrays and named JSON
#'   objects passed through `source_fx_args` are supported. Set to `NULL` for
#'   no clip.
#'
#' @return A list of lists, where each element consists of the target raster as well as associated attributes.
#' @export
#'

downloadHRDPA <- function(parameter, start_datetime, clip = NULL) {
  clip_spec <- raster_clip_normalize(clip)

  # Let terra/GDAL verify the Datamart's certificate (see use_eccc_ca())
  restore_ca <- use_eccc_ca()
  on.exit(restore_ca(), add = TRUE)

  if (!inherits(start_datetime, "POSIXct")) {
    start_datetime <- as.POSIXct(start_datetime, tz = "UTC")
  } else {
    attr(start_datetime, "tzone") <- "UTC"
  }

  if (start_datetime < (Sys.time() - 30 * 24 * 60 * 60)) {
    message(
      "HRDPA rasters are only available for the past 30 days; adjusting start_datetime accordingly."
    )
    start_datetime <- Sys.time() - 30 * 24 * 60 * 60
  }

  # Check if there already exists a temporary file with the required interval, location, start_datetime, and end_datetime.
  saved_files <- list.files(paste0(tempdir(), "/downloadHRDPA"))
  if (length(saved_files) == 0) {
    file_exists <- FALSE
  } else {
    saved_files <- data.frame(
      file = saved_files,
      datetime = as.POSIXct(saved_files, format = "%Y%m%d%H%M.rds")
    )
    ok <- saved_files[saved_files$datetime > Sys.time() - 10 * 60, ]
    if (nrow(ok) > 0) {
      target_file <- saved_files[
        order(saved_files$datetime, decreasing = TRUE),
      ][1, ]
      available <- readRDS(paste0(
        tempdir(),
        "/downloadHRDPA/",
        target_file$file
      ))
      file_exists <- TRUE
    } else {
      file_exists <- FALSE
    }
  }
  # If there is no file that matches necessary use, download and save for later
  if (!file_exists) {
    seq_days <- seq.Date(
      as.Date(start_datetime),
      as.Date(.POSIXct(Sys.time(), tz = "UTC")),
      by = "day"
    )
    available <- data.frame()
    for (i in 1:length(seq_days)) {
      day <- seq_days[i]
      for (j in c("00", "06", "12", "18")) {
        tryCatch(
          {
            files <- suppressWarnings(rvest::session(paste0(
              "https://dd.weather.gc.ca/",
              gsub("-", "", day),
              "/WXO-DD/model_hrdpa/2.5km/",
              j,
              "/"
            ))) |>
              rvest::html_elements(xpath = '//*[contains(@href, ".grib2")]') |>
              rvest::html_attr("href")
            files <- files[grep(parameter, files)] # only retain the files we're interested in
            tmp <- data.frame(
              file = files,
              datetime = as.POSIXct(
                substr(files, 1, 11),
                format = "%Y%m%dT%H",
                tz = "UTC"
              ),
              prelim = FALSE,
              path = paste0(
                "https://dd.weather.gc.ca/",
                gsub("-", "", day),
                "/WXO-DD/model_hrdpa/2.5km/",
                j,
                "/",
                files
              )
            )
            available <- rbind(available, tmp)
          },
          error = function(e) {
            message(paste0(
              "No HRDPA raster available for ",
              day,
              " at ",
              j,
              " UTC"
            ))
          }
        )
      }
    }

    available[grep("Prelim", available$file), "prelim"] <- TRUE
    suppressWarnings(dir.create(paste0(tempdir(), "/downloadHRDPA")))
    name <- gsub(" ", "", Sys.time())
    name <- gsub("-", "", name)
    name <- substr(gsub(":", "", name), 1, 12)
    saveRDS(available, paste0(tempdir(), "/downloadHRDPA/", name, ".rds"))
  }

  # Now filter by start_datetime, discard prelim rasters if non-prelim exists
  available <- available[available$datetime >= start_datetime, ]
  available <- available[order(available$datetime), ]
  duplicates <- duplicated(available$datetime, fromLast = TRUE) |
    duplicated(available$datetime)
  available <- available[!(available$prelim & duplicates) | !duplicates, ]

  clip <- raster_clip_spatial(clip_spec)

  if (nrow(available) > 0) {
    message("downloadHRDPA: candidate rasters available. Downloading...")
    files <- list()

    # If interactive, show progress bar
    num_requests <- nrow(available)
    if (interactive()) {
      pb <- utils::txtProgressBar(min = 0, max = num_requests, style = 3)
      on.exit(close(pb), add = TRUE)
    }

    clipped <- FALSE
    for (i in 1:nrow(available)) {
      file <- list()
      if (interactive()) {
        utils::setTxtProgressBar(pb, i)
      }

      download_url <- available$path[i]
      rast <- terra::rast(download_url)[[1]]
      raster_units <- terra::units(rast) # Units is fetched now because the clip operation seems to remove them.
      if (
        is.null(raster_units) ||
          !length(raster_units) ||
          is.na(raster_units[1]) ||
          !nzchar(raster_units[1])
      ) {
        raster_units <- "kg/(m^2)"
      }
      file[["units"]] <- raster_units
      rast <- terra::project(rast, "epsg:4326") # Project to WGS84 (EPSG:4326)
      if (!clipped) {
        if (!is.null(clip) && identical(clip_spec$type, "provinces")) {
          clip <- terra::project(clip, rast) # project clip vector to crs of the raster
        }
        clipped <- TRUE # So that project doesn't happen after the first iteration
      }
      if (!is.null(clip)) {
        if (identical(clip_spec$type, "bbox")) {
          rast <- terra::crop(rast, clip)
        } else {
          rast <- terra::mask(rast, clip) # Makes NA values beyond the boundary of clip
          rast <- terra::trim(rast) # Trims the NA values
        }
      }
      file[["rast"]] <- rast
      # Check which parameter we're dealing with: 6h or 24h, based on if 'parameter' contains 6h or 24h
      file[["valid_from"]] <- if (grepl("6h", parameter)) {
        available[i, "datetime"] - 60 * 60 * 6
      } else {
        available[i, "datetime"] - 60 * 60 * 24
      }
      file[["valid_to"]] <- available[i, "datetime"]
      file[["flag"]] <- if (available[i, "prelim"]) "PRELIMINARY" else NA
      file[["source"]] <- download_url
      file[["issued"]] <- available[i, "issue"]
      file[["model"]] <- "HRDPA"
      files[[i]] <- file
    }
    files[["forecast"]] <- FALSE
    message("downloadHRDPA: finished downloading candidate rasters.")
  } else {
    message("downloadHRDPA: no new rasters found.")
    files <- NULL
  }
  return(files)
}
