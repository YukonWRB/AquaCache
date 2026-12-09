#' Daily update of hydro database
#'
#' @description
#'
#' This function is intended to be run on a daily or near-daily basis to ensure data integrity. Pulls in new data, calculates statistics where necessary, and performs cross-checks on several tables (see details for more information).
#'
#' @details
#'Calls several functions in sequence: [getNewContinuous()] to pull in new data into the measurements_continuous table and update daily statistics for those imports, [getNewDiscrete()] to pull in new data to the measurements_discrete table, [getNewImages()] to get new images in a series, [getNewRasters()] to get new model rasters, [update_hydat()] to check for a new HYDAT database version (hydrometric data from the WSC) and incorporate daily means which differ from those already calculated in the dabatabase, and [update_hydat_datums()] to update the datums table with any new datums present in HYDAT.
#'
#' Note that new timeseries should be added using function [addACTimeseries()].
#'
#' Continuous and discrete series participate when they have an active fetch
#' assignment. A selected `downloadAquarius` assignment needs credentials in
#' `.Renviron` or in its `source_fx_args`; see [downloadAquarius()].
#'
#' @param con  A connection to the database, created with [DBI::dbConnect()] or using the utility function [AquaConnect()]. NULL will create a connection and close it afterwards, otherwise it's up to you to close it after.
#' @param timeseries_id The timeseries_ids you wish to have updated, as character or numeric vector. Defaults to "all".
#' @param sample_series_id The sample_series_ids you wish to have updated, as character or numeric vector. Defaults to "all".
#' @param active Sets behavior for import of new data. If set to 'default', the function will look to the column 'active' in the 'timeseries', 'image_series', or 'raster_series_index' tables to determine if new data should be fetched. If set to 'all', the function will ignore the 'active' column and import all data.
#' @param continuous If TRUE, will update continuous data. Default is TRUE.
#' @param discrete If TRUE, will update discrete data. Default is TRUE.
#' @param hydat If TRUE, will check for new HYDAT data and update continuous.timeseries in the database if needed. Default is TRUE.
#' @param images If TRUE, will fetch new images. Default is TRUE.
#' @param rasters If TRUE, will fetch new rasters. Default is TRUE.
#'
#' @return The database is updated in-place, and diagnostic messages are printed to the console.
#' @export

dailyUpdate <- function(
  con = NULL,
  timeseries_id = "all",
  sample_series_id = "all",
  active = 'default',
  continuous = TRUE,
  discrete = TRUE,
  hydat = TRUE,
  images = TRUE,
  rasters = TRUE
) {
  if (!active %in% c('default', 'all')) {
    stop("Parameter 'active' must be either 'default' or 'all'.")
  }

  function_start <- Sys.time()
  message(" ")
  message("dailyUpdate start at ", Sys.time())

  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  DBI::dbExecute(con, "SET timezone = 'UTC'")

  if (timeseries_id[1] == "all") {
    continuous_ts <- DBI::dbGetQuery(
      con,
      "SELECT timeseries_id, last_daily_calculation, active
       FROM continuous.timeseries t
       WHERE EXISTS (
         SELECT 1
         FROM continuous.timeseries_source_adapters tsa
         JOIN public.source_adapter_capabilities capability
           ON capability.source_fx = tsa.source_fx
          AND capability.data_domain = tsa.data_domain
         WHERE tsa.timeseries_id = t.timeseries_id
           AND tsa.active
           AND tsa.fetch_priority IS NOT NULL
           AND capability.forecast_update_fx IS NULL
       )"
    )
  } else {
    continuous_ts <- DBI::dbGetQuery(
      con,
      paste0(
        "SELECT timeseries_id, last_daily_calculation, active
         FROM continuous.timeseries t
         WHERE timeseries_id IN (",
        paste(timeseries_id, collapse = ", "),
        ") AND EXISTS (
           SELECT 1
           FROM continuous.timeseries_source_adapters tsa
           JOIN public.source_adapter_capabilities capability
             ON capability.source_fx = tsa.source_fx
            AND capability.data_domain = tsa.data_domain
           WHERE tsa.timeseries_id = t.timeseries_id
             AND tsa.active
             AND tsa.fetch_priority IS NOT NULL
             AND capability.forecast_update_fx IS NULL
         )"
      )
    )
    if (length(timeseries_id) != nrow(continuous_ts)) {
      fail <- timeseries_id[!(timeseries_id %in% continuous_ts$timeseries_id)]
      ifelse(
        (length(fail) == 1),
        warning(
          "Could not find one of the timeseries_ids that you specified: ID ",
          fail,
          " has no active observation fetch assignment or is missing from the database."
        ),
        warning(
          "Could not find some of the timeseries_ids that you specified: IDs ",
          paste(fail, collapse = ", "),
          " have no active observation fetch assignment or are missing from the database."
        )
      )
    }
  }

  if (active == 'default') {
    continuous_ts <- continuous_ts[continuous_ts$active, ]
  }

  #Get new data ################
  if (continuous) {
    if (nrow(continuous_ts) > 0) {
      message(
        "Getting continuous information up to date with getNewContinuous..."
      )
      tryCatch(
        {
          rt_start <- Sys.time()
          getNewContinuous(
            con = con,
            timeseries_id = continuous_ts$timeseries_id
          )
          rt_duration <- Sys.time() - rt_start
          message(
            "getNewContinuous executed in ",
            round(rt_duration[[1]], 2),
            " ",
            units(rt_duration),
            "."
          )
        },
        error = function(e) {
          warning(
            "dailyUpdate: error fetching new continuous data. Returned message: ",
            e$message
          )
        }
      )
    }
  }

  if (discrete) {
    if (sample_series_id[1] == "all") {
      discrete_ids <- DBI::dbGetQuery(
        con,
        "SELECT sample_series_id
         FROM discrete.sample_series ss
         WHERE EXISTS (
           SELECT 1
           FROM discrete.sample_series_source_adapters ssa
           WHERE ssa.sample_series_id = ss.sample_series_id
             AND ssa.active
             AND ssa.fetch_priority IS NOT NULL
         )"
      )
    } else {
      discrete_ids <- DBI::dbGetQuery(
        con,
        paste0(
          "SELECT sample_series_id
           FROM discrete.sample_series ss
           WHERE sample_series_id IN (",
          paste(sample_series_id, collapse = ", "),
          ") AND EXISTS (
             SELECT 1
             FROM discrete.sample_series_source_adapters ssa
             WHERE ssa.sample_series_id = ss.sample_series_id
               AND ssa.active
               AND ssa.fetch_priority IS NOT NULL
           )"
        )
      )
      if (length(sample_series_id) != nrow(discrete_ids)) {
        fail <- sample_series_id[
          !(sample_series_id %in% discrete_ids$sample_series_id)
        ]
        ifelse(
          (length(fail) == 1),
          warning(
            "Could not find one of the sample_series_ids that you specified: ID ",
            fail,
            " is missing from the database."
          ),
          warning(
            "Could not find some of the sample_series_ids that you specified: IDs ",
            paste(fail, collapse = ", "),
            " are missing from the database."
          )
        )
      }
    }
    if (nrow(discrete_ids) > 0) {
      message("Getting discrete information up to date with getNewDiscrete...")
      tryCatch(
        {
          disc_start <- Sys.time()
          getNewDiscrete(
            con = con,
            sample_series_id = discrete_ids$sample_series_id,
            location_id = NULL,
            sub_location_id = NULL
          )
          disc_duration <- Sys.time() - disc_start
          message(
            "getNewDiscrete executed in ",
            round(disc_duration[[1]], 2),
            " ",
            units(disc_duration),
            "."
          )
        },
        error = function(e) {
          warning(
            "dailyUpdate: error fetching new discrete data. Returned message: ",
            e$message
          )
        }
      )
    }
  }

  if (images) {
    message("Getting new images with getNewImages...")
    tryCatch(
      {
        img_start <- Sys.time()
        getNewImages(con = con, active = active)
        img_duration <- Sys.time() - img_start
        message(
          "getNewImages executed in ",
          round(img_duration[[1]], 2),
          " ",
          units(img_duration),
          "."
        )
      },
      error = function(e) {
        warning(
          "dailyUpdate: error fetching new images. Returned message: ",
          e$message
        )
      }
    )
  }

  if (rasters) {
    message("Getting new rasters with getNewRasters...")
    tryCatch(
      {
        ras_start <- Sys.time()
        getNewRasters(con = con, active = active)
        ras_duration <- Sys.time() - ras_start
        message(
          "getNewRasters executed in ",
          round(ras_duration[[1]], 2),
          " ",
          units(ras_duration),
          "."
        )
      },
      error = function(e) {
        warning(
          "dailyUpdate: error fetching new rasters. Returned message: ",
          e$message
        )
      }
    )
  }

  ### Check for a new version of HYDAT, update continuous.timeseries in the database if needed. #####
  if (hydat) {
    message(
      "Checking for new HYDAT database on this computer and determining the version last used for updating timeseries with update_hydat..."
    )
    tryCatch(
      {
        hy_start <- Sys.time()
        suppressMessages({
          new_hydat <- update_hydat(con = con)
        }) # This function will run for flow and level for each station, even if one of the two is not currently in the HYDAT database. This allows for new data streams to be incorporated seamlessly, either because HYDAT covers a station already reporting but only in realtime or because a flow/level only station is reporting the other param.
        if (new_hydat) {
          hy_duration <- Sys.time() - hy_start
          message(
            "A new version of HYDAT was detected. Timeseries were updated in ",
            round(hy_duration[[1]], 2),
            " ",
            units(hy_duration),
            "."
          )
          # check WSC stations for new datums and check datums table for new entries
          message("Checking if latest version of HYDAT has new datums...")
          update_hydat_datums(con = con)
        } else {
          message("HYDAT database is already up to date")
        }
      },
      error = function(e) {
        warning(
          "dailyUpdate: error when checking for new HYDAT database or when updating datums. Returned message: ",
          e$message
        )
      }
    )
  }

  try(
    # In a try in case the user doesn't have update permissions on internal_status
    {
      DBI::dbExecute(
        con,
        "UPDATE information.internal_status SET value = NOW() WHERE event = 'last_update_daily'"
      )
    },
    silent = TRUE
  )

  total_diff <- Sys.time() - function_start
  message(
    "Total elapsed time for dailyUpdate: ",
    round(total_diff[[1]], 2),
    " ",
    units(total_diff),
    ". End of function."
  )
} #End of function
