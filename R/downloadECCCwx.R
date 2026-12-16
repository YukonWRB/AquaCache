#' Get realtime data from ECCC met locations (observations)
#'
#'@description
#'
#' Fetches historical climate observations directly from ECCC's GeoMet OGC API.
#' The complete station response is cached in the session temporary directory,
#' so multiple timeseries for the same station and interval share one download.
#' Cached files covering a broader date range are reused for narrower requests.
#'
#' @param location An ECCC numeric Station ID (`STN_ID`) or seven-character
#'   Climate ID (`CLIMATE_IDENTIFIER`). Station metadata is available from the
#'   ECCC `climate-stations` GeoMet collection.
#' @param parameter The desired observation column. Existing weathercan-style
#'   names such as `"temp"`, `"wind_spd"`, `"wind_dir"`, `"mean_temp"`, and
#'   `"total_precip"` remain supported for compatibility.
#' @param start_datetime Specify as class Date, POSIXct OR as character string which can be interpreted as POSIXct. If character, UTC offset of 0 will be assigned, otherwise conversion to UTC 0 will be performed on POSIXct class input. If date, time will default to 00:00 to capture whole day.
#' @param end_datetime Specify as class Date, POSIXct OR as character string which can be interpreted as POSIXct. If character, UTC offset of 0 will be assigned, otherwise conversion to UTC 0 will be performed on POSIXct class input. If Date, time will default to 23:59:59 to capture whole day.
#' @param interval One of `"hour"`, `"day"`, or `"month"`. Monthly
#'   observations are timestamped at the end of their calendar month, expressed
#'   as midnight UTC on the first day of the following month.
#' @param con A connection to the aquacache database, necessary to allow for the mapping of Aquarius approvals, grades, and qualifiers to the database. If left NULL connection will be made and closed automatically.
#'
#' @return A data.frame of hydrometric data, with datetimes in UTC-0.
#' @export

downloadECCCwx <- function(
  location,
  parameter,
  start_datetime,
  end_datetime = Sys.time(),
  interval,
  con = NULL
) {
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  # Checking start_datetime parameter
  tryCatch(
    {
      if (inherits(start_datetime, "character") & nchar(start_datetime) > 10) {
        # Does not necessarily default to 0 hour.
        start_datetime <- as.POSIXct(start_datetime, tz = "UTC")
      } else if (inherits(start_datetime, "POSIXct")) {
        attr(start_datetime, "tzone") <- "UTC"
      } else if (
        inherits(start_datetime, "Date") |
          (inherits(start_datetime, "character") & nchar(start_datetime) == 10)
      ) {
        # defaults to 0 hour
        start_datetime <- as.POSIXct(start_datetime, tz = "UTC")
      } else {
        stop("Parameter start_datetime could not be coerced to POSIXct.")
      }
    },
    error = function(e) {
      stop("Failed to convert parameter start_datetime to POSIXct.")
    }
  )

  # Checking end_datetime parameter
  tryCatch(
    {
      if (inherits(end_datetime, "character") & nchar(end_datetime) > 10) {
        # Does not necessarily default to 0 hour.
        end_datetime <- as.POSIXct(end_datetime, tz = "UTC")
      } else if (inherits(end_datetime, "POSIXct")) {
        attr(end_datetime, "tzone") <- "UTC"
      } else if (
        inherits(end_datetime, "Date") |
          (inherits(end_datetime, "character") & nchar(end_datetime) == 10)
      ) {
        # defaults to very end of day
        end_datetime <- as.POSIXct(end_datetime, tz = "UTC")
        end_datetime <- end_datetime + 60 * 60 * 23.9999
      } else {
        stop("Parameter end_datetime could not be coerced to POSIXct.")
      }
    },
    error = function(e) {
      stop("Failed to convert parameter end_datetime to POSIXct.")
    }
  )

  dl <- NULL
  cache_file <- dlECCCwx_find_cache(
    location = location,
    interval = interval,
    start_datetime = start_datetime,
    end_datetime = end_datetime
  )
  if (!is.null(cache_file)) {
    dl <- tryCatch(
      dlECCCwx_load_cache(cache_file),
      error = function(e) NULL
    )
  }

  # If there is no file that matches necessary use, download
  if (is.null(dl)) {
    # Fetch one extra day because daily products are timestamped at the end of
    # their observation period and hourly station records use local-day fields.
    start_date <- as.Date(start_datetime, tz = "UTC") - 1L
    if (identical(interval, "month")) {
      start_date <- lubridate::floor_date(start_date, "month")
    }
    dl <- downloadECCCObservations(
      stations = location,
      start = start_date,
      end = as.Date(end_datetime, tz = "UTC") + 1L,
      interval = interval,
      quiet = TRUE
    )
    dl <- dlECCCwx_compat_names(dl, interval)
    # Save the file to the tempdir, from which it will be deleted once the R session ends
    dir.create(dlECCCwx_cache_dir(), showWarnings = FALSE)
    save(
      dl,
      file = dlECCCwx_cache_path(
        location = location,
        interval = interval,
        start_datetime = start_datetime,
        end_datetime = end_datetime
      )
    )
  }

  # Extract the necessary information according to the parameter
  if (nrow(dl) > 0) {
    # Ensure that the parameter name exists in dl
    if (!(parameter %in% names(dl))) {
      stop(paste0(
        "downloadECCCwx: The parameter '",
        parameter,
        "' is not available in the downloaded data"
      ))
    }
    if ("time" %in% names(dl)) {
      # then it must be hourly
      data <- data.frame(datetime = dl$time, value = dl[[parameter]]) #Note the different subsetting because dl is a tibble.
    } else if ("date" %in% names(dl) && identical(interval, "month")) {
      period_end <- lubridate::ceiling_date(
        dl$date,
        "month",
        change_on_boundary = TRUE
      )
      data <- data.frame(
        datetime = as.POSIXct(period_end, tz = "UTC"),
        value = dl[[parameter]]
      )
    } else if (("date" %in% names(dl)) & !("time" %in% names(dl))) {
      # Must be daily or more
      data <- data.frame(
        datetime = as.POSIXct(dl$date, tz = "UTC") + 30 * 60 * 60, # Observations building daily values end at 6 UTC on following day (so values reported on the 24th include hours 07 to 23 on the 24th plus 00 to 06 on the 25th)
        value = dl[[parameter]]
      ) # Note the different subsetting because dl is a tibble.
    } else {
      stop("downloadECCCwx: Column named 'time' or 'date' has not been found.")
    }
    data <- data[
      data$datetime >= start_datetime &
        data$datetime <= end_datetime &
        !is.na(data$value),
    ]
    if (nrow(data) > 0) {
      # Get organization_id for 'Environment and Climate Change Canada'
      organization_id <- DBI::dbGetQuery(
        con,
        "SELECT organization_id FROM public.organizations
     WHERE lower(organization_code) = 'eccc' OR name = 'Environment and Climate Change Canada'
     ORDER BY (lower(organization_code) = 'eccc') DESC LIMIT 1"
      )[1, 1]
      if (is.na(organization_id)) {
        # Create a new organization entry for ECCC if it doesn't already exist, and get the new organization_id
        organization_id <- DBI::dbGetQuery(
          con,
          "INSERT INTO public.organizations (name, name_fr, organization_code) VALUES ($1, $2, 'ECCC') RETURNING organization_id;",
          params = list(
            'Environment and Climate Change Canada',
            'Environnement et Changement Climatique Canada'
          )
        )[1, 1]
      }

      grade_unspecified <- DBI::dbGetQuery(
        con,
        "SELECT grade_type_id FROM public.grade_types WHERE grade_type_code = 'UNS'"
      )[1, 1]
      approval_unspecified <- DBI::dbGetQuery(
        con,
        "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = 'UNS'"
      )[1, 1]
      qualifier_unspecified <- DBI::dbGetQuery(
        con,
        "SELECT qualifier_type_id FROM public.qualifier_types WHERE qualifier_type_code = 'UNS'"
      )[1, 1]

      data$grade <- grade_unspecified
      data$approval <- approval_unspecified
      data$qualifier <- qualifier_unspecified
      data$owner <- organization_id
      data$contributor <- organization_id

      # Now check for wind direction and convert to what the database needs.
      if (parameter == "wind_dir") {
        data$value <- data$value * 10 # Convert from tens of degrees to degrees
      }
    }
  } else {
    data <- data.frame()
  }

  return(data)
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_cache_dir <- function() {
  file.path(tempdir(), "downloadECCCwx")
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_cache_filename <- function(
  location,
  interval,
  start_datetime,
  end_datetime
) {
  paste0(
    location,
    "_",
    interval,
    "_",
    format(as.Date(start_datetime, tz = "UTC"), "%Y-%m-%d"),
    "_",
    format(as.Date(end_datetime, tz = "UTC"), "%Y-%m-%d"),
    ".rdata"
  )
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_cache_path <- function(
  location,
  interval,
  start_datetime,
  end_datetime
) {
  file.path(
    dlECCCwx_cache_dir(),
    dlECCCwx_cache_filename(
      location = location,
      interval = interval,
      start_datetime = start_datetime,
      end_datetime = end_datetime
    )
  )
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_find_cache <- function(
  location,
  interval,
  start_datetime,
  end_datetime
) {
  cache_dir <- dlECCCwx_cache_dir()
  if (!dir.exists(cache_dir)) {
    return(NULL)
  }

  prefix <- paste0(location, "_", interval, "_")
  files <- list.files(cache_dir, pattern = "\\.rdata$")
  files <- files[startsWith(files, prefix)]
  if (length(files) == 0) {
    return(NULL)
  }

  bounds_chr <- substr(
    files,
    nchar(prefix) + 1L,
    nchar(files) - nchar(".rdata")
  )
  bounds <- strsplit(bounds_chr, "_", fixed = TRUE)
  valid <- lengths(bounds) == 2L
  if (!any(valid)) {
    return(NULL)
  }

  files <- files[valid]
  bounds <- bounds[valid]
  cache_start <- as.Date(vapply(bounds, `[[`, character(1), 1L))
  cache_end <- as.Date(vapply(bounds, `[[`, character(1), 2L))
  valid_dates <- !is.na(cache_start) & !is.na(cache_end)
  if (!any(valid_dates)) {
    return(NULL)
  }

  files <- files[valid_dates]
  cache_start <- cache_start[valid_dates]
  cache_end <- cache_end[valid_dates]

  requested_start <- as.Date(start_datetime, tz = "UTC")
  requested_end <- as.Date(end_datetime, tz = "UTC")
  covers_request <- cache_start <= requested_start & cache_end >= requested_end
  if (!any(covers_request)) {
    return(NULL)
  }

  candidate_files <- files[covers_request]
  candidate_start <- cache_start[covers_request]
  candidate_end <- cache_end[covers_request]
  widths <- as.integer(candidate_end - candidate_start)
  file.path(cache_dir, candidate_files[[which.min(widths)]])
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_load_cache <- function(cache_file) {
  cache_env <- new.env(parent = emptyenv())
  load(cache_file, envir = cache_env)
  if (!exists("dl", envir = cache_env, inherits = FALSE)) {
    stop("downloadECCCwx: Cached weather data is missing object 'dl'.")
  }

  get("dl", envir = cache_env, inherits = FALSE)
}

#' downloadECCCwx helper
#' @keywords internal
#' @noRd
dlECCCwx_compat_names <- function(data, interval) {
  if (!nrow(data)) {
    return(data)
  }

  aliases <- c(
    utc_date = "time",
    local_date = "date",
    dew_point_temp = "dew_point",
    dew_point_temp_flag = "dew_point_flag",
    relative_humidity = "rel_hum",
    relative_humidity_flag = "rel_hum_flag",
    station_pressure = "stn_press",
    station_pressure_flag = "stn_press_flag",
    wind_direction = "wind_dir",
    wind_direction_flag = "wind_dir_flag",
    wind_speed = "wind_spd",
    wind_speed_flag = "wind_spd_flag",
    precip_amount = "precip_amt",
    precip_amount_flag = "precip_amt_flag",
    weather_eng_desc = "weather",
    windchill = "wind_chill",
    windchill_flag = "wind_chill_flag",
    humidex = "hmdx",
    humidex_flag = "hmdx_flag",
    max_temperature = "max_temp",
    max_temperature_flag = "max_temp_flag",
    min_temperature = "min_temp",
    min_temperature_flag = "min_temp_flag",
    mean_temperature = "mean_temp",
    mean_temperature_flag = "mean_temp_flag",
    heating_degree_days = "heat_deg_days",
    heating_degree_days_flag = "heat_deg_days_flag",
    cooling_degree_days = "cool_deg_days",
    cooling_degree_days_flag = "cool_deg_days_flag",
    total_precipitation = "total_precip",
    total_precipitation_flag = "total_precip_flag",
    snow_on_ground = "snow_grnd",
    snow_on_ground_flag = "snow_grnd_flag",
    direction_max_gust = "dir_max_gust",
    direction_max_gust_flag = "dir_max_gust_flag",
    speed_max_gust = "spd_max_gust",
    speed_max_gust_flag = "spd_max_gust_flag",
    total_snowfall = "total_snow",
    snow_on_ground_last_day = "snow_grnd"
  )
  present <- intersect(names(aliases), names(data))
  names(data)[match(present, names(data))] <- unname(aliases[present])

  if (identical(interval, "hour") && "time" %in% names(data)) {
    data$time <- eccc_as_utc(data$time)
  } else if ("date" %in% names(data)) {
    date <- substr(as.character(data$date), 1L, 10L)
    month <- !is.na(date) & grepl("^[0-9]{4}-[0-9]{2}$", date)
    date[month] <- paste0(date[month], "-01")
    data$date <- as.Date(date, format = "%Y-%m-%d")
  }
  data
}
