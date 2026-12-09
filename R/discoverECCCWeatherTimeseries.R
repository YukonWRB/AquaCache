eccc_climate_discovery_arguments <- function() {
  list(
    discovery_station_argument(
      "Use an ECCC climate identifier or numeric station ID. Leave blank to check linked stations."
    ),
    sourceAdapterArgument(
      "intervals",
      "user",
      "Select the climate products to check. The lookup samples each product near the end of its published station record.",
      label = "Climate intervals",
      value_type = "character_vector",
      control = "multiselect",
      default = c("hour", "day", "month"),
      choices = c("hour", "day", "month")
    )
  )
}

eccc_minute_discovery_arguments <- function() {
  list(discovery_station_argument(
    "Use the four-character SWOB station code (for example CVXY). Leave blank to check linked minute stations."
  ))
}

# These are numeric observation fields after downloadECCCwx's compatibility
# renaming. Exclude catalogue identifiers, flags, and descriptive columns.
eccc_climate_discovery_units <- function(interval) {
  temperature <- c(min_temp = "deg C", mean_temp = "deg C", max_temp = "deg C")
  totals <- c(
    total_precip = "mm",
    total_snow = "cm",
    snow_grnd = "cm",
    heat_deg_days = "deg C day",
    cool_deg_days = "deg C day"
  )
  switch(
    interval,
    hour = c(
      temp = "deg C",
      dew_point = "deg C",
      hmdx = "",
      precip_amt = "mm",
      rel_hum = "%",
      stn_press = "kPa",
      visibility = "km",
      wind_chill = "deg C",
      wind_dir = "deg",
      wind_spd = "km/h"
    ),
    day = c(
      temperature,
      totals,
      total_rain = "mm",
      dir_max_gust = "10 deg",
      spd_max_gust = "km/h",
      min_rel_humidity = "%",
      max_rel_humidity = "%"
    ),
    month = c(
      temperature,
      totals,
      normal_mean_temperature = "deg C",
      normal_precipitation = "mm",
      normal_snowfall = "cm",
      bright_sunshine = "h",
      normal_sunshine = "h",
      days_with_valid_mean_temp = "days",
      days_with_valid_min_temp = "days",
      days_with_valid_max_temp = "days",
      days_with_valid_precip = "days",
      days_with_precip_ge_1mm = "days",
      days_with_valid_snowfall = "days",
      days_with_valid_sunshine = "days"
    )
  )
}

eccc_discovery_observed_fields <- function(data, parameters, datetime) {
  data.table::rbindlist(lapply(
    intersect(parameters, names(data)),
    function(parameter) {
      numeric <- is.finite(suppressWarnings(as.numeric(data[[parameter]]))) &
        !is.na(datetime)
      if (!any(numeric)) {
        return(NULL)
      }
      data.table::data.table(
        parameter = parameter,
        first_seen = min(datetime[numeric]),
        last_seen = max(datetime[numeric]),
        observation_count = sum(numeric)
      )
    }
  ))
}

discoverECCCwx <- function(location_id, con, options, credentials) {
  assignments <- discovery_station_assignments(
    con,
    location_id,
    "downloadECCCwx"
  )
  stations <- toupper(discovery_station_ids(
    options$station,
    assignments$station
  ))
  if (!length(stations) && is.null(options$station)) {
    code <- toupper(discovery_location_code(con, location_id))
    stations <- code[grepl("^[0-9]{4}[0-9A-Z]{3}$", code)]
  }
  if (!length(stations)) {
    return(discovery_no_station())
  }
  intervals <- options$intervals %||% c("hour", "day", "month")
  if (!length(intervals) || any(!intervals %in% c("hour", "day", "month"))) {
    stop("Select a valid ECCC climate interval.")
  }
  products <- c(hour = "hly", day = "dly", month = "mly")
  lookbacks <- c(hour = 7L, day = 30L, month = 370L)
  unlist(
    lapply(stations, function(station_id) {
      station <- tryCatch(
        downloadECCCStations(stations = station_id, attempts = 1L),
        error = identity
      )
      if (inherits(station, "error")) {
        return(list(discovery_check(
          station_id,
          "error",
          "Could not read the ECCC climate station catalogue."
        )))
      }
      if (!nrow(station)) {
        return(list(discovery_check(
          station_id,
          "empty",
          "ECCC returned no matching climate station."
        )))
      }
      station_ids <- unique(c(
        station_id,
        as.character(station$stn_id),
        as.character(station$climate_identifier)
      ))
      station_ids <- station_ids[!is.na(station_ids) & nzchar(station_ids)]
      lapply(unique(intervals), function(period) {
        target <- paste(station_id, period)
        tryCatch(
          {
            last <- as.Date(
              substr(
                station[[paste0(products[[period]], "_last_date")]],
                1L,
                10L
              ),
              format = "%Y-%m-%d"
            )
            last <- last[!is.na(last)]
            if (!length(last)) {
              return(discovery_check(
                target,
                "empty",
                "The climate catalogue lists no station record for this interval."
              ))
            }
            latest <- min(Sys.Date(), max(last))
            data <- downloadECCCObservations(
              station_id,
              latest - lookbacks[[period]],
              latest,
              interval = period,
              attempts = 1L,
              quiet = TRUE
            )
            if (!nrow(data)) {
              return(discovery_check(
                target,
                "empty",
                "No ECCC climate observations were returned in the checked window."
              ))
            }
            data <- dlECCCwx_compat_names(data, period)
            datetime <- if (period == "hour") {
              data$time
            } else {
              as.POSIXct(data$date, tz = "UTC")
            }
            units <- eccc_climate_discovery_units(period)
            rows <- eccc_discovery_observed_fields(data, names(units), datetime)
            if (!nrow(rows)) {
              return(discovery_check(
                target,
                "empty",
                "The checked observations contained no finite climate values."
              ))
            }
            rows[, `:=`(
              series_key = paste(station_id, period, parameter, sep = ":"),
              station = station_id,
              label = parameter,
              unit = unname(units[parameter]),
              details = period,
              evidence = "ECCC climate observations",
              status = "available",
              source_fx_args = lapply(parameter, function(parameter) {
                list(
                  location = station_id,
                  parameter = parameter,
                  interval = period
                )
              })
            )]
            linked <- assignments[
              toupper(trimws(station)) %in% station_ids & interval == period
            ]
            rows <- discovery_match_assignments(
              rows,
              linked,
              rows$parameter,
              linked$parameter
            )
            rows[, parameter := NULL]
            discovery_check(
              target,
              "ok",
              sprintf(
                "Found %s numeric field(s) in the %s product through %s.",
                nrow(rows),
                period,
                latest
              ),
              rows
            )
          },
          error = function(e) {
            discovery_check(
              target,
              "error",
              "Could not read the ECCC climate observations for this interval."
            )
          }
        )
      })
    }),
    recursive = FALSE
  )
}

discoverECCCwxMinute <- function(location_id, con, options, credentials) {
  assignments <- discovery_station_assignments(
    con,
    location_id,
    "downloadECCCwxMinute"
  )
  stations <- toupper(discovery_station_ids(
    options$station,
    assignments$station
  ))
  if (!length(stations) && is.null(options$station)) {
    code <- toupper(discovery_location_code(con, location_id))
    stations <- code[grepl("^C[A-Z0-9]{3}$", code)]
  }
  if (!length(stations)) {
    return(discovery_no_station())
  }
  assigned_parameters <- vapply(
    assignments$parameter,
    function(x) {
      if (is.na(x)) {
        return(NA_character_)
      }
      dlECCCwxMinute_resolve_parameter(trimws(x))
    },
    character(1L)
  )
  end <- Sys.time()
  lapply(stations, function(station_id) {
    tryCatch(
      {
        if (!grepl("^[A-Z0-9]{4}$", station_id)) {
          stop("Invalid four-character station code.")
        }
        response <- eccc_get_json(
          "https://api.weather.gc.ca/collections/swob-realtime/items",
          list(
            f = "json",
            url = station_id,
            limit = 500L,
            sortby = "-date_tm-value",
            skipGeometry = "true",
            datetime = paste(
              dlECCCwxMinute_format_interval_datetime(end - 7 * 86400),
              dlECCCwxMinute_format_interval_datetime(end),
              sep = "/"
            )
          ),
          attempts = 1L
        )
        # SWOB supplies its measurement units alongside the observed values.
        data <- eccc_features_data_frame(response$features)
        if (!nrow(data)) {
          return(discovery_check(
            station_id,
            "empty",
            "No ECCC SWOB observations in the past seven days."
          ))
        }
        parameters <- sub("-uom$", "", grep("-uom$", names(data), value = TRUE))
        rows <- eccc_discovery_observed_fields(
          data,
          parameters,
          eccc_as_utc(data[["date_tm-value"]])
        )
        if (!nrow(rows)) {
          return(discovery_check(
            station_id,
            "empty",
            "The recent SWOB observations contained no numeric fields with units."
          ))
        }
        units <- vapply(
          rows$parameter,
          function(parameter) {
            value <- as.character(data[[dlECCCwxMinute_unit_column(parameter)]])
            value <- unique(value[!is.na(value) & nzchar(value)])
            if (length(value)) paste(value, collapse = "/") else NA_character_
          },
          character(1L)
        )
        rows[, `:=`(
          series_key = paste(station_id, parameter, sep = ":"),
          label = parameter,
          station = station_id,
          unit = unname(units),
          evidence = "Recent ECCC SWOB observations",
          status = "available",
          source_fx_args = lapply(parameter, function(parameter) {
            list(location = station_id, parameter = parameter)
          })
        )]
        linked <- toupper(trimws(assignments$station)) %in% station_id
        rows <- discovery_match_assignments(
          rows,
          assignments[linked],
          rows$parameter,
          assigned_parameters[linked]
        )
        rows[, parameter := NULL]
        discovery_check(
          station_id,
          "ok",
          sprintf(
            "Found %s numeric field(s) in %s recent SWOB observations.",
            nrow(rows),
            nrow(data)
          ),
          rows
        )
      },
      error = function(e) {
        discovery_check(
          station_id,
          "error",
          "Could not query ECCC SWOB. Check the four-character station code and service availability."
        )
      }
    )
  })
}
