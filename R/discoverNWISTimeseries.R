nwis_discovery_arguments <- function() {
  list(discovery_station_argument(
    "Use a USGS station number, with or without its USGS- prefix. Leave blank to check linked stations."
  ))
}

nwis_station_id <- function(station) {
  station <- sub("^USGS-", "", toupper(trimws(as.character(station))))
  numeric_id <- !is.na(station) & grepl("^[0-9]{1,8}$", station)
  station[numeric_id] <- sprintf("%08d", as.integer(station[numeric_id]))
  station
}

nwis_parameter_code <- function(parameter) {
  code <- trimws(as.character(parameter))
  short <- !is.na(code) & grepl("^[0-9]{1,5}$", code)
  code[short] <- sprintf("%05d", as.integer(code[short]))
  code
}

nwis_fetch_units <- function(parameter, native_unit) {
  ifelse(
    parameter == "00011",
    "deg C",
    ifelse(
      parameter %in% c("00060", "00061"),
      "m3/s",
      ifelse(
        parameter %in% c("00065", "62610", "62611", "72150"),
        "m",
        native_unit
      )
    )
  )
}

discoverNWIS <- function(location_id, con, options, credentials) {
  assignments <- discovery_station_assignments(con, location_id, "downloadNWIS")
  codes <- nwis_station_id(discovery_station_ids(
    options$station,
    assignments$station
  ))
  if (!length(codes) && is.null(options$station)) {
    code <- discovery_location_code(con, location_id)
    codes <- nwis_station_id(code[grepl(
      "^USGS-[0-9A-Za-z]+$|^[0-9]{8,15}$",
      code,
      ignore.case = TRUE
    )])
  }
  if (!length(codes)) {
    return(discovery_no_station())
  }
  assignments[, `:=`(
    station = nwis_station_id(station),
    parameter = nwis_parameter_code(parameter)
  )]
  request <- httr2::request(
    "https://api.waterdata.usgs.gov/ogcapi/v1/collections/time-series-metadata/items"
  ) |>
    httr2::req_timeout(18)
  api_key <- Sys.getenv("USGS_API_KEY")
  if (nzchar(api_key)) {
    request <- httr2::req_headers(request, `X-Api-Key` = api_key)
  }
  lapply(codes, function(code) {
    target <- paste0("USGS-", code)
    tryCatch(
      {
        if (!grepl("^[0-9A-Z]{8,15}$", code)) {
          stop("Enter a valid USGS station number.")
        }
        response <- request |>
          httr2::req_url_query(
            monitoring_location_id = target,
            computation_period_identifier = "Points",
            limit = 1000L,
            f = "json",
            skipGeometry = "true",
            properties = paste(
              c(
                "id",
                "parameter_code",
                "parameter_name",
                "unit_of_measure",
                "primary",
                "sublocation_identifier",
                "begin",
                "end",
                "computation_period_identifier"
              ),
              collapse = ","
            )
          ) |>
          httr2::req_perform() |>
          httr2::resp_body_json()
        rows <- data.table::rbindlist(
          lapply(response$features, function(feature) {
            item <- feature$properties
            if (
              !identical(item$computation_period_identifier, "Points") ||
                is.null(item$parameter_code)
            ) {
              return(NULL)
            }
            data.table::data.table(
              station = code,
              series_key = item$id %||% feature$id,
              parameter = item$parameter_code,
              label = item$parameter_name %||% item$parameter_code,
              details = paste(
                c(
                  item$parameter_code,
                  item$primary,
                  item$sublocation_identifier
                ),
                collapse = " / "
              ),
              unit = nwis_fetch_units(
                item$parameter_code,
                item$unit_of_measure %||% NA_character_
              ),
              first_seen = eccc_as_utc(item$begin %||% NA_character_),
              last_seen = eccc_as_utc(item$end %||% NA_character_)
            )
          }),
          fill = TRUE
        )
        if (!nrow(rows)) {
          return(discovery_check(
            target,
            "empty",
            "USGS returned no instantaneous timeseries."
          ))
        }
        rows[, `:=`(
          status = "available",
          evidence = "USGS timeseries catalogue"
        )]
        # The legacy IV adapter accepts station and parameter codes only. Expose
        # multiple upstream series, but avoid claiming the fetcher can target one.
        rows[
          duplicated(parameter) | duplicated(parameter, fromLast = TRUE),
          status := "needs_review"
        ]
        rows[,
          source_fx_args := lapply(parameter, function(parameter) {
            list(location = code, parameter = parameter)
          })
        ]
        linked <- assignments[station == code]
        rows <- discovery_match_assignments(
          rows,
          linked,
          ifelse(rows$status == "needs_review", NA_character_, rows$parameter),
          linked$parameter
        )
        rows[, parameter := NULL]
        discovery_check(
          target,
          "ok",
          sprintf(
            "USGS listed %s instantaneous timeseries. Where several share one parameter code, review the available sensors before setup.",
            nrow(rows)
          ),
          rows
        )
      },
      error = function(e) {
        discovery_check(
          target,
          "error",
          "Could not read the USGS timeseries catalogue. Check the station identifier and service availability."
        )
      }
    )
  })
}
