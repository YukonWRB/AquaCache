aquarius_discovery_arguments <- function() {
  list(sourceAdapterArgument(
    "station",
    "user",
    "Leave blank to check the station IDs linked to this location.",
    label = "Station identifier (optional)",
    value_type = "character",
    control = "text"
  ))
}

discoverAquarius <- function(location_id, con, options, credentials) {
  default_server <- aquarius_discovery_server(
    options$server %||% Sys.getenv("AQSERVER")
  )
  override <- credentials$server
  server <- if (is.null(override)) {
    default_server
  } else {
    aquarius_discovery_server(override)
  }
  if (
    !is.null(override) &&
      (!startsWith(server, "https://") || is.null(credentials$login))
  ) {
    return(list(discovery_check(
      "",
      "error",
      "An Aquarius server override needs an HTTPS URL and a username and password."
    )))
  }
  assignments <- dbGetQueryDT(
    con,
    "SELECT t.timeseries_id, t.active AND a.active AND a.fetch_priority IS NOT NULL AS active,
            a.source_fx_args ->> 'location' AS station,
            a.source_fx_args ->> 'parameter' AS identifier,
            a.source_fx_args ->> 'server' AS server
     FROM continuous.timeseries_source_adapters a
     JOIN continuous.timeseries t USING (timeseries_id)
     WHERE t.location_id = $1 AND a.source_fx = 'downloadAquarius'
     ORDER BY t.timeseries_id",
    params = list(location_id)
  )
  assignment_servers <- vapply(
    assignments$server,
    function(value) {
      if (is.na(value) || !nzchar(value)) {
        return(default_server)
      }
      aquarius_discovery_server(value)
    },
    character(1)
  )
  target_server <- server
  assignments <- assignments[assignment_servers == target_server]
  stations <- unique(trimws(options$station %||% assignments$station))
  stations <- stations[!is.na(stations) & nzchar(stations)]
  if (!length(stations)) {
    return(list(discovery_check(
      "",
      "no_target",
      "Enter the Aquarius station identifier, or check a location with an Aquarius assignment on the configured server."
    )))
  }
  login <- credentials$login %||% Sys.getenv(c("AQUSER", "AQPASS"))
  if (
    !nzchar(server) ||
      length(login) != 2L ||
      anyNA(login) ||
      any(!nzchar(login))
  ) {
    return(list(discovery_check(
      "",
      "error",
      "Configure AQSERVER, AQUSER and AQPASS on the AquaCache host to search Aquarius."
    )))
  }

  # Use the documented Publish v2 session token. Keep credentials and the token
  # in this request scope and reuse one session for all of the location's IDs.
  base <- httr2::request(paste0(server, "/AQUARIUS/Publish/v2")) |>
    httr2::req_timeout(20) |>
    httr2::req_options(followlocation = FALSE)
  session_request <- httr2::req_url_path_append(base, "session")
  token <- tryCatch(
    {
      session_request |>
        httr2::req_method("POST") |>
        httr2::req_body_json(list(
          Username = unname(login[[1L]]),
          EncryptedPassword = unname(login[[2L]])
        )) |>
        httr2::req_perform() |>
        httr2::resp_body_string()
    },
    error = function(e) ""
  )
  token <- trimws(token)
  if (!nzchar(token)) {
    return(list(discovery_check(
      "",
      "error",
      "Could not open an Aquarius Publish API session. Check the server and API credentials."
    )))
  }
  base <- httr2::req_headers(base, `X-Authentication-Token` = token)
  on.exit(
    tryCatch(
      {
        base |>
          httr2::req_url_path_append("session") |>
          httr2::req_method("DELETE") |>
          httr2::req_perform()
      },
      error = function(e) NULL
    ),
    add = TRUE
  )

  lapply(stations, function(station) {
    tryCatch(
      {
        response <- base |>
          httr2::req_url_path_append("GetTimeSeriesDescriptionList") |>
          httr2::req_url_query(LocationIdentifier = station) |>
          httr2::req_perform() |>
          httr2::resp_body_json()
        aquarius_discovery_candidates(
          response,
          station,
          assignments,
          if (!is.null(override)) server
        )
      },
      error = function(e) {
        discovery_check(
          station,
          "error",
          "Could not read this station's Aquarius series catalogue. Check the station identifier and API access."
        )
      }
    )
  })
}

aquarius_discovery_server <- function(server) {
  if (length(server) != 1L || is.na(server) || !nzchar(trimws(server))) {
    return("")
  }
  server <- trimws(server)
  if (!grepl("^https?://", server, ignore.case = TRUE)) {
    server <- paste0("https://", server)
  }
  url <- tryCatch(httr::parse_url(server), error = function(e) NULL)
  if (
    is.null(url$hostname) ||
      !nzchar(url$hostname) ||
      !is.null(url$username) ||
      !is.null(url$password)
  ) {
    return("")
  }
  paste0(
    tolower(url$scheme),
    "://",
    tolower(url$hostname),
    if (!is.null(url$port)) paste0(":", url$port)
  )
}

aquarius_discovery_candidates <- function(
  response,
  station,
  assignments,
  server = NULL
) {
  series <- response[["TimeSeriesDescriptions"]] %||% response[["TimeSeries"]]
  if (is.null(series)) {
    stop("Missing Aquarius collection in Publish API response.")
  }
  if (!length(series)) {
    return(discovery_check(
      station,
      "empty",
      "Aquarius returned no series for this station."
    ))
  }
  target_station <- station
  rows <- data.table::rbindlist(lapply(series, function(item) {
    series_identifier <- item$Identifier %||% ""
    suffix <- paste0("@", station)
    parameter <- if (endsWith(series_identifier, suffix)) {
      substr(series_identifier, 1L, nchar(series_identifier) - nchar(suffix))
    } else {
      ""
    }
    uuid <- item$UniqueId %||% ""
    keys <- c(parameter, series_identifier, uuid)
    keys <- keys[nzchar(keys)]
    matched <- assignments[station == target_station & identifier %chin% keys]
    matched <- matched[order(!active, timeseries_id)]
    data.table::data.table(
      station = station,
      series_key = if (nzchar(uuid)) uuid else series_identifier,
      label = series_identifier,
      unit = item$UnitId %||% NA_character_,
      evidence = "Aquarius Publish catalogue",
      status = if (nrow(matched)) {
        if (isTRUE(matched$active[[1L]])) "registered" else "inactive"
      } else if (nzchar(parameter)) {
        "available"
      } else {
        "needs_review"
      },
      timeseries_id = if (nrow(matched)) {
        matched$timeseries_id[[1L]]
      } else {
        NA_integer_
      },
      source_fx_args = list(c(
        list(location = station, parameter = parameter),
        if (!is.null(server)) list(server = server)
      )),
      form_values = list(list())
    )
  }))
  discovery_check(
    station,
    "ok",
    sprintf("Aquarius listed %s series.", nrow(rows)),
    rows
  )
}
