#' Discover remote timeseries for an AquaCache location
#'
#' Looks up source series and compares them with the source assignments or
#' transmission mappings visible to the caller. Discovery does not register
#' series, write measurements, archive messages, or advance import cursors.
#'
#' @param location_id Integer AquaCache location ID.
#' @param con Open AquaCache database connection.
#' @param sources Optional source adapter names. Defaults to all enabled
#'   continuous adapters with a discovery function.
#' @param source_options Named list of options by adapter. `downloadNESDIS`
#'   accepts `start_datetime` and `end_datetime` (default the last seven days)
#'   or `window_days` to set the lookback. Use `live = TRUE` to query LRGS
#'   through OpenDCS instead of the archive.
#'   `downloadAquarius` accepts `station` to override the linked station IDs
#'   and `server` to configure which server is used by default for discovery.
#'   Its server defaults to `AQSERVER`.
#'   Other station providers accept `station` to override linked identifiers.
#'   `downloadWSC` supports `window_days` (1 to 30), `downloadECCCwx` accepts
#'   `intervals` (`"hour"`, `"day"`, `"month"`), and `downloadECCCPrognos`
#'   can search for nearby forecast stations using AquaCache coordinates.
#' @param source_credentials Optional named list of temporary credentials by
#'   adapter. `downloadAquarius` accepts `login = c(username, password)` and an
#'   optional HTTPS `server` override. Login defaults to `AQUSER` and `AQPASS`
#'   for the configured server.
#'   `downloadRWIS` accepts `username` and `password`, which default to
#'   `rwisUser` and `rwisPass`.
#'
#' @return A list with `candidates` and `checks` data.tables. Each candidate
#'   includes the source function, station, remote series key, label, units,
#'   availability evidence and status (`available`, `registered`, `inactive`,
#'   `historical` or `needs_review`). A `source_fx_args` list column holds
#'   arguments for the existing fetch adapter. A `form_values` list column
#'   holds additional setup information such as the GOES route and source
#'   field. `checks` describes results and errors per lookup.
#'   `getTimeseriesDiscoverySources()` returns the enabled adapter capability
#'   rows with a display `label` and `discovery_argument_schema` for
#'   adapters with an installed discoverer.
#' @seealso [downloadNESDIS()], [downloadAquarius()]
#' @export
discoverTimeseries <- function(
  location_id,
  con,
  sources = NULL,
  source_options = list(),
  source_credentials = list()
) {
  if (
    length(location_id) != 1L ||
      is.na(location_id) ||
      !grepl("^[1-9][0-9]*$", location_id) ||
      is.na(suppressWarnings(as.integer(location_id)))
  ) {
    stop("Select one valid AquaCache location.")
  }
  location_id <- as.integer(location_id)
  for (input_name in c("source_options", "source_credentials")) {
    input <- get(input_name)
    if (
      !is.list(input) ||
        (length(input) &&
          (is.null(names(input)) ||
            anyNA(names(input)) ||
            any(!nzchar(names(input))) ||
            anyDuplicated(names(input)) ||
            !all(vapply(input, is.list, logical(1)))))
    ) {
      stop(input_name, " must be a named list of lists.")
    }
  }
  registry <- timeseries_discovery_registry()
  enabled <- getTimeseriesDiscoverySources(con)$source_fx
  requested <- unique(sources %||% enabled)
  if (
    !is.character(requested) ||
      anyNA(requested) ||
      any(!requested %in% names(registry))
  ) {
    stop("Select a supported timeseries discovery source.")
  }

  candidates <- data.table::data.table(
    location_id = integer(),
    source_fx = character(),
    station = character(),
    series_key = character(),
    label = character(),
    details = character(),
    unit = character(),
    evidence = character(),
    status = character(),
    timeseries_id = integer(),
    first_seen = as.POSIXct(character(), tz = "UTC"),
    last_seen = as.POSIXct(character(), tz = "UTC"),
    observation_count = integer(),
    source_fx_args = list(),
    form_values = list()
  )
  checks <- data.table::data.table(
    source_fx = character(),
    target = character(),
    status = character(),
    message = character()
  )
  if (!length(requested)) {
    return(list(candidates = candidates, checks = checks))
  }

  results <- lapply(requested, function(source) {
    if (!source %in% enabled) {
      return(list(discovery_check(
        "",
        "disabled",
        "Source adapter is disabled."
      )))
    }
    tryCatch(
      registry[[source]]$discover(
        location_id = location_id,
        con = con,
        options = source_options[[source]],
        credentials = source_credentials[[source]]
      ),
      error = function(e) {
        list(discovery_check("", "error", conditionMessage(e)))
      }
    )
  })
  for (i in seq_along(results)) {
    for (result in results[[i]]) {
      result$check[, source_fx := requested[[i]]]
      checks <- data.table::rbindlist(
        list(checks, result$check),
        use.names = TRUE
      )
      if (nrow(result$candidates)) {
        result$candidates[, `:=`(
          location_id = location_id,
          source_fx = requested[[i]]
        )]
        candidates <- data.table::rbindlist(
          list(candidates, result$candidates),
          use.names = TRUE,
          fill = TRUE
        )
      }
    }
  }
  list(candidates = candidates, checks = checks)
}

#' @rdname discoverTimeseries
#' @export
getTimeseriesDiscoverySources <- function(con) {
  registry <- timeseries_discovery_registry()
  capabilities <- getSourceAdapterCapabilities(con, data_domain = "continuous")
  capabilities <- capabilities[
    capabilities$source_fx %in% names(registry),
    ,
    drop = FALSE
  ]
  labels <- vapply(registry, `[[`, character(1), "label")
  capabilities$label <- unname(labels[capabilities$source_fx])
  capabilities$discovery_argument_schema <- lapply(
    capabilities$source_fx,
    function(source) {
      list(schema_version = 1L, arguments = registry[[source]]$arguments())
    }
  )
  capabilities
}

# Provider-specific options, credentials, and lookup logic belong to the
# companion discoverer. This registry only associates it with its fetch adapter.
timeseries_discovery_registry <- function() {
  list(
    downloadNESDIS = list(
      label = "GOES",
      discover = discoverNESDIS,
      arguments = nesdis_discovery_arguments
    ),
    downloadAquarius = list(
      label = "Aquarius",
      discover = discoverAquarius,
      arguments = aquarius_discovery_arguments
    ),
    downloadWSC = list(
      label = "Water Survey of Canada",
      discover = discoverWSC,
      arguments = wsc_discovery_arguments
    ),
    downloadNWIS = list(
      label = "USGS (NWIS)",
      discover = discoverNWIS,
      arguments = nwis_discovery_arguments
    ),
    downloadRWIS = list(
      label = "Road Weather Information System",
      discover = discoverRWIS,
      arguments = rwis_discovery_arguments
    ),
    downloadECCCwx = list(
      label = "ECCC climate observations",
      discover = discoverECCCwx,
      arguments = eccc_climate_discovery_arguments
    ),
    downloadECCCwxMinute = list(
      label = "ECCC minute weather",
      discover = discoverECCCwxMinute,
      arguments = eccc_minute_discovery_arguments
    ),
    downloadECCCPrognos = list(
      label = "ECCC PROGNOS forecasts",
      discover = discoverECCCPrognos,
      arguments = eccc_prognos_discovery_arguments
    )
  )
}

# Adapters report the outcome of each lookup, including empty results.
discovery_check <- function(target, status, message, candidates = NULL) {
  list(
    check = data.table::data.table(
      target = target,
      status = status,
      message = message
    ),
    candidates = candidates %||% data.table::data.table()
  )
}

# Shared helpers for station-based discovery.
# Most station-based adapters identify a series by a source station and one
# or more arguments. Keep lookup and assignment status independent of transport.
discovery_station_argument <- function(help) {
  sourceAdapterArgument(
    "station",
    "user",
    help,
    label = "Station identifier (optional)",
    value_type = "character",
    control = "text"
  )
}

discovery_station_assignments <- function(con, location_id, source_fx) {
  dbGetQueryDT(
    con,
    "SELECT t.timeseries_id, t.active AND a.active AND a.fetch_priority IS NOT NULL AS active,
            a.source_fx_args ->> 'location' AS station,
            a.source_fx_args ->> 'parameter' AS parameter,
            a.source_fx_args ->> 'interval' AS interval,
            a.source_fx_args ->> 'time_series_id' AS time_series_id
     FROM continuous.timeseries_source_adapters a
     JOIN continuous.timeseries t USING (timeseries_id)
     WHERE t.location_id = $1 AND a.source_fx = $2
     ORDER BY t.timeseries_id",
    params = list(location_id, source_fx)
  )
}

discovery_station_ids <- function(override, linked, fallback = NULL) {
  ids <- unique(trimws(as.character(override %||% linked)))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  if (!length(ids) && is.null(override)) {
    ids <- fallback
  }
  ids
}

discovery_location_code <- function(con, location_id) {
  code <- DBI::dbGetQuery(
    con,
    "SELECT location_code FROM public.locations WHERE location_id = $1",
    params = list(location_id)
  )$location_code
  trimws(code[!is.na(code) & nzchar(trimws(code))])
}

discovery_no_station <- function() {
  list(discovery_check(
    "",
    "no_target",
    "Enter the provider station identifier or check a location with a linked station."
  ))
}

# Keys are provider-normalized by each discoverer. Prefer an active assignment
# even when the same upstream series was also retained in an inactive one.
discovery_match_assignments <- function(
  candidates,
  assignments,
  candidate_keys,
  assignment_keys
) {
  order <- order(!(assignments$active %in% TRUE), assignments$timeseries_id)
  matched <- order[match(candidate_keys, assignment_keys[order])]
  matched[is.na(candidate_keys)] <- NA_integer_
  registered <- !is.na(matched)
  candidates[, timeseries_id := as.integer(assignments$timeseries_id[matched])]
  candidates[
    registered,
    status := ifelse(
      assignments$active[matched[registered]] %in% TRUE,
      "registered",
      "inactive"
    )
  ]
  candidates
}
