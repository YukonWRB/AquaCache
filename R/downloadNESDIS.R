#' Download GOES transmissions from NESDIS directly into AquaCache
#'
#' Retrieves GOES Data Collection System messages through an installed OpenDCS
#' LRGS client, parses SHEF, comma-delimited, or BLM payloads, applies
#' database-defined field mappings, and appends observations to basic AquaCache
#' continuous timeseries. Routes sharing a DCP address and LRGS settings share
#' a download. Each message uses the format and mappings effective at its
#' transmission time, so replay can span a route change.
#'
#' Transmission setup and route metadata are stored in
#' `public.locations_metadata_transmission_*`. Field mappings and durable import
#' history are stored in the provider-neutral tables added by database patch 56.
#' Database patch 59 adds the provider-neutral durable transmission archive
#' `continuous.transmission_payloads`. This adapter separates each LRGS response
#' into its individual transmissions and archives them before parsing, so a
#' later parser or field-mapping correction can replay the original messages
#' even after they are no longer available from an LRGS server. LRGS credentials
#' are read from environment variables by default and are never stored in the
#' database.
#'
#' Every route-oriented write and every timeseries-adapter invocation records an
#' operational outcome in `continuous.transmission_import_runs`. Adapter mode
#' delegates measurement writing to [getNewContinuous()] or
#' [synchronize_continuous()]; those workflows finalize the run with the number
#' of rows they inserted or upserted. Live, stored-replay, and supplied-message
#' runs are distinguished in `source_metadata`. Only successful live query
#' windows whose delegated measurement write completed advance the route's
#' incremental retrieval cursor.
#'
#' ## Route-configured payload formats
#'
#' Payload parser settings live in `route_config.parser_config`, keeping format
#' differences with the route rather than in function arguments. BLM
#' configuration requires
#' `fields`, ordered one per payload row, and normally supplies
#' `sample_interval_seconds`, `sample_offset_seconds`, and `values_order`.
#' `timestamp_floor_seconds` is needed only when measurements belong on fixed
#' clock boundaries. It rounds parsed observation times down to that interval
#' for BLM, SHEF, and delimited routes. For example, a BLM
#' route with `timestamp_floor_seconds = 3600` treats a message received at
#' 22:09:33 as an observation at 22:00:00. Omit it when the payload supplies
#' observation times or when the header time is the intended measurement time.
#' This is a route setting, so it applies to every timeseries mapped to the
#' route. A minimal hourly BLM parser configuration has this shape:
#'
#' ```r
#' list(
#'   parser_config = list(
#'     fields = c("air_temperature", "relative_humidity"),
#'     timestamp_floor_seconds = 3600
#'   )
#' )
#' ```
#' Delimited configuration uses `has_header`; headerless messages also require
#' `fields`. Datetimes can come from `datetime_field`, with optional
#' `datetime_format` and `datetime_timezone`, or can be reconstructed using
#' `record_interval_seconds`, `record_offset_seconds`, and `records_order`.
#' Both parsers include the LRGS header fields by default; set
#' `include_lrgs_header_fields` to `FALSE` to omit them. Parsed text fields are
#' retained in `raw_value` and receive a missing numeric `value`; AquaCache does
#' not apply rwdm-style range clamping. A field mapping can set
#' `mapping_config.round_digits` to a whole number from 0 through 15 when the
#' canonical timeseries stores a rounded form of the transmitted value; this is
#' applied after the mapping's multiplier and offset. For a cumulative field,
#' `mapping_config.difference_seconds` converts consecutive counter readings to
#' an increment only when they are separated by exactly that many seconds. The
#' importer automatically extends the retrieval window by the same interval.
#' `mapping_config.negative_difference_value` can replace negative increments
#' caused by a counter reset; without it, negative increments are discarded.
#'
#' @param transmission_route_id Optional integer vector of GOES transmission
#'   route IDs. An ID selects the dated versions with the same setup and route
#'   name. When `NULL`, all GOES DCS routes with eligible versions and enabled
#'   mappings in the requested window are considered.
#' @param timeseries_id Optional basic timeseries ID. When supplied,
#'   `downloadNESDIS()` acts as a `source_fx` adapter and returns only the
#'   `datetime` and `value` columns for that timeseries. Measurements are then
#'   left for [getNewContinuous()] or [synchronize_continuous()] to manage;
#'   live LRGS transmissions are still archived before parsing.
#'   When successive route versions repeat an observation, the later version
#'   supplies the adapter value.
#' @param start_datetime Optional start of the LRGS query window. When omitted,
#'   the latest successful route query is used with the configured overlap.
#' @param end_datetime End of the query window. Defaults to the current time.
#' @param con AquaCache database connection. When `NULL`, [AquaConnect()] is
#'   used and the connection is closed on exit.
#' @param client_path Optional path to the OpenDCS `getDcpMessages` launcher
#'   (`getDcpMessages.bat` on Windows). When `NULL`, AquaCache checks
#'   `NESDIS_LRGS_CLIENT`, the system `PATH`, `DCSTOOL_HOME/bin`, standard
#'   versioned OpenDCS directories under `/opt` and `/usr/local` on Unix-like
#'   systems, and finally the legacy AquaCache Windows install path.
#' @param username LRGS username. Defaults to `NESDIS_LRGS_USER`.
#' @param password LRGS password. Defaults to `NESDIS_LRGS_PASSWORD` and must
#'   be non-empty.
#' @param servers Optional character vector of LRGS servers. Route-level
#'   `route_config.lrgs_servers` takes precedence when present. Defaults use
#'   the public LRGS hostnames documented by NOAA rather than fixed IP
#'   addresses.
#' @param port Optional LRGS port. Route-level `route_config.lrgs_port` takes
#'   precedence. The default is 16003.
#' @param overwrite Passed to [addNewContinuous()]. `"no"` is recommended for
#'   scheduled imports; `"conflict"` can be used for a deliberate replay.
#' @param write If `FALSE`, return normalized mapped observations without
#'   changing measurements. Explicit non-adapter calls do not write import
#'   history, while timeseries-adapter calls always record operational history
#'   for finalization by the calling AquaCache workflow.
#' @param raw_messages Optional named character vector or list keyed by DCP
#'   address. This bypasses the LRGS client for replay and testing.
#' @param from_storage If `TRUE`, retrieve previously archived transmissions
#'   from `continuous.transmission_payloads` instead of contacting an LRGS
#'   server. The selected `start_datetime` and `end_datetime` bound transmission
#'   times in the archive. This cannot be combined with `raw_messages`.
#' @param payload_reference Optional external file or object-store reference
#'   recorded with each import run when `raw_messages` came from durable
#'   storage.
#' @param parser Optional custom parser function for a future message format.
#'   It must accept `message`, `dcp_address`, and `message_format`; parsers may
#'   also accept `route_config` or `...`. It must return a data.frame with
#'   `source_field`, `datetime`, `raw_value`, and `value`. Non-numeric payload
#'   values remain available in `raw_value` while `value` is `NA_real_`.
#' @param cache If `TRUE`, reuse live or archived transmissions already fetched
#'   during the current R session for the same DCP or transmission setup and
#'   time window. The cache stores raw transmissions so each route can still
#'   use its own parser and mappings.
#'
#' @return With `timeseries_id = NULL`, a list containing `summary`, with one
#'   row per route, and `data`, the normalized mapped observations considered
#'   during the run. With `timeseries_id` supplied, a data table containing
#'   `datetime` and `value`, suitable for use as a `source_fx`. Adapter results
#'   also carry internal transmission-import run IDs used by AquaCache to
#'   finalize measurement-write counts.
#' @export
downloadNESDIS <- function(
  transmission_route_id = NULL,
  timeseries_id = NULL,
  start_datetime = NULL,
  end_datetime = Sys.time(),
  con = NULL,
  client_path = NULL,
  username = Sys.getenv("NESDIS_LRGS_USER"),
  password = Sys.getenv("NESDIS_LRGS_PASSWORD"),
  servers = NULL,
  port = NULL,
  overwrite = "no",
  write = TRUE,
  raw_messages = NULL,
  payload_reference = NULL,
  parser = NULL,
  cache = TRUE,
  from_storage = FALSE
) {
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }

  if (!overwrite %in% c("no", "conflict")) {
    stop(
      "downloadNESDIS: 'overwrite' must be either 'no' or 'conflict'."
    )
  }
  if (!is.logical(write) || length(write) != 1L || is.na(write)) {
    stop("downloadNESDIS: 'write' must be TRUE or FALSE.")
  }
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) {
    stop("downloadNESDIS: 'cache' must be TRUE or FALSE.")
  }
  if (
    !is.logical(from_storage) ||
      length(from_storage) != 1L ||
      is.na(from_storage)
  ) {
    stop("downloadNESDIS: 'from_storage' must be TRUE or FALSE.")
  }
  if (from_storage && !is.null(raw_messages)) {
    stop(
      "downloadNESDIS: 'from_storage' and 'raw_messages' cannot be used together."
    )
  }

  adapter_timeseries_id <- nesdis_validate_timeseries_id(timeseries_id)
  adapter_mode <- !is.null(adapter_timeseries_id)
  if (adapter_mode) {
    write <- FALSE
  }
  record_history <- write || adapter_mode
  retrieval_mode <- if (from_storage) {
    "storage"
  } else if (!is.null(raw_messages)) {
    "supplied"
  } else {
    "live"
  }

  end_datetime <- nesdis_as_utc(end_datetime, "end_datetime")
  if (!is.null(start_datetime)) {
    start_datetime <- nesdis_as_utc(start_datetime, "start_datetime")
    if (start_datetime >= end_datetime) {
      stop("downloadNESDIS: start_datetime must precede end_datetime.")
    }
  }

  route_ids <- nesdis_validate_route_ids(transmission_route_id)
  routes <- nesdis_get_routes(con, route_ids, end_datetime, start_datetime)
  if (nrow(routes) == 0L) {
    stop("downloadNESDIS: No configured GOES DCS routes were found.")
  }
  routes[, platform_identifier := toupper(trimws(platform_identifier))]

  mappings <- nesdis_get_mappings(con, routes$transmission_route_id)
  if (adapter_mode) {
    mappings <- mappings[timeseries_id == adapter_timeseries_id]
    if (nrow(mappings) == 0L) {
      stop(
        "downloadNESDIS: No enabled GOES DCS mapping in the requested period ",
        "was found for timeseries_id ",
        adapter_timeseries_id,
        "."
      )
    }
  }
  routes <- routes[
    routes$transmission_route_id %in% mappings$transmission_route_id,
  ]
  if (nrow(routes) == 0L) {
    stop(
      "downloadNESDIS: The selected routes have no enabled transmission ",
      "timeseries mappings."
    )
  }

  route_configs <- lapply(routes$route_config, nesdis_parse_json_object)
  routes[,
    max_days := vapply(
      route_configs,
      nesdis_config_number,
      numeric(1),
      key = "max_days",
      default = 14
    )
  ]
  routes[,
    overlap_minutes := vapply(
      route_configs,
      nesdis_config_number,
      numeric(1),
      key = "overlap_minutes",
      default = 5
    )
  ]
  mapping_difference_seconds <- vapply(
    mappings$mapping_config,
    function(value) nesdis_mapping_settings(value)$difference_seconds,
    numeric(1)
  )
  mapping_lookback <- data.table::data.table(
    transmission_route_id = mappings$transmission_route_id,
    difference_seconds = mapping_difference_seconds
  )[!is.na(difference_seconds)]
  if (nrow(mapping_lookback)) {
    mapping_lookback <- mapping_lookback[,
      .(mapping_lookback_seconds = max(difference_seconds)),
      by = transmission_route_id
    ]
  } else {
    mapping_lookback <- data.table::data.table(
      transmission_route_id = integer(),
      mapping_lookback_seconds = numeric()
    )
  }
  routes[
    mapping_lookback,
    on = "transmission_route_id",
    mapping_lookback_seconds := i.mapping_lookback_seconds
  ]
  routes[is.na(mapping_lookback_seconds), mapping_lookback_seconds := 0]

  cursor <- nesdis_get_cursors(con, routes$transmission_route_id)
  routes <- merge(
    routes,
    cursor,
    by = "transmission_route_id",
    all.x = TRUE,
    sort = FALSE
  )
  routes[, query_until := end_datetime]
  routes[
    !is.na(end_datetime_setup) & end_datetime_setup < query_until,
    query_until := end_datetime_setup
  ]
  if (is.null(start_datetime)) {
    routes[,
      query_since := as.POSIXct(
        ifelse(
          is.na(last_query_until),
          as.numeric(end_datetime - max_days * 86400),
          as.numeric(last_query_until - overlap_minutes * 60)
        ),
        origin = "1970-01-01",
        tz = "UTC"
      )
    ]
    # Finish a recently closed version once. Its successor has its own cursor.
    routes <- routes[
      is.na(end_datetime_setup) |
        end_datetime_setup > end_datetime |
        (end_datetime_setup > end_datetime - max_days * 86400 &
          (is.na(last_query_until) | last_query_until < end_datetime_setup))
    ]
  } else {
    routes[, query_since := start_datetime]
  }
  if (adapter_mode && !from_storage) {
    routes[,
      query_since := as.POSIXct(
        pmax(
          as.numeric(query_since),
          as.numeric(query_until - max_days * 86400)
        ),
        origin = "1970-01-01",
        tz = "UTC"
      )
    ]
  }
  routes[, result_since := query_since]
  routes[, result_until := end_datetime]
  routes[,
    query_since := as.POSIXct(
      as.numeric(query_since) - mapping_lookback_seconds,
      origin = "1970-01-01",
      tz = "UTC"
    )
  ]
  routes[
    query_since < start_datetime_setup,
    query_since := start_datetime_setup
  ]
  routes <- routes[query_since < query_until & result_since < query_until]
  if (!nrow(routes)) {
    stop("downloadNESDIS: The effective route periods leave no query window.")
  }
  if (adapter_mode && nrow(routes) > 1L) {
    periods <- routes[order(start_datetime_setup)]
    prior_end <- cummax(c(
      -Inf,
      utils::head(
        ifelse(
          is.na(periods$end_datetime_setup),
          Inf,
          as.numeric(periods$end_datetime_setup)
        ),
        -1L
      )
    ))
    if (any(as.numeric(periods$start_datetime_setup) < prior_end)) {
      stop(
        "downloadNESDIS: timeseries_id ",
        adapter_timeseries_id,
        " has mappings to overlapping effective routes. Pass a single ",
        "transmission_route_id or correct the overlapping mappings."
      )
    }
  }

  dcp_addresses <- unique(routes$platform_identifier)
  invalid_dcp <- is.na(dcp_addresses) |
    !grepl("^[[:xdigit:]]{8}$", dcp_addresses)
  if (any(invalid_dcp)) {
    stop(
      "downloadNESDIS: Every selected setup requires an eight-character ",
      "hexadecimal platform_identifier (DCP address)."
    )
  }

  supplied_messages <- nesdis_normalize_raw_messages(
    raw_messages,
    dcp_addresses
  )
  summaries <- list()
  mapped_results <- list()
  adapter_run_ids <- numeric()
  summary_index <- 0L
  data_index <- 0L

  import_run_metadata <- function(source_metadata = list()) {
    source_metadata <- source_metadata %||% list()
    utils::modifyList(
      source_metadata,
      list(
        retrieval_mode = retrieval_mode,
        adapter_mode = adapter_mode,
        adapter_timeseries_id = if (adapter_mode) {
          adapter_timeseries_id
        } else {
          NULL
        },
        measurement_write_delegated = adapter_mode,
        measurement_write_completed = !adapter_mode
      )
    )
  }

  # A platform can change LRGS endpoints without changing its address.
  # Fetch once for versions with the same transport settings.
  fetch_groups <- if (from_storage || !is.null(supplied_messages)) {
    split(seq_len(nrow(routes)), routes$platform_identifier)
  } else {
    key <- vapply(
      seq_len(nrow(routes)),
      function(i) {
        cfg <- nesdis_parse_json_object(routes$route_config[[i]])
        as.character(jsonlite::toJSON(
          list(
            routes$platform_identifier[[i]],
            cfg$lrgs_servers,
            cfg$lrgs_port,
            cfg$lrgs_timezone_offset_hours,
            cfg$timeout_seconds
          ),
          auto_unbox = TRUE
        ))
      },
      character(1)
    )
    split(seq_len(nrow(routes)), key)
  }
  for (indices in fetch_groups) {
    group_routes <- routes[indices]
    dcp_address <- group_routes$platform_identifier[[1L]]
    group_since <- min(group_routes$query_since)
    group_until <- max(group_routes$query_until)

    fetch_result <- if (from_storage) {
      tryCatch(
        nesdis_fetch_stored_payloads(
          con = con,
          transmission_setup_ids = unique(group_routes$transmission_setup_id),
          since = group_since,
          until = group_until,
          cache = cache
        ),
        error = identity
      )
    } else if (!is.null(supplied_messages)) {
      list(
        message = supplied_messages[[dcp_address]],
        server = "supplied",
        source_metadata = list(retrieval = "raw_messages")
      )
    } else {
      route_config <- nesdis_parse_json_object(group_routes$route_config[[1L]])
      fetch_servers <- route_config$lrgs_servers %||%
        servers %||%
        nesdis_default_servers()
      fetch_port <- route_config$lrgs_port %||% port %||% 16003
      timeout_seconds <- route_config$timeout_seconds %||% 600
      timezone_offset <- route_config$lrgs_timezone_offset_hours %||% -8

      tryCatch(
        nesdis_fetch_cached(
          dcp_address = dcp_address,
          since = group_since,
          until = group_until,
          client_path = client_path,
          username = username,
          password = password,
          servers = fetch_servers,
          port = fetch_port,
          timezone_offset = timezone_offset,
          timeout_seconds = timeout_seconds,
          cache = cache,
          archive = function(result) {
            raw_message <- result$message %||% ""
            if (!nzchar(raw_message)) {
              return(result)
            }
            archive_result <- nesdis_store_payloads(
              con = con,
              transmission_setup_ids = unique(
                group_routes$transmission_setup_id
              ),
              dcp_address = dcp_address,
              message = raw_message,
              source_server = result$server,
              source_metadata = result$source_metadata %||% list(),
              setup_periods = group_routes
            )
            result$source_metadata <- utils::modifyList(
              result$source_metadata %||% list(),
              list(
                transmissions_archived = archive_result$transmissions_archived,
                transmissions_newly_stored = archive_result$transmissions_inserted
              )
            )
            result
          }
        ),
        error = identity
      )
    }

    if (inherits(fetch_result, "error")) {
      for (route_row in seq_len(nrow(group_routes))) {
        summary_index <- summary_index + 1L
        route <- group_routes[route_row]
        if (record_history) {
          run_id <- nesdis_record_import_run(
            con = con,
            route = route,
            status = "failed",
            source_server = NA_character_,
            payload_bytes = 0,
            transmissions_received = 0,
            measurements_parsed = 0,
            measurements_inserted = 0,
            last_message_datetime = as.POSIXct(NA, tz = "UTC"),
            error_message = conditionMessage(fetch_result),
            payload_reference = payload_reference,
            source_metadata = import_run_metadata()
          )
          if (adapter_mode) {
            adapter_run_ids <- c(adapter_run_ids, run_id)
          }
        }
        summaries[[summary_index]] <- nesdis_summary_row(
          route,
          "failed",
          NA_character_,
          0,
          0,
          0,
          0,
          conditionMessage(fetch_result)
        )
      }
      next
    }

    raw_message <- fetch_result$message %||% ""
    payloads <- nesdis_split_stored_payloads(raw_message, dcp_address)

    for (route_row in seq_len(nrow(group_routes))) {
      route <- group_routes[route_row]
      route_mappings <- mappings[
        transmission_route_id == route$transmission_route_id
      ]
      # Select on the LRGS header time before parsing. Consecutive versions
      # can use incompatible payload formats and data timestamps.
      route_message <- if (nrow(payloads)) {
        paste(
          payloads[
            transmission_datetime >= route$query_since &
              transmission_datetime <= route$query_until &
              (is.na(route$end_datetime_setup) |
                transmission_datetime < route$end_datetime_setup),
            payload_text
          ],
          collapse = "\n"
        )
      } else {
        raw_message
      }
      payload_bytes <- nchar(enc2utf8(route_message), type = "bytes")

      parsed <- tryCatch(
        {
          if (
            nzchar(raw_message) && !nrow(payloads) && nrow(group_routes) > 1L
          ) {
            stop(
              "Versioned GOES payloads require a valid LRGS transmission header."
            )
          }
          if (nrow(payloads) && !nzchar(route_message)) {
            nesdis_empty_parsed_data()
          } else {
            nesdis_parse_dispatch(
              message = route_message,
              dcp_address = dcp_address,
              message_format = route$message_format,
              route_config = route$route_config[[1L]],
              parser = parser
            )
          }
        },
        error = identity
      )

      if (!inherits(parsed, "error") && from_storage) {
        parsed <- nesdis_deduplicate_stored_rows(parsed)
      }

      if (inherits(parsed, "error")) {
        summary_index <- summary_index + 1L
        if (record_history) {
          run_id <- nesdis_record_import_run(
            con = con,
            route = route,
            status = "failed",
            source_server = fetch_result$server,
            payload_bytes = payload_bytes,
            transmissions_received = 0,
            measurements_parsed = 0,
            measurements_inserted = 0,
            last_message_datetime = as.POSIXct(NA, tz = "UTC"),
            error_message = conditionMessage(parsed),
            payload_reference = payload_reference,
            source_metadata = import_run_metadata(
              fetch_result$source_metadata %||% list()
            )
          )
          if (adapter_mode) {
            adapter_run_ids <- c(adapter_run_ids, run_id)
          }
        }
        summaries[[summary_index]] <- nesdis_summary_row(
          route,
          "failed",
          fetch_result$server,
          payload_bytes,
          0,
          0,
          0,
          conditionMessage(parsed)
        )
        next
      }

      transmissions_received <- attr(parsed, "transmissions_received") %||% 0L
      route_data <- nesdis_apply_mappings(parsed, route_mappings)
      route_data <- route_data[
        datetime >= route$result_since & datetime <= route$result_until
      ]
      if (nrow(route_data) > 0L) {
        data_index <- data_index + 1L
        mapped_results[[data_index]] <- route_data
      }

      result <- nesdis_write_route(
        con = con,
        route = route,
        data = route_data,
        write = write,
        overwrite = overwrite,
        source_server = fetch_result$server,
        payload_bytes = payload_bytes,
        transmissions_received = transmissions_received,
        payload_reference = payload_reference,
        source_metadata = import_run_metadata(
          fetch_result$source_metadata %||% list()
        )
      )
      summary_index <- summary_index + 1L
      summaries[[summary_index]] <- result$summary
      if (adapter_mode) {
        last_message_datetime <- if (nrow(route_data) > 0L) {
          max(route_data$datetime)
        } else {
          as.POSIXct(NA, tz = "UTC")
        }
        run_id <- nesdis_record_import_run(
          con = con,
          route = route,
          status = result$summary$status[[1L]],
          source_server = fetch_result$server,
          payload_bytes = payload_bytes,
          transmissions_received = transmissions_received,
          measurements_parsed = nrow(route_data),
          measurements_inserted = 0L,
          last_message_datetime = last_message_datetime,
          error_message = NA_character_,
          payload_reference = payload_reference,
          source_metadata = import_run_metadata(
            fetch_result$source_metadata %||% list()
          )
        )
        adapter_run_ids <- c(adapter_run_ids, run_id)
      }
    }
  }

  summary <- data.table::rbindlist(summaries, fill = TRUE)
  data <- if (length(mapped_results)) {
    data.table::rbindlist(mapped_results, fill = TRUE)
  } else {
    nesdis_empty_mapped_data()
  }

  if (adapter_mode) {
    failed <- summary$status == "failed"
    if (any(failed)) {
      stop(
        "downloadNESDIS: Could not fetch timeseries_id ",
        adapter_timeseries_id,
        ": ",
        paste(unique(summary$error_message[failed]), collapse = "; ")
      )
    }
    if (nrow(data) == 0L) {
      adapter_data <- data.table::data.table(
        datetime = as.POSIXct(character(), tz = "UTC"),
        value = numeric()
      )
      attr(adapter_data, "transmission_import_run_ids") <- adapter_run_ids
      return(adapter_data)
    }
    adapter_data <- data[
      timeseries_id == adapter_timeseries_id,
      .(transmission_route_id, datetime, value)
    ]
    if (anyDuplicated(adapter_data$datetime)) {
      if (
        anyDuplicated(adapter_data, by = c("transmission_route_id", "datetime"))
      ) {
        stop(
          "downloadNESDIS: The configured mapping produced duplicate datetimes ",
          "for timeseries_id ",
          adapter_timeseries_id,
          "."
        )
      }
      # Effective periods cannot overlap in adapter mode, so the later route
      # necessarily received its copy in a later transmission.
      route_order <- routes[order(start_datetime_setup), transmission_route_id]
      adapter_data <- adapter_data[
        order(match(transmission_route_id, route_order), decreasing = TRUE)
      ]
      adapter_data <- unique(adapter_data, by = "datetime")
    }
    adapter_data[, transmission_route_id := NULL]
    data.table::setorder(adapter_data, datetime)
    attr(adapter_data, "transmission_import_run_ids") <- adapter_run_ids
    return(adapter_data)
  }

  list(summary = summary, data = data)
}

#' @keywords internal
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

#' @keywords internal
#' @noRd
nesdis_as_utc <- function(x, argument) {
  if (length(x) != 1L) {
    stop("downloadNESDIS: ", argument, " must contain exactly one value.")
  }
  if (inherits(x, "Date")) {
    x <- as.POSIXct(x, tz = "UTC")
  } else if (!inherits(x, "POSIXct")) {
    x <- as.POSIXct(x, tz = "UTC")
  }
  if (is.na(x)) {
    stop("downloadNESDIS: Could not interpret ", argument, " as a datetime.")
  }
  as.POSIXct(as.numeric(x), origin = "1970-01-01", tz = "UTC")
}

#' @keywords internal
#' @noRd
nesdis_validate_route_ids <- function(route_ids) {
  if (is.null(route_ids)) {
    return(NULL)
  }
  route_ids <- suppressWarnings(as.integer(route_ids))
  if (
    anyNA(route_ids) ||
      any(route_ids <= 0L) ||
      anyDuplicated(route_ids)
  ) {
    stop(
      "downloadNESDIS: transmission_route_id must contain unique positive integers."
    )
  }
  route_ids
}

#' @keywords internal
#' @noRd
nesdis_validate_timeseries_id <- function(timeseries_id) {
  if (is.null(timeseries_id)) {
    return(NULL)
  }
  if (length(timeseries_id) != 1L) {
    stop("downloadNESDIS: timeseries_id must contain exactly one value.")
  }
  timeseries_id <- suppressWarnings(as.integer(timeseries_id))
  if (is.na(timeseries_id) || timeseries_id <= 0L) {
    stop("downloadNESDIS: timeseries_id must be a positive integer.")
  }
  timeseries_id
}

#' @keywords internal
#' @noRd
nesdis_get_routes <- function(
  con,
  route_ids,
  effective_at,
  start_datetime = NULL,
  location_id = NULL
) {
  params <- list(effective_at)
  if (!is.null(start_datetime)) {
    params <- c(params, list(start_datetime))
  }
  location_filter <- ""
  if (!is.null(location_id)) {
    params <- c(params, list(location_id))
    location_filter <- sprintf(" AND s.location_id = $%s", length(params))
  }
  route_filter <- if (is.null(route_ids)) {
    ""
  } else {
    paste0(
      " AND EXISTS (
         SELECT 1 FROM public.locations_metadata_transmission_routes selected
         WHERE selected.transmission_setup_id = r.transmission_setup_id
           AND selected.route_name = r.route_name
           AND selected.transmission_route_id IN (",
      paste(route_ids, collapse = ", "),
      "))"
    )
  }
  sql <- paste0(
    "SELECT
       r.transmission_route_id,
       r.transmission_setup_id,
       r.message_format,
       r.route_config::text AS route_config,
       r.route_name,
       s.platform_identifier,
       greatest(s.start_datetime, r.start_datetime) AS start_datetime_setup,
       least(s.end_datetime, r.end_datetime) AS end_datetime_setup,
       s.start_datetime AS setup_start,
       s.end_datetime AS setup_end,
       s.location_id
     FROM public.locations_metadata_transmission_routes r
     JOIN public.locations_metadata_transmission_setups s
       ON s.transmission_setup_id = r.transmission_setup_id
     JOIN instruments.transmission_methods tm
       ON tm.transmission_method_id = s.transmission_method_id
     WHERE tm.method_code = 'GOES_DCS'
       AND greatest(s.start_datetime, r.start_datetime) < $1
       AND (least(s.end_datetime, r.end_datetime) IS NULL OR
            greatest(s.start_datetime, r.start_datetime) < least(s.end_datetime, r.end_datetime))",
    if (!is.null(start_datetime)) {
      " AND (least(s.end_datetime, r.end_datetime) IS NULL OR least(s.end_datetime, r.end_datetime) > $2)"
    } else {
      ""
    },
    route_filter,
    location_filter,
    " ORDER BY r.transmission_route_id"
  )
  data.table::as.data.table(DBI::dbGetQuery(
    con,
    sql,
    params = params
  ))
}

#' @keywords internal
#' @noRd
nesdis_get_mappings <- function(con, route_ids) {
  if (length(route_ids) == 0L) {
    return(data.table::data.table())
  }
  sql <- paste0(
    "SELECT
       transmission_mapping_id,
       transmission_route_id,
       source_field,
       timeseries_id,
       value_multiplier,
       value_offset,
       missing_values::text AS missing_values,
       mapping_config::text AS mapping_config
     FROM continuous.transmission_timeseries_mappings
     WHERE enabled
       AND transmission_route_id IN (",
    paste(as.integer(route_ids), collapse = ", "),
    ")
     ORDER BY transmission_route_id, transmission_mapping_id"
  )
  data.table::as.data.table(DBI::dbGetQuery(con, sql))
}

#' @keywords internal
#' @noRd
nesdis_get_cursors <- function(con, route_ids) {
  sql <- paste0(
    "SELECT transmission_route_id, max(query_until) AS last_query_until
     FROM continuous.transmission_import_runs
     WHERE importer = 'downloadNESDIS'
       AND COALESCE(source_metadata ->> 'retrieval_mode', 'live') = 'live'
       AND status IN ('success', 'no_data')
       AND (
         COALESCE(
           (source_metadata ->> 'measurement_write_delegated')::boolean,
           FALSE
         ) = FALSE
         OR COALESCE(
           (source_metadata ->> 'measurement_write_completed')::boolean,
           FALSE
         ) = TRUE
       )
       AND transmission_route_id IN (",
    paste(as.integer(route_ids), collapse = ", "),
    ")
     GROUP BY transmission_route_id"
  )
  data.table::as.data.table(DBI::dbGetQuery(con, sql))
}

#' @keywords internal
#' @noRd
nesdis_parse_json_object <- function(x) {
  if (is.list(x) && !inherits(x, "pq_json")) {
    return(x)
  }
  if (length(x) == 0L || is.na(x) || !nzchar(x)) {
    return(list())
  }
  parsed <- jsonlite::fromJSON(as.character(x), simplifyVector = TRUE)
  if (!is.list(parsed)) {
    stop("downloadNESDIS: route_config must be a JSON object.")
  }
  parsed
}

#' @keywords internal
#' @noRd
nesdis_config_number <- function(config, key, default) {
  value <- if (
    is.null(names(config)) ||
      !key %in% names(config) ||
      is.null(config[[key]])
  ) {
    default
  } else {
    config[[key]]
  }
  value <- suppressWarnings(as.numeric(value))
  if (length(value) != 1L || is.na(value) || value < 0) {
    stop(
      "downloadNESDIS: route_config.",
      key,
      " must be one non-negative number."
    )
  }
  value
}

#' @keywords internal
#' @noRd
nesdis_default_servers <- function() {
  c(
    "cdadata.wcda.noaa.gov",
    "cdabackup.wcda.noaa.gov",
    "lrgseddn1.cr.usgs.gov",
    "lrgseddn2.cr.usgs.gov"
  )
}

#' @keywords internal
#' @noRd
nesdis_normalize_raw_messages <- function(raw_messages, dcp_addresses) {
  if (is.null(raw_messages)) {
    return(NULL)
  }
  if (is.character(raw_messages) && length(raw_messages) == 1L) {
    if (length(dcp_addresses) != 1L) {
      stop(
        "downloadNESDIS: A single unnamed raw message can only be used with ",
        "one DCP address."
      )
    }
    raw_messages <- stats::setNames(list(raw_messages), dcp_addresses)
  } else {
    raw_messages <- as.list(raw_messages)
  }
  if (!is.null(names(raw_messages))) {
    names(raw_messages) <- toupper(trimws(names(raw_messages)))
  }
  if (is.null(names(raw_messages)) || any(!nzchar(names(raw_messages)))) {
    stop("downloadNESDIS: raw_messages must be named by DCP address.")
  }
  if (anyDuplicated(names(raw_messages))) {
    stop("downloadNESDIS: raw_messages contains duplicate DCP addresses.")
  }
  missing <- setdiff(dcp_addresses, names(raw_messages))
  if (length(missing)) {
    stop(
      "downloadNESDIS: raw_messages is missing DCP address(es): ",
      paste(missing, collapse = ", "),
      "."
    )
  }
  raw_messages
}

#' @keywords internal
#' @noRd
nesdis_cache_dir <- function() {
  file.path(tempdir(), "downloadNESDIS")
}

#' @keywords internal
#' @noRd
nesdis_find_cached_payload <- function(dcp_address, since, until, transport) {
  cache_dir <- nesdis_cache_dir()
  if (!dir.exists(cache_dir)) {
    return(NULL)
  }

  cache_files <- list.files(
    cache_dir,
    pattern = paste0("^", dcp_address, "_.*\\.rds$"),
    full.names = TRUE
  )
  if (length(cache_files) == 0L) {
    return(NULL)
  }

  requested_since <- as.numeric(since)
  requested_until <- as.numeric(until)
  candidates <- lapply(cache_files, function(cache_file) {
    cached <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if (
      !is.list(cached) ||
        !identical(cached$dcp_address, dcp_address) ||
        !identical(cached$transport, transport) ||
        is.null(cached$since) ||
        is.null(cached$until) ||
        is.null(cached$result)
    ) {
      return(NULL)
    }
    cached_since <- as.numeric(cached$since)
    cached_until <- as.numeric(cached$until)
    if (
      is.na(cached_since) ||
        is.na(cached_until) ||
        cached_since > requested_since ||
        cached_until < requested_until
    ) {
      return(NULL)
    }
    list(
      payload = cached,
      width = cached_until - cached_since
    )
  })
  candidates <- Filter(Negate(is.null), candidates)
  if (length(candidates) == 0L) {
    return(NULL)
  }
  candidates[[which.min(vapply(
    candidates,
    `[[`,
    numeric(1),
    "width"
  ))]]$payload
}

#' @keywords internal
#' @noRd
nesdis_save_cached_payload <- function(
  dcp_address,
  since,
  until,
  result,
  transport
) {
  cache_dir <- nesdis_cache_dir()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- tempfile(paste0(dcp_address, "_"), cache_dir, ".rds")
  temporary_file <- tempfile(
    pattern = paste0(dcp_address, "_"),
    tmpdir = cache_dir,
    fileext = ".tmp"
  )
  on.exit(unlink(temporary_file, force = TRUE), add = TRUE)
  saveRDS(
    list(
      dcp_address = dcp_address,
      transport = transport,
      since = since,
      until = until,
      cached_at = Sys.time(),
      result = result
    ),
    temporary_file
  )
  if (!file.rename(temporary_file, cache_file)) {
    stop("downloadNESDIS: Could not finalize the LRGS payload cache file.")
  }
  invisible(cache_file)
}

#' Split one LRGS response into durable individual transmissions
#'
#' @keywords internal
#' @noRd
nesdis_split_stored_payloads <- function(message, dcp_address) {
  transmissions <- nesdis_extract_lrgs_transmissions(message, dcp_address)
  if (length(transmissions) == 0L) {
    return(data.table::data.table(
      transmission_datetime = as.POSIXct(character(), tz = "UTC"),
      payload_text = character()
    ))
  }

  raw_lines <- strsplit(message, "\r\n|\n|\r", perl = TRUE)[[1L]]
  starts <- vapply(transmissions, `[[`, integer(1), "source_line")
  ends <- c(starts[-1L] - 1L, length(raw_lines))
  payload_text <- vapply(
    seq_along(starts),
    function(i) paste(raw_lines[starts[[i]]:ends[[i]]], collapse = "\n"),
    character(1)
  )

  data.table::data.table(
    transmission_datetime = as.POSIXct(
      vapply(
        transmissions,
        function(x) as.numeric(x$transmission_time),
        numeric(1)
      ),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    payload_text = payload_text
  )
}

#' Separate and archive newly retrieved LRGS transmissions
#'
#' @keywords internal
#' @noRd
nesdis_store_payloads <- function(
  con,
  transmission_setup_ids,
  dcp_address,
  message,
  source_server,
  source_metadata,
  setup_periods
) {
  payloads <- nesdis_split_stored_payloads(message, dcp_address)
  counts <- c(transmissions_archived = 0L, transmissions_inserted = 0L)
  for (id in transmission_setup_ids) {
    setup_row <- match(id, setup_periods$transmission_setup_id)
    setup <- setup_periods[setup_row, , drop = FALSE]
    stored <- transmission_store_payloads(
      con = con,
      transmission_setup_ids = id,
      payloads = payloads[
        transmission_datetime >= setup$setup_start &
          (is.na(setup$setup_end) | transmission_datetime < setup$setup_end)
      ],
      source_server = source_server,
      source_metadata = source_metadata
    )
    counts <- counts + unlist(stored[names(counts)], use.names = FALSE)
  }
  as.list(counts)
}

#' Retrieve archived LRGS transmissions for replay
#'
#' @keywords internal
#' @noRd
nesdis_fetch_stored_payloads <- function(
  con,
  transmission_setup_ids,
  since,
  until,
  cache = TRUE
) {
  setup_ids <- unique(as.integer(transmission_setup_ids))
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) {
    stop("Stored payload cache must be TRUE or FALSE.")
  }

  cache_file <- file.path(
    nesdis_cache_dir(),
    paste0(
      "storage_",
      paste(setup_ids, collapse = "-"),
      "_",
      format(since, "%Y%m%dT%H%M%S", tz = "UTC"),
      "_",
      format(until, "%Y%m%dT%H%M%S", tz = "UTC"),
      "_",
      Sys.getpid(),
      ".rds"
    )
  )
  if (cache && file.exists(cache_file)) {
    cached <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if (is.list(cached) && !is.null(cached$message)) {
      cached$source_metadata$cache_hit <- TRUE
      return(cached)
    }
  }

  stored <- transmission_fetch_payloads(
    con = con,
    transmission_setup_ids = setup_ids,
    since = since,
    until = until
  )

  result <- if (nrow(stored) == 0L) {
    list(
      message = "",
      server = "AquaCache storage",
      source_metadata = list(
        retrieval = "continuous.transmission_payloads",
        stored_transmissions = 0L
      )
    )
  } else {
    list(
      message = paste(stored$payload_text, collapse = "\n"),
      server = "AquaCache storage",
      source_metadata = list(
        retrieval = "continuous.transmission_payloads",
        stored_transmissions = nrow(stored),
        first_transmission_datetime = format(
          min(stored$transmission_datetime),
          "%Y-%m-%dT%H:%M:%SZ",
          tz = "UTC"
        ),
        last_transmission_datetime = format(
          max(stored$transmission_datetime),
          "%Y-%m-%dT%H:%M:%SZ",
          tz = "UTC"
        )
      )
    )
  }

  if (cache) {
    dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(result, cache_file)
  }
  result
}

#' Resolve repeated observations from overlapping archived transmissions
#'
#' @keywords internal
#' @noRd
nesdis_deduplicate_stored_rows <- function(parsed) {
  transmissions_received <- attr(parsed, "transmissions_received") %||% 0L
  if (nrow(parsed) > 1L) {
    parsed <- data.table::as.data.table(parsed)
    parsed <- parsed[
      !duplicated(parsed, by = c("source_field", "datetime"), fromLast = TRUE)
    ]
  }
  attr(parsed, "transmissions_received") <- transmissions_received
  parsed
}

#' @keywords internal
#' @noRd
nesdis_fetch_cached <- function(
  dcp_address,
  since,
  until,
  client_path,
  username,
  password,
  servers,
  port,
  timezone_offset,
  timeout_seconds,
  cache = TRUE,
  archive = NULL
) {
  # OpenDCS criteria have minute precision. Expanding to full minute bounds
  # also lets sequential source_fx calls share a payload despite slightly
  # different Sys.time() values.
  fetch_since <- as.POSIXct(
    floor(as.numeric(since) / 60) * 60,
    origin = "1970-01-01",
    tz = "UTC"
  )
  fetch_until <- as.POSIXct(
    ceiling(as.numeric(until) / 60) * 60,
    origin = "1970-01-01",
    tz = "UTC"
  )

  if (!is.null(archive) && !is.function(archive)) {
    stop("downloadNESDIS: archive must be NULL or a function.")
  }

  transport <- list(
    servers = as.character(unlist(servers, use.names = FALSE)),
    port = as.integer(port),
    timezone_offset = as.numeric(timezone_offset)
  )
  if (cache) {
    cached <- nesdis_find_cached_payload(
      dcp_address,
      fetch_since,
      fetch_until,
      transport
    )
    if (!is.null(cached)) {
      result <- cached$result
      result$source_metadata <- c(
        result$source_metadata %||% list(),
        list(
          cache_hit = TRUE,
          cached_at = format(
            cached$cached_at,
            "%Y-%m-%dT%H:%M:%SZ",
            tz = "UTC"
          )
        )
      )
      if (!is.null(archive)) {
        result <- archive(result)
      }
      return(result)
    }
  }

  result <- nesdis_fetch_lrgs(
    dcp_address = dcp_address,
    since = fetch_since,
    until = fetch_until,
    client_path = client_path,
    username = username,
    password = password,
    servers = servers,
    port = port,
    timezone_offset = timezone_offset,
    timeout_seconds = timeout_seconds
  )
  if (!is.null(archive)) {
    result <- archive(result)
  }
  if (cache) {
    nesdis_save_cached_payload(
      dcp_address,
      fetch_since,
      fetch_until,
      result,
      transport
    )
  }
  result
}

#' @keywords internal
#' @noRd
nesdis_fetch_lrgs <- function(
  dcp_address,
  since,
  until,
  client_path,
  username,
  password,
  servers,
  port,
  timezone_offset,
  timeout_seconds
) {
  client_path <- nesdis_resolve_client_path(client_path)
  if (!nzchar(username)) {
    stop(
      "downloadNESDIS: Set NESDIS_LRGS_USER or pass username explicitly."
    )
  }
  if (
    length(password) != 1L ||
      is.na(password) ||
      !nzchar(password)
  ) {
    stop(
      "downloadNESDIS: Set NESDIS_LRGS_PASSWORD or pass password explicitly."
    )
  }
  servers <- as.character(unlist(servers, use.names = FALSE))
  servers <- servers[nzchar(servers)]
  if (length(servers) == 0L) {
    stop("downloadNESDIS: At least one LRGS server is required.")
  }

  criteria_file <- tempfile(
    pattern = paste0("nesdis_", dcp_address, "_"),
    fileext = ".sc"
  )
  stderr_file <- tempfile(
    pattern = paste0("nesdis_", dcp_address, "_stderr_"),
    fileext = ".log"
  )
  on.exit(
    unlink(c(criteria_file, stderr_file), force = TRUE),
    add = TRUE
  )

  writeLines(
    c(
      "#",
      "# LRGS Search Criteria",
      "#",
      paste0("DRS_SINCE: ", format(since, "%Y/%j %H:%M", tz = "UTC")),
      paste0("DRS_UNTIL: ", format(until, "%Y/%j %H:%M", tz = "UTC")),
      paste0("DCP_ADDRESS: ", dcp_address)
    ),
    criteria_file,
    useBytes = TRUE
  )

  attempts <- list()
  for (server in servers) {
    arguments <- c(
      "-Y",
      as.character(timezone_offset),
      "-h",
      server,
      "-p",
      as.character(as.integer(port)),
      "-u",
      username
    )
    arguments <- c(arguments, "-P", password)
    arguments <- c(
      arguments,
      "-f",
      criteria_file,
      "-n"
    )
    normalized_client <- normalizePath(
      client_path,
      winslash = "\\",
      mustWork = TRUE
    )
    # Keep diagnostics on stderr for system2() to capture. Asking OpenDCS to
    # manage a separate -l file can fail before it connects to the LRGS.
    unlink(stderr_file, force = TRUE)
    output <- tryCatch(
      suppressWarnings(
        system2(
          normalized_client,
          args = vapply(arguments, shQuote, character(1), type = "cmd"),
          stdout = TRUE,
          stderr = stderr_file,
          timeout = as.integer(timeout_seconds)
        )
      ),
      error = identity
    )

    if (inherits(output, "error")) {
      diagnostic_text <- nesdis_redact_password(
        conditionMessage(output),
        password
      )
      attempts[[server]] <- list(
        status = NA_integer_,
        payload_bytes = 0,
        failed = TRUE,
        diagnostic = diagnostic_text
      )
      next
    }
    status <- attr(output, "status") %||% 0L
    raw_message_text <- paste(output, collapse = "\n")
    stderr_text <- if (file.exists(stderr_file)) {
      paste(readLines(stderr_file, warn = FALSE), collapse = "\n")
    } else {
      ""
    }
    # OpenDCS may exit successfully after printing status or exception text.
    # Only a valid requested-DCP header is a retrieved payload. The extractor
    # also handles protocol boundary bytes before a header. Inspect the raw
    # stdout: a password can legitimately occur in a DCP header or body and
    # must never be replaced before parsing or caching.
    transmissions <- nesdis_extract_lrgs_transmissions(
      raw_message_text,
      dcp_address
    )
    has_payload <- length(transmissions) > 0L
    if (has_payload) {
      payload_start <- transmissions[[1L]]$source_line
      message_text <- paste(
        output[payload_start:length(output)],
        collapse = "\n"
      )
      stdout_diagnostic <- if (payload_start > 1L) {
        paste(output[seq_len(payload_start - 1L)], collapse = "\n")
      } else {
        ""
      }
    } else {
      message_text <- ""
      stdout_diagnostic <- raw_message_text
    }
    # Some OpenDCS launchers print the complete Java command, including the
    # value supplied to -P. Only diagnostic output is redacted. Successful
    # payload output starts at the first validated header and stays untouched.
    stdout_diagnostic <- nesdis_redact_password(stdout_diagnostic, password)
    stderr_text <- nesdis_redact_password(stderr_text, password)
    diagnostic_text <- paste(
      c(stdout_diagnostic, stderr_text)[
        nzchar(c(stdout_diagnostic, stderr_text))
      ],
      collapse = "\n"
    )
    command_failed <- !identical(status, 0L) ||
      (!has_payload &&
        grepl(
          "exception|error|unable to|failed",
          diagnostic_text,
          ignore.case = TRUE
        ))
    attempts[[server]] <- list(
      status = status,
      payload_bytes = length(charToRaw(enc2utf8(message_text))),
      failed = command_failed,
      diagnostic = diagnostic_text
    )
    if (!command_failed && has_payload) {
      return(list(
        message = message_text,
        server = server,
        source_metadata = list(
          retrieval = "OpenDCS getDcpMessages",
          attempted_servers = names(attempts),
          lrgs_port = as.integer(port)
        )
      ))
    }
  }

  # A successful empty response is a valid no-data result. If every call
  # failed, retain the attempt summary in the error without exposing secrets.
  successful <- vapply(
    attempts,
    function(x) {
      is.list(x) && identical(x$status, 0L) && !isTRUE(x$failed)
    },
    logical(1)
  )
  if (any(successful)) {
    server <- names(attempts)[which(successful)[1L]]
    return(list(
      message = "",
      server = server,
      source_metadata = list(
        retrieval = "OpenDCS getDcpMessages",
        attempted_servers = names(attempts),
        lrgs_port = as.integer(port)
      )
    ))
  }

  failure_details <- vapply(
    names(attempts),
    function(server) {
      attempt <- attempts[[server]]
      diagnostic <- attempt$diagnostic
      if (length(diagnostic) == 0L || !nzchar(diagnostic)) {
        diagnostic <- "OpenDCS exited without a usable response."
      }
      paste0(server, ": ", diagnostic)
    },
    character(1)
  )
  stop(
    "downloadNESDIS: All LRGS servers failed for DCP ",
    dcp_address,
    ". ",
    paste(failure_details, collapse = "; "),
    "."
  )
}

#' @keywords internal
#' @noRd
nesdis_redact_password <- function(text, password) {
  if (
    !length(text) ||
      !length(password) ||
      is.na(password) ||
      !nzchar(password)
  ) {
    return(text)
  }
  gsub(password, "<redacted>", text, fixed = TRUE)
}

#' @keywords internal
#' @noRd
nesdis_resolve_client_path <- function(
  client_path = NULL,
  standard_install_roots = if (.Platform$OS.type == "windows") {
    character()
  } else {
    c(
      "/opt/opendcs",
      "/opt/OpenDCS",
      "/usr/local/opendcs",
      "/usr/local/OpenDCS"
    )
  }
) {
  if (!is.null(client_path)) {
    if (
      length(client_path) != 1L ||
        is.na(client_path) ||
        !nzchar(trimws(client_path))
    ) {
      stop(
        "downloadNESDIS: client_path must be NULL or one non-empty path."
      )
    }
    client_path <- path.expand(trimws(client_path))
    if (!file.exists(client_path)) {
      stop(
        "downloadNESDIS: OpenDCS LRGS client was not found at '",
        client_path,
        "'."
      )
    }
    if (.Platform$OS.type != "windows" && file.access(client_path, 1L) != 0L) {
      stop(
        "downloadNESDIS: OpenDCS LRGS client is not executable: '",
        client_path,
        "'."
      )
    }
    return(normalizePath(
      client_path,
      winslash = if (.Platform$OS.type == "windows") "\\" else "/",
      mustWork = TRUE
    ))
  }

  launcher_names <- if (.Platform$OS.type == "windows") {
    c("getDcpMessages.bat", "getDcpMessages")
  } else {
    "getDcpMessages"
  }
  candidates <- character()

  environment_client <- trimws(Sys.getenv(
    "NESDIS_LRGS_CLIENT",
    unset = ""
  ))
  if (nzchar(environment_client)) {
    candidates <- c(candidates, environment_client)
  }

  path_clients <- unname(Sys.which(launcher_names))
  candidates <- c(candidates, path_clients[nzchar(path_clients)])

  dcstool_home <- trimws(Sys.getenv("DCSTOOL_HOME", unset = ""))
  if (nzchar(dcstool_home)) {
    candidates <- c(
      candidates,
      file.path(dcstool_home, "bin", launcher_names)
    )
  }

  # Linux OpenDCS packages are commonly unpacked into a versioned directory,
  # for example /opt/opendcs/7.0.17/opendcs-7.0.17/bin. Search only bounded,
  # conventional roots and prefer the most recently modified installation.
  standard_install_roots <- unique(path.expand(
    standard_install_roots[
      !is.na(standard_install_roots) & nzchar(standard_install_roots)
    ]
  ))
  standard_clients <- unlist(
    lapply(
      standard_install_roots[dir.exists(standard_install_roots)],
      function(root) {
        matches <- list.files(
          root,
          pattern = "^getDcpMessages(\\.bat)?$",
          recursive = TRUE,
          full.names = TRUE
        )
        matches[
          basename(matches) %in%
            launcher_names &
            basename(dirname(matches)) == "bin"
        ]
      }
    ),
    use.names = FALSE
  )
  if (length(standard_clients) > 1L) {
    modified <- as.numeric(file.info(standard_clients)$mtime)
    standard_clients <- standard_clients[
      order(modified, standard_clients, decreasing = TRUE, na.last = TRUE)
    ]
  }
  candidates <- c(candidates, standard_clients)

  if (.Platform$OS.type == "windows") {
    candidates <- c(
      candidates,
      "C:/opendcs-7.0.16-RC06/bin/getDcpMessages.bat"
    )
  }

  candidates <- unique(path.expand(candidates[nzchar(candidates)]))
  usable <- file.exists(candidates)
  if (.Platform$OS.type != "windows" && any(usable)) {
    usable[usable] <- file.access(candidates[usable], 1L) == 0L
  }
  if (any(usable)) {
    return(normalizePath(
      candidates[which(usable)[1L]],
      winslash = if (.Platform$OS.type == "windows") "\\" else "/",
      mustWork = TRUE
    ))
  }

  checked <- if (length(candidates)) {
    paste(sprintf("'%s'", candidates), collapse = ", ")
  } else {
    "no candidate files"
  }
  stop(
    "downloadNESDIS: OpenDCS LRGS client was not found. Pass client_path, ",
    "set NESDIS_LRGS_CLIENT, add getDcpMessages to PATH, or set ",
    "DCSTOOL_HOME. AquaCache also searches standard OpenDCS installations ",
    "under /opt and /usr/local on Unix-like systems. Checked: ",
    checked,
    "."
  )
}

#' @keywords internal
#' @noRd
nesdis_parse_dispatch <- function(
  message,
  dcp_address,
  message_format,
  route_config = list(),
  parser = NULL
) {
  if (!is.list(route_config) || inherits(route_config, "pq_json")) {
    route_config <- nesdis_parse_json_object(route_config)
  }
  parser_config <- route_config$parser_config %||% list()
  if (!is.list(parser_config) || inherits(parser_config, "pq_json")) {
    stop("downloadNESDIS: route_config.parser_config must be a JSON object.")
  }

  if (!is.null(parser)) {
    if (!is.function(parser)) {
      stop("downloadNESDIS: parser must be a function.")
    }
    parser_args <- list(
      message = message,
      dcp_address = dcp_address,
      message_format = message_format
    )
    parser_formals <- names(formals(parser))
    if ("route_config" %in% parser_formals || "..." %in% parser_formals) {
      parser_args$route_config <- route_config
    }
    parsed <- do.call(parser, parser_args)
    return(nesdis_validate_parser_output(parsed))
  }

  normalized_format <- gsub("[^A-Z0-9]", "", toupper(message_format %||% ""))
  if (normalized_format %in% c("SHEF", "SHEFMCMASTER")) {
    return(nesdis_parse_shef(message, dcp_address, parser_config))
  }
  if (normalized_format %in% c("CSV", "COMMADELIMITED", "COMMASEPARATED")) {
    return(nesdis_parse_delimited(message, dcp_address, parser_config))
  }
  if (normalized_format %in% c("BLM", "BUREAUOFLANDMANAGEMENT")) {
    return(nesdis_parse_blm(message, dcp_address, parser_config))
  }
  stop(
    "downloadNESDIS: Unsupported message_format '",
    message_format,
    "'. Supported built-in formats are SHEF, SHEF_McMaster, CSV, ",
    "comma-delimited, and BLM; pass a custom parser function for another ",
    "format."
  )
}

#' @keywords internal
#' @noRd
nesdis_extract_lrgs_transmissions <- function(message, dcp_address) {
  if (length(message) == 0L || is.na(message) || !nzchar(message)) {
    return(list())
  }

  dcp_address <- toupper(trimws(dcp_address))
  lines <- strsplit(message, "\r\n|\n|\r", perl = TRUE)[[1L]]
  lines <- trimws(lines)

  # DCP messages may end with a non-printing protocol byte. getDcpMessages
  # adds a newline between messages, leaving that byte at the beginning of
  # the next header line. Normalize only prefixes containing no printable
  # characters so payload text cannot be mistaken for a transmission header.
  address_positions <- regexpr(
    dcp_address,
    toupper(lines),
    fixed = TRUE
  )
  header_prefix_is_nonprinting <- vapply(
    seq_along(lines),
    function(i) {
      position <- address_positions[[i]]
      if (position < 1L) {
        return(FALSE)
      }
      prefix <- substr(lines[[i]], 1L, position - 1L)
      !grepl("[[:graph:]]", prefix)
    },
    logical(1)
  )
  lines[header_prefix_is_nonprinting] <- substring(
    lines[header_prefix_is_nonprinting],
    address_positions[header_prefix_is_nonprinting]
  )

  possible_header <- header_prefix_is_nonprinting &
    startsWith(toupper(lines), dcp_address) &
    nchar(lines, type = "chars") >= 37L &
    grepl("^[[:digit:]]{11}$", substr(lines, 9L, 19L))
  starts <- which(possible_header)
  if (!length(starts)) {
    return(list())
  }

  transmissions <- vector("list", length(starts))
  valid_index <- 0L
  for (i in seq_along(starts)) {
    first <- starts[[i]]
    last <- if (i < length(starts)) starts[[i + 1L]] - 1L else length(lines)
    header_line <- lines[[first]]
    header_chars <- nchar(header_line, type = "chars")
    if (header_chars < 37L) {
      next
    }

    transmission_time <- as.POSIXct(
      strptime(substr(header_line, 9L, 19L), "%y%j%H%M%S", tz = "UTC")
    )
    if (is.na(transmission_time)) {
      next
    }

    # The LRGS header is 37 characters through Message Size. GPS Synch is an
    # optional 38th character; when it is absent, an inline SHEF payload starts
    # with ':' at position 38. Most line-oriented payloads begin on the next
    # line and therefore need no special handling here.
    header_chars_used <- if (
      header_chars >= 38L && substr(header_line, 38L, 38L) != ":"
    ) {
      38L
    } else {
      37L
    }
    inline_payload <- if (header_chars > header_chars_used) {
      trimws(substr(
        header_line,
        header_chars_used + 1L,
        header_chars
      ))
    } else {
      ""
    }
    following_lines <- if (last > first) {
      lines[(first + 1L):last]
    } else {
      character()
    }
    body_lines <- c(inline_payload, following_lines)
    body_lines <- body_lines[nzchar(body_lines)]

    valid_index <- valid_index + 1L
    transmissions[[valid_index]] <- list(
      header = substr(header_line, 1L, header_chars_used),
      transmission_time = transmission_time,
      body_lines = body_lines,
      transmission_sequence = i,
      source_line = first
    )
  }
  transmissions[seq_len(valid_index)]
}

#' @keywords internal
#' @noRd
nesdis_lrgs_header_rows <- function(
  header,
  transmission_time,
  order_offset = 0L
) {
  header_values <- list(
    YSS = trimws(substr(header, 21L, 22L)),
    DCP_Freq_Drft = trimws(substr(header, 23L, 24L)),
    `Message Size` = trimws(substr(header, 33L, 37L)),
    `GPS Synch` = substr(header, 38L, 38L)
  )
  for (field in names(header_values)) {
    header_values[[field]] <- nesdis_signal_value(header_values[[field]], field)
  }

  raw_values <- unlist(header_values, use.names = FALSE)
  data.table::data.table(
    source_field = names(header_values),
    datetime = transmission_time,
    raw_value = as.character(raw_values),
    value = suppressWarnings(as.numeric(raw_values)),
    transmission_order = order_offset + seq_along(header_values)
  )
}

#' @keywords internal
#' @noRd
nesdis_empty_parsed_data <- function(transmissions_received = 0L) {
  result <- data.table::data.table(
    source_field = character(),
    datetime = as.POSIXct(character(), tz = "UTC"),
    raw_value = character(),
    value = numeric()
  )
  attr(result, "transmissions_received") <- as.integer(transmissions_received)
  result
}

#' @keywords internal
#' @noRd
nesdis_finalize_parsed_data <- function(rows, transmissions_received) {
  if (!length(rows)) {
    return(nesdis_empty_parsed_data(transmissions_received))
  }
  result <- data.table::rbindlist(rows, fill = TRUE)
  if (!nrow(result)) {
    return(nesdis_empty_parsed_data(transmissions_received))
  }
  data.table::setorder(result, source_field, datetime, transmission_order)
  result <- result[, .SD[.N], by = .(source_field, datetime)]
  result[, transmission_order := NULL]
  data.table::setorder(result, datetime, source_field)
  attr(result, "transmissions_received") <- as.integer(transmissions_received)
  result
}

#' @keywords internal
#' @noRd
nesdis_parser_fields <- function(config, format_name) {
  fields <- config$fields %||% character()
  fields <- as.character(unlist(fields, use.names = FALSE))
  fields <- trimws(fields)
  if (!length(fields) || any(!nzchar(fields)) || anyDuplicated(fields)) {
    stop(
      "downloadNESDIS: route_config.parser_config.fields must contain ",
      "unique, non-empty field names for ",
      format_name,
      "."
    )
  }
  fields
}

#' @keywords internal
#' @noRd
nesdis_parser_number <- function(config, key, default = 0, minimum = 0) {
  value <- config[[key]] %||% default
  value <- suppressWarnings(as.numeric(value))
  if (length(value) != 1L || is.na(value) || value < minimum) {
    stop(
      "downloadNESDIS: route_config.parser_config.",
      key,
      " must be one number greater than or equal to ",
      minimum,
      "."
    )
  }
  value
}

#' @keywords internal
#' @noRd
nesdis_parser_choice <- function(config, key, default, choices) {
  value <- tolower(as.character(config[[key]] %||% default))
  if (length(value) != 1L || is.na(value) || !value %in% choices) {
    stop(
      "downloadNESDIS: route_config.parser_config.",
      key,
      " must be one of: ",
      paste(choices, collapse = ", "),
      "."
    )
  }
  value
}

#' @keywords internal
#' @noRd
nesdis_parse_blm <- function(message, dcp_address, config) {
  fields <- nesdis_parser_fields(config, "BLM")
  interval_seconds <- nesdis_parser_number(
    config,
    "sample_interval_seconds",
    default = 0
  )
  offset_seconds <- nesdis_parser_number(
    config,
    "sample_offset_seconds",
    default = 0
  )
  timestamp_floor_seconds <- nesdis_parser_number(
    config,
    "timestamp_floor_seconds",
    default = 0
  )
  values_order <- nesdis_parser_choice(
    config,
    "values_order",
    default = "oldest_first",
    choices = c("newest_first", "oldest_first")
  )
  strict_field_count <- config$strict_field_count %||% TRUE
  if (
    !is.logical(strict_field_count) ||
      length(strict_field_count) != 1L ||
      is.na(strict_field_count)
  ) {
    stop(
      "downloadNESDIS: route_config.parser_config.strict_field_count must ",
      "be TRUE or FALSE."
    )
  }
  include_header <- config$include_lrgs_header_fields %||% TRUE
  if (
    !is.logical(include_header) ||
      length(include_header) != 1L ||
      is.na(include_header)
  ) {
    stop(
      "downloadNESDIS: route_config.parser_config.include_lrgs_header_fields ",
      "must be TRUE or FALSE."
    )
  }
  delimiter_pattern <- as.character(
    config$delimiter_pattern %||% "[[:space:]]+"
  )
  if (length(delimiter_pattern) != 1L || !nzchar(delimiter_pattern)) {
    stop(
      "downloadNESDIS: route_config.parser_config.delimiter_pattern must be ",
      "one non-empty regular expression."
    )
  }

  transmissions <- nesdis_extract_lrgs_transmissions(message, dcp_address)
  if (!length(transmissions)) {
    return(nesdis_empty_parsed_data())
  }

  rows <- list()
  row_index <- 0L
  for (transmission in transmissions) {
    body_lines <- transmission$body_lines
    no_data <- grepl(
      "^NO[[:space:]]+DATA([[:space:]]+AVAILABLE.*)?$",
      body_lines,
      ignore.case = TRUE
    )
    body_lines <- body_lines[!no_data]
    if (!length(body_lines)) {
      next
    }
    if (strict_field_count && length(body_lines) != length(fields)) {
      stop(
        "downloadNESDIS: BLM payload for DCP ",
        dcp_address,
        " at ",
        format(transmission$transmission_time, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
        " UTC has ",
        length(body_lines),
        " field rows; parser_config.fields defines ",
        length(fields),
        "."
      )
    }

    order_base <- transmission$transmission_sequence * 1000000L
    if (include_header) {
      row_index <- row_index + 1L
      rows[[row_index]] <- nesdis_lrgs_header_rows(
        transmission$header,
        transmission$transmission_time,
        order_base
      )
    }

    field_count <- min(length(body_lines), length(fields))
    for (field_index in seq_len(field_count)) {
      raw_values <- strsplit(
        trimws(body_lines[[field_index]]),
        delimiter_pattern,
        perl = TRUE
      )[[1L]]
      raw_values <- raw_values[nzchar(raw_values)]
      if (!length(raw_values)) {
        next
      }
      if (length(raw_values) > 1L && interval_seconds <= 0) {
        stop(
          "downloadNESDIS: BLM field '",
          fields[[field_index]],
          "' contains multiple samples but parser_config.sample_interval_seconds ",
          "is not positive."
        )
      }

      sample_age <- seq.int(0L, length(raw_values) - 1L)
      if (values_order == "oldest_first") {
        sample_age <- rev(sample_age)
      }
      observation_time <- transmission$transmission_time
      if (timestamp_floor_seconds > 0) {
        observation_time <- as.POSIXct(
          floor(as.numeric(observation_time) / timestamp_floor_seconds) *
            timestamp_floor_seconds,
          origin = "1970-01-01",
          tz = "UTC"
        )
      }
      datetimes <- observation_time -
        offset_seconds -
        sample_age * interval_seconds
      row_index <- row_index + 1L
      rows[[row_index]] <- data.table::data.table(
        source_field = fields[[field_index]],
        datetime = as.POSIXct(
          as.numeric(datetimes),
          origin = "1970-01-01",
          tz = "UTC"
        ),
        raw_value = raw_values,
        value = vapply(raw_values, nesdis_numeric_value, numeric(1)),
        transmission_order = order_base +
          100L +
          field_index * 1000L +
          seq_along(raw_values)
      )
    }
  }
  nesdis_finalize_parsed_data(rows, length(transmissions))
}

#' @keywords internal
#' @noRd
nesdis_parse_delimited_datetime <- function(values, format_string, timezone) {
  values <- as.character(values)
  if (
    !is.null(format_string) && length(format_string) && nzchar(format_string)
  ) {
    parsed <- as.POSIXct(strptime(values, format_string, tz = timezone))
  } else {
    candidates <- c(
      "%Y-%m-%dT%H:%M:%S",
      "%Y-%m-%d %H:%M:%S",
      "%Y/%m/%d %H:%M:%S"
    )
    parsed <- as.POSIXct(
      rep(NA_real_, length(values)),
      origin = "1970-01-01",
      tz = timezone
    )
    for (candidate in candidates) {
      missing <- is.na(parsed)
      if (!any(missing)) {
        break
      }
      parsed[missing] <- as.POSIXct(
        strptime(values[missing], candidate, tz = timezone)
      )
    }
  }
  as.POSIXct(as.numeric(parsed), origin = "1970-01-01", tz = "UTC")
}

#' @keywords internal
#' @noRd
nesdis_parse_delimited <- function(message, dcp_address, config) {
  has_header <- config$has_header %||% FALSE
  if (
    !is.logical(has_header) || length(has_header) != 1L || is.na(has_header)
  ) {
    stop(
      "downloadNESDIS: route_config.parser_config.has_header must be TRUE or FALSE."
    )
  }
  fields <- if (has_header) character() else nesdis_parser_fields(config, "CSV")
  delimiter <- as.character(config$delimiter %||% ",")
  if (length(delimiter) != 1L || nchar(delimiter, type = "chars") != 1L) {
    stop(
      "downloadNESDIS: route_config.parser_config.delimiter must be one character."
    )
  }
  quote_character <- as.character(config$quote %||% "\"")
  if (length(quote_character) != 1L) {
    stop("downloadNESDIS: route_config.parser_config.quote must be one string.")
  }
  datetime_field <- as.character(config$datetime_field %||% "")
  if (length(datetime_field) != 1L) {
    stop(
      "downloadNESDIS: route_config.parser_config.datetime_field must be one field name."
    )
  }
  datetime_format <- config$datetime_format %||% NULL
  if (!is.null(datetime_format)) {
    datetime_format <- as.character(datetime_format)
    if (length(datetime_format) != 1L) {
      stop(
        "downloadNESDIS: route_config.parser_config.datetime_format must be ",
        "one format string."
      )
    }
  }
  datetime_timezone <- as.character(config$datetime_timezone %||% "UTC")
  if (length(datetime_timezone) != 1L || !nzchar(datetime_timezone)) {
    stop(
      "downloadNESDIS: route_config.parser_config.datetime_timezone must be ",
      "one non-empty timezone."
    )
  }
  record_interval <- nesdis_parser_number(
    config,
    "record_interval_seconds",
    default = 0
  )
  record_offset <- nesdis_parser_number(
    config,
    "record_offset_seconds",
    default = 0
  )
  timestamp_floor_seconds <- nesdis_parser_number(
    config,
    "timestamp_floor_seconds",
    default = 0
  )
  records_order <- nesdis_parser_choice(
    config,
    "records_order",
    default = "oldest_first",
    choices = c("newest_first", "oldest_first")
  )
  skip_rows <- nesdis_parser_number(config, "skip_rows", default = 0)
  if (skip_rows != as.integer(skip_rows)) {
    stop(
      "downloadNESDIS: route_config.parser_config.skip_rows must be a whole number."
    )
  }
  include_header <- config$include_lrgs_header_fields %||% TRUE
  if (
    !is.logical(include_header) ||
      length(include_header) != 1L ||
      is.na(include_header)
  ) {
    stop(
      "downloadNESDIS: route_config.parser_config.include_lrgs_header_fields ",
      "must be TRUE or FALSE."
    )
  }

  transmissions <- nesdis_extract_lrgs_transmissions(message, dcp_address)
  if (!length(transmissions)) {
    return(nesdis_empty_parsed_data())
  }

  rows <- list()
  row_index <- 0L
  for (transmission in transmissions) {
    body_lines <- transmission$body_lines
    body_lines <- body_lines[
      !grepl(
        "^NO[[:space:]]+DATA([[:space:]]+AVAILABLE.*)?$",
        body_lines,
        ignore.case = TRUE
      )
    ]
    if (skip_rows > 0L && length(body_lines)) {
      body_lines <- body_lines[-seq_len(min(skip_rows, length(body_lines)))]
    }
    if (!length(body_lines)) {
      next
    }

    text_connection <- textConnection(paste(body_lines, collapse = "\n"))
    parsed_table <- tryCatch(
      utils::read.table(
        text_connection,
        header = has_header,
        sep = delimiter,
        quote = quote_character,
        comment.char = "",
        fill = TRUE,
        blank.lines.skip = TRUE,
        colClasses = "character",
        na.strings = character(),
        stringsAsFactors = FALSE,
        check.names = FALSE,
        strip.white = TRUE
      ),
      error = identity
    )
    close(text_connection)
    if (inherits(parsed_table, "error")) {
      stop(
        "downloadNESDIS: Could not parse delimited payload for DCP ",
        dcp_address,
        ": ",
        conditionMessage(parsed_table)
      )
    }
    if (!nrow(parsed_table)) {
      next
    }
    names(parsed_table) <- trimws(names(parsed_table))
    if (!has_header) {
      if (ncol(parsed_table) != length(fields)) {
        stop(
          "downloadNESDIS: Delimited payload for DCP ",
          dcp_address,
          " has ",
          ncol(parsed_table),
          " columns; parser_config.fields defines ",
          length(fields),
          "."
        )
      }
      names(parsed_table) <- fields
    }
    if (
      any(!nzchar(names(parsed_table))) || anyDuplicated(names(parsed_table))
    ) {
      stop(
        "downloadNESDIS: Delimited payload field names must be unique and non-empty."
      )
    }

    if (nzchar(datetime_field)) {
      if (!datetime_field %in% names(parsed_table)) {
        stop(
          "downloadNESDIS: parser_config.datetime_field '",
          datetime_field,
          "' is not present in the delimited payload."
        )
      }
      datetimes <- nesdis_parse_delimited_datetime(
        parsed_table[[datetime_field]],
        datetime_format,
        datetime_timezone
      )
      if (anyNA(datetimes)) {
        stop(
          "downloadNESDIS: Could not parse one or more values in delimited ",
          "datetime field '",
          datetime_field,
          "'."
        )
      }
    } else {
      if (nrow(parsed_table) > 1L && record_interval <= 0) {
        stop(
          "downloadNESDIS: A delimited payload with multiple records requires ",
          "parser_config.datetime_field or a positive ",
          "parser_config.record_interval_seconds."
        )
      }
      record_age <- seq.int(0L, nrow(parsed_table) - 1L)
      if (records_order == "oldest_first") {
        record_age <- rev(record_age)
      }
      datetimes <- transmission$transmission_time -
        record_offset -
        record_age * record_interval
    }
    if (timestamp_floor_seconds > 0) {
      datetimes <- as.POSIXct(
        floor(as.numeric(datetimes) / timestamp_floor_seconds) *
          timestamp_floor_seconds,
        origin = "1970-01-01",
        tz = "UTC"
      )
    }

    order_base <- transmission$transmission_sequence * 1000000L
    if (include_header) {
      row_index <- row_index + 1L
      rows[[row_index]] <- nesdis_lrgs_header_rows(
        transmission$header,
        transmission$transmission_time,
        order_base
      )
    }
    value_fields <- setdiff(names(parsed_table), datetime_field)
    for (field_index in seq_along(value_fields)) {
      field <- value_fields[[field_index]]
      raw_values <- as.character(parsed_table[[field]])
      row_index <- row_index + 1L
      rows[[row_index]] <- data.table::data.table(
        source_field = field,
        datetime = as.POSIXct(
          as.numeric(datetimes),
          origin = "1970-01-01",
          tz = "UTC"
        ),
        raw_value = raw_values,
        value = vapply(raw_values, nesdis_numeric_value, numeric(1)),
        transmission_order = order_base +
          100L +
          field_index * 1000L +
          seq_along(raw_values)
      )
    }
  }
  nesdis_finalize_parsed_data(rows, length(transmissions))
}

#' @keywords internal
#' @noRd
nesdis_validate_parser_output <- function(parsed) {
  transmissions_received <- attr(parsed, "transmissions_received") %||% 0L
  parsed <- data.table::as.data.table(parsed)
  required <- c("source_field", "datetime", "raw_value", "value")
  missing <- setdiff(required, names(parsed))
  if (length(missing)) {
    stop(
      "downloadNESDIS: Custom parser output is missing column(s): ",
      paste(missing, collapse = ", "),
      "."
    )
  }
  if (!inherits(parsed$datetime, "POSIXct")) {
    parsed[, datetime := as.POSIXct(datetime, tz = "UTC")]
  }
  parsed[,
    datetime := as.POSIXct(
      as.numeric(datetime),
      origin = "1970-01-01",
      tz = "UTC"
    )
  ]
  parsed[, source_field := as.character(source_field)]
  parsed[, raw_value := as.character(raw_value)]
  parsed[, value := suppressWarnings(as.numeric(value))]
  parsed <- parsed[
    !is.na(datetime) & nzchar(source_field)
  ]
  attr(parsed, "transmissions_received") <- as.integer(transmissions_received)
  parsed
}

#' @keywords internal
#' @noRd
nesdis_parse_shef <- function(message, dcp_address, config = list()) {
  timestamp_floor_seconds <- nesdis_parser_number(
    config,
    "timestamp_floor_seconds",
    default = 0
  )
  if (length(message) == 0L || is.na(message) || !nzchar(message)) {
    empty <- data.table::data.table(
      source_field = character(),
      datetime = as.POSIXct(character(), tz = "UTC"),
      raw_value = character(),
      value = numeric()
    )
    attr(empty, "transmissions_received") <- 0L
    return(empty)
  }

  lines <- strsplit(message, "\r\n|\n|\r", perl = TRUE)[[1L]]
  lines <- trimws(lines)
  lines <- lines[startsWith(lines, dcp_address)]
  if (length(lines) == 0L) {
    empty <- data.table::data.table(
      source_field = character(),
      datetime = as.POSIXct(character(), tz = "UTC"),
      raw_value = character(),
      value = numeric()
    )
    attr(empty, "transmissions_received") <- 0L
    return(empty)
  }

  parsed_lines <- lapply(
    lines,
    nesdis_parse_shef_line,
    dcp_address = dcp_address
  )
  valid <- !vapply(parsed_lines, is.null, logical(1))
  parsed_lines <- parsed_lines[valid]
  if (length(parsed_lines) == 0L) {
    stop(
      "downloadNESDIS: Payload for DCP ",
      dcp_address,
      " contained no valid LRGS/SHEF transmissions."
    )
  }

  result <- data.table::rbindlist(parsed_lines, fill = TRUE)
  if (timestamp_floor_seconds > 0) {
    result[,
      datetime := as.POSIXct(
        floor(as.numeric(datetime) / timestamp_floor_seconds) *
          timestamp_floor_seconds,
        origin = "1970-01-01",
        tz = "UTC"
      )
    ]
  }
  data.table::setorder(result, source_field, datetime, transmission_order)
  result <- result[, .SD[.N], by = .(source_field, datetime)]
  result[, transmission_order := NULL]
  data.table::setorder(result, datetime, source_field)
  attr(result, "transmissions_received") <- length(parsed_lines)
  result
}

#' @keywords internal
#' @noRd
nesdis_parse_shef_line <- function(line, dcp_address) {
  parts <- strsplit(line, ":", fixed = TRUE)[[1L]]
  header <- parts[[1L]]
  if (
    nchar(header, type = "chars") < 37L ||
      !startsWith(header, dcp_address)
  ) {
    return(NULL)
  }

  timestamp_text <- substr(header, 9L, 19L)
  transmission_time <- as.POSIXct(
    strptime(timestamp_text, format = "%y%j%H%M%S", tz = "UTC")
  )
  if (is.na(transmission_time)) {
    return(NULL)
  }

  header_values <- list(
    YSS = trimws(substr(header, 21L, 22L)),
    DCP_Freq_Drft = trimws(substr(header, 23L, 24L)),
    `Message Size` = trimws(substr(header, 33L, 37L)),
    `GPS Synch` = substr(header, 38L, 38L)
  )
  header_values$YSS <- nesdis_signal_value(header_values$YSS, "YSS")
  header_values$DCP_Freq_Drft <- nesdis_signal_value(
    header_values$DCP_Freq_Drft,
    "DCP_Freq_Drft"
  )
  header_values$`Message Size` <- nesdis_signal_value(
    header_values$`Message Size`,
    "Message Size"
  )
  header_values$`GPS Synch` <- nesdis_signal_value(
    header_values$`GPS Synch`,
    "GPS Synch"
  )

  rows <- list()
  index <- 0L
  for (field in names(header_values)) {
    index <- index + 1L
    raw_value <- as.character(header_values[[field]])
    rows[[index]] <- data.table::data.table(
      source_field = field,
      datetime = transmission_time,
      raw_value = raw_value,
      value = suppressWarnings(as.numeric(raw_value)),
      transmission_order = index
    )
  }

  if (length(parts) > 1L) {
    for (segment in parts[-1L]) {
      segment_rows <- nesdis_parse_shef_segment(
        segment,
        transmission_time,
        index
      )
      if (nrow(segment_rows)) {
        index <- max(segment_rows$transmission_order)
        rows[[length(rows) + 1L]] <- segment_rows
      }
    }
  }
  data.table::rbindlist(rows, fill = TRUE)
}

#' @keywords internal
#' @noRd
nesdis_signal_value <- function(value, field) {
  if (field == "GPS Synch") {
    return(if (identical(value, "\"")) "1" else value)
  }
  value
}

#' @keywords internal
#' @noRd
nesdis_parse_shef_segment <- function(
  segment,
  transmission_time,
  order_offset = 0L
) {
  segment <- trimws(segment)
  if (!nzchar(segment)) {
    return(data.table::data.table())
  }
  tokens <- strsplit(segment, "[[:space:]]+", perl = TRUE)[[1L]]
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) < 2L) {
    return(data.table::data.table())
  }

  source_field <- tokens[[1L]]
  if (!grepl("^[[:alnum:]_.-]+$", source_field)) {
    return(data.table::data.table())
  }

  if (length(tokens) >= 4L) {
    offset_minutes <- suppressWarnings(as.numeric(tokens[[2L]]))
    interval_minutes <- suppressWarnings(as.numeric(
      gsub("[^0-9+.-]", "", tokens[[3L]])
    ))
    if (is.na(offset_minutes) || is.na(interval_minutes)) {
      return(data.table::data.table())
    }
    raw_values <- tokens[4L:length(tokens)]
    datetimes <- transmission_time -
      offset_minutes * 60 -
      seq.int(0, length(raw_values) - 1L) * interval_minutes * 60
  } else {
    raw_values <- tokens[[2L]]
    datetimes <- transmission_time
  }

  values <- vapply(raw_values, nesdis_numeric_value, numeric(1))
  data.table::data.table(
    source_field = source_field,
    datetime = as.POSIXct(
      as.numeric(datetimes),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    raw_value = as.character(raw_values),
    value = values,
    transmission_order = order_offset + seq_along(raw_values)
  )
}

#' @keywords internal
#' @noRd
nesdis_numeric_value <- function(value) {
  numeric_value <- suppressWarnings(as.numeric(value))
  if (!is.na(numeric_value)) {
    return(numeric_value)
  }
  suppressWarnings(as.numeric(gsub("[[:alpha:]]+$", "", value)))
}

#' @keywords internal
#' @noRd
nesdis_apply_mappings <- function(parsed, mappings) {
  if (nrow(parsed) == 0L || nrow(mappings) == 0L) {
    return(nesdis_empty_mapped_data())
  }
  parsed <- data.table::copy(data.table::as.data.table(parsed))
  mappings <- data.table::copy(data.table::as.data.table(mappings))
  mapping_settings <- lapply(
    mappings$mapping_config,
    nesdis_mapping_settings
  )
  mappings[,
    `:=`(
      round_digits = vapply(
        mapping_settings,
        `[[`,
        numeric(1),
        "round_digits"
      ),
      difference_seconds = vapply(
        mapping_settings,
        `[[`,
        numeric(1),
        "difference_seconds"
      ),
      negative_difference_value = vapply(
        mapping_settings,
        `[[`,
        numeric(1),
        "negative_difference_value"
      )
    )
  ]
  mapped <- merge(
    parsed,
    mappings,
    by = "source_field",
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(mapped) == 0L) {
    return(nesdis_empty_mapped_data())
  }

  mapped[,
    is_missing_source := vapply(
      seq_len(.N),
      function(i) {
        missing_values <- nesdis_parse_json_array(mapped$missing_values[[i]])
        if (length(missing_values) == 0L) {
          return(FALSE)
        }
        raw <- mapped$raw_value[[i]]
        numeric_raw <- suppressWarnings(as.numeric(raw))
        raw %in%
          as.character(missing_values) ||
          (!is.na(numeric_raw) &&
            numeric_raw %in% suppressWarnings(as.numeric(missing_values)))
      },
      logical(1)
    )
  ]
  mapped[is_missing_source == TRUE, value := NA_real_]
  mapped[,
    value := value * as.numeric(value_multiplier) + as.numeric(value_offset)
  ]
  data.table::setorder(mapped, transmission_mapping_id, datetime)
  mapped[,
    `:=`(
      prior_datetime = data.table::shift(datetime),
      prior_value = data.table::shift(value)
    ),
    by = transmission_mapping_id
  ]
  mapped[
    !is.na(difference_seconds),
    elapsed_seconds := as.numeric(
      difftime(datetime, prior_datetime, units = "secs")
    )
  ]
  mapped[
    !is.na(difference_seconds),
    value := fifelse(
      !is.na(prior_value) & elapsed_seconds == difference_seconds,
      value - prior_value,
      NA_real_
    )
  ]
  mapped[
    !is.na(difference_seconds) & value < 0,
    value := negative_difference_value
  ]
  mapped[,
    c("prior_datetime", "prior_value", "elapsed_seconds") := NULL
  ]
  mapped[
    !is.na(round_digits),
    value := round(value, digits = as.integer(round_digits[[1L]])),
    by = round_digits
  ]
  mapped <- mapped[!is.na(datetime) & !is.na(value)]
  if (nrow(mapped) == 0L) {
    return(nesdis_empty_mapped_data())
  }

  mapped[, transmission_route_id := as.integer(transmission_route_id)]
  mapped[, timeseries_id := as.integer(timeseries_id)]
  data.table::setorder(mapped, timeseries_id, datetime)
  mapped <- mapped[, .SD[.N], by = .(timeseries_id, datetime)]
  mapped[, .(
    transmission_route_id,
    transmission_mapping_id,
    source_field,
    timeseries_id,
    datetime,
    raw_value,
    value
  )]
}

#' @keywords internal
#' @noRd
nesdis_mapping_settings <- function(value) {
  config <- nesdis_parse_json_object(value)
  round_digits <- suppressWarnings(as.numeric(
    config$round_digits %||% NA_real_
  ))
  if (
    length(round_digits) != 1L ||
      (!is.na(round_digits) &&
        (round_digits < 0 ||
          round_digits != as.integer(round_digits) ||
          round_digits > 15))
  ) {
    stop(
      "downloadNESDIS: mapping_config.round_digits must be a whole ",
      "number from 0 through 15."
    )
  }

  difference_seconds <- suppressWarnings(as.numeric(
    config$difference_seconds %||% NA_real_
  ))
  if (
    length(difference_seconds) != 1L ||
      (!is.na(difference_seconds) &&
        (!is.finite(difference_seconds) || difference_seconds <= 0))
  ) {
    stop(
      "downloadNESDIS: mapping_config.difference_seconds must be a positive ",
      "number."
    )
  }

  negative_difference_value <- suppressWarnings(as.numeric(
    config$negative_difference_value %||% NA_real_
  ))
  if (
    length(negative_difference_value) != 1L ||
      (!is.na(negative_difference_value) &&
        !is.finite(negative_difference_value))
  ) {
    stop(
      "downloadNESDIS: mapping_config.negative_difference_value must be a ",
      "finite number."
    )
  }

  list(
    round_digits = round_digits,
    difference_seconds = difference_seconds,
    negative_difference_value = negative_difference_value
  )
}

#' @keywords internal
#' @noRd
nesdis_parse_json_array <- function(x) {
  if (is.list(x) && !inherits(x, "pq_json")) {
    return(unlist(x, use.names = FALSE))
  }
  if (length(x) == 0L || is.na(x) || !nzchar(x)) {
    return(character())
  }
  parsed <- jsonlite::fromJSON(as.character(x), simplifyVector = TRUE)
  if (is.null(parsed)) {
    return(character())
  }
  unlist(parsed, use.names = FALSE)
}

#' @keywords internal
#' @noRd
nesdis_empty_mapped_data <- function() {
  data.table::data.table(
    transmission_route_id = integer(),
    transmission_mapping_id = integer(),
    source_field = character(),
    timeseries_id = integer(),
    datetime = as.POSIXct(character(), tz = "UTC"),
    raw_value = character(),
    value = numeric()
  )
}

#' @keywords internal
#' @noRd
nesdis_write_route <- function(
  con,
  route,
  data,
  write,
  overwrite,
  source_server,
  payload_bytes,
  transmissions_received,
  payload_reference,
  source_metadata
) {
  measurements_parsed <- nrow(data)
  last_message_datetime <- if (measurements_parsed) {
    max(data$datetime)
  } else {
    as.POSIXct(NA, tz = "UTC")
  }
  status <- if (measurements_parsed) "success" else "no_data"

  if (!write) {
    return(list(
      summary = nesdis_summary_row(
        route,
        status,
        source_server,
        payload_bytes,
        transmissions_received,
        measurements_parsed,
        0L,
        NA_character_
      )
    ))
  }

  started_transaction <- dbTransBegin(con)
  savepoint_name <- "download_nesdis_route"
  if (!started_transaction) {
    DBI::dbExecute(con, paste("SAVEPOINT", savepoint_name))
  }

  tryCatch(
    {
      measurements_inserted <- 0L
      if (measurements_parsed) {
        for (target_timeseries_id in unique(data$timeseries_id)) {
          incoming <- data[timeseries_id == target_timeseries_id]
          existing <- if (overwrite == "no") {
            DBI::dbGetQuery(
              con,
              "SELECT datetime
               FROM continuous.measurements_continuous
               WHERE timeseries_id = $1
                 AND datetime BETWEEN $2 AND $3",
              params = list(
                target_timeseries_id,
                min(incoming$datetime),
                max(incoming$datetime)
              )
            )$datetime
          } else {
            as.POSIXct(character(), tz = "UTC")
          }
          if (length(existing)) {
            incoming <- incoming[!datetime %in% existing]
          }
          if (nrow(incoming) == 0L) {
            next
          }

          addNewContinuous(
            tsid = target_timeseries_id,
            df = incoming[, .(datetime, value)],
            con = con,
            overwrite = overwrite
          )
          measurements_inserted <- measurements_inserted + nrow(incoming)
        }
      }

      nesdis_record_import_run(
        con = con,
        route = route,
        status = status,
        source_server = source_server,
        payload_bytes = payload_bytes,
        transmissions_received = transmissions_received,
        measurements_parsed = measurements_parsed,
        measurements_inserted = measurements_inserted,
        last_message_datetime = last_message_datetime,
        error_message = NA_character_,
        payload_reference = payload_reference,
        source_metadata = source_metadata
      )

      if (started_transaction) {
        DBI::dbExecute(con, "COMMIT")
      } else {
        DBI::dbExecute(con, paste("RELEASE SAVEPOINT", savepoint_name))
      }

      list(
        summary = nesdis_summary_row(
          route,
          status,
          source_server,
          payload_bytes,
          transmissions_received,
          measurements_parsed,
          measurements_inserted,
          NA_character_
        )
      )
    },
    error = function(e) {
      if (started_transaction) {
        try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
      } else {
        try(
          DBI::dbExecute(
            con,
            paste("ROLLBACK TO SAVEPOINT", savepoint_name)
          ),
          silent = TRUE
        )
        try(
          DBI::dbExecute(
            con,
            paste("RELEASE SAVEPOINT", savepoint_name)
          ),
          silent = TRUE
        )
      }

      try(
        nesdis_record_import_run(
          con = con,
          route = route,
          status = "failed",
          source_server = source_server,
          payload_bytes = payload_bytes,
          transmissions_received = transmissions_received,
          measurements_parsed = measurements_parsed,
          measurements_inserted = 0,
          last_message_datetime = last_message_datetime,
          error_message = conditionMessage(e),
          payload_reference = payload_reference,
          source_metadata = source_metadata
        ),
        silent = TRUE
      )

      list(
        summary = nesdis_summary_row(
          route,
          "failed",
          source_server,
          payload_bytes,
          transmissions_received,
          measurements_parsed,
          0L,
          conditionMessage(e)
        )
      )
    }
  )
}

#' @keywords internal
#' @noRd
nesdis_record_import_run <- function(
  con,
  route,
  status,
  source_server,
  payload_bytes,
  transmissions_received,
  measurements_parsed,
  measurements_inserted,
  last_message_datetime,
  error_message,
  payload_reference,
  source_metadata
) {
  transmission_record_import_run(
    con = con,
    transmission_route_id = route$transmission_route_id,
    query_since = route$query_since,
    query_until = route$query_until,
    importer = "downloadNESDIS",
    source_server = source_server,
    status = status,
    payload_bytes = payload_bytes,
    transmissions_received = transmissions_received,
    measurements_parsed = measurements_parsed,
    measurements_inserted = measurements_inserted,
    last_message_datetime = last_message_datetime,
    payload_reference = payload_reference,
    source_metadata = source_metadata,
    error_message = error_message
  )
}

#' @keywords internal
#' @noRd
nesdis_summary_row <- function(
  route,
  status,
  source_server,
  payload_bytes,
  transmissions_received,
  measurements_parsed,
  measurements_inserted,
  error_message
) {
  data.table::data.table(
    transmission_route_id = route$transmission_route_id,
    route_name = route$route_name,
    dcp_address = route$platform_identifier,
    message_format = route$message_format,
    query_since = route$query_since,
    query_until = route$query_until,
    status = status,
    source_server = source_server,
    payload_bytes = as.numeric(payload_bytes),
    transmissions_received = as.integer(transmissions_received),
    measurements_parsed = as.integer(measurements_parsed),
    measurements_inserted = as.integer(measurements_inserted),
    error_message = error_message
  )
}
