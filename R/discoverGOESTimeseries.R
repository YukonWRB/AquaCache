nesdis_discovery_arguments <- function() {
  list(
    sourceAdapterArgument(
      "window_days",
      "user",
      "Number of days of transmissions to examine.",
      label = "Lookback (days)",
      value_type = "integer",
      control = "select",
      default = 7L,
      choices = c(1L, 7L, 30L)
    ),
    sourceAdapterArgument(
      "live",
      "user",
      "Live LRGS requires OpenDCS on the server. The default uses archived messages.",
      label = "Query live LRGS",
      value_type = "logical",
      control = "checkbox",
      default = FALSE
    )
  )
}

discoverNESDIS <- function(location_id, con, options, credentials) {
  end <- nesdis_as_utc(options$end_datetime %||% Sys.time(), "end_datetime")
  days <- options$window_days %||% 7L
  if (
    !is.numeric(days) || length(days) != 1L || !is.finite(days) || days <= 0
  ) {
    stop("GOES window_days must be a positive number.")
  }
  start <- nesdis_as_utc(
    options$start_datetime %||% (end - days * 86400),
    "start_datetime"
  )
  if (start >= end) {
    stop("The discovery start must precede the end.")
  }
  live <- options$live %||% FALSE
  if (!is.logical(live) || length(live) != 1L || is.na(live)) {
    stop("The GOES live option must be TRUE or FALSE.")
  }
  routes <- nesdis_get_routes(
    con,
    NULL,
    end,
    start,
    location_id = location_id
  )
  if (!nrow(routes)) {
    return(list(discovery_check(
      "",
      "no_target",
      "No GOES route overlaps the checked window."
    )))
  }
  mappings <- dbGetQueryDT(
    con,
    "SELECT m.transmission_route_id, m.source_field, m.timeseries_id,
            m.enabled AND t.active AS active
     FROM continuous.transmission_timeseries_mappings m
     JOIN continuous.timeseries t USING (timeseries_id)
     WHERE m.transmission_route_id = ANY($1::integer[])",
    params = list(paste0(
      "{",
      paste(routes$transmission_route_id, collapse = ","),
      "}"
    ))
  )
  # Read a setup's archive once even when several route versions overlap.
  archive <- new.env(parent = emptyenv())
  now <- Sys.time()
  lapply(seq_len(nrow(routes)), function(i) {
    route <- routes[i]
    route_id <- route$transmission_route_id[[1L]]
    setup <- route$transmission_setup_id[[1L]]
    platform <- route$platform_identifier[[1L]]
    target <- sprintf("%s / %s (#%s)", platform, route$route_name, route_id)
    tryCatch(
      {
        since <- max(start, route$start_datetime_setup)
        route_end <- route$end_datetime_setup[[1L]]
        until <- min(end, route_end, na.rm = TRUE)
        config <- nesdis_parse_json_object(route$route_config[[1L]])
        if (live) {
          response <- nesdis_fetch_cached(
            dcp_address = platform,
            since = since,
            until = until,
            client_path = NULL,
            username = credentials$username %||% Sys.getenv("NESDIS_LRGS_USER"),
            password = credentials$password %||%
              Sys.getenv("NESDIS_LRGS_PASSWORD"),
            servers = config$lrgs_servers %||% nesdis_default_servers(),
            port = config$lrgs_port %||% 16003,
            timezone_offset = config$lrgs_timezone_offset_hours %||% -8,
            timeout_seconds = min(config$timeout_seconds %||% 60, 60)
          )
          payloads <- nesdis_split_stored_payloads(
            response$message %||% "",
            platform
          )
          if (nzchar(response$message %||% "") && !nrow(payloads)) {
            stop("LRGS messages did not contain valid transmission headers.")
          }
          evidence <- "Live GOES messages"
        } else {
          key <- as.character(setup)
          if (is.null(archive[[key]])) {
            archive[[key]] <- transmission_fetch_payloads(
              con,
              setup,
              start,
              end
            )
          }
          payloads <- archive[[key]]
          evidence <- "Archived GOES messages"
        }
        payloads <- payloads[
          transmission_datetime >= since &
            transmission_datetime <= until &
            (is.na(route_end) | transmission_datetime < route_end)
        ]
        if (!nrow(payloads)) {
          return(discovery_check(
            target,
            "empty",
            paste(
              evidence,
              "contained no transmissions for this route in the checked window."
            )
          ))
        }
        parsed <- nesdis_parse_dispatch(
          paste(payloads$payload_text, collapse = "\n"),
          platform,
          route$message_format[[1L]],
          route_config = config
        )
        if (!nrow(parsed)) {
          return(discovery_check(
            target,
            "empty",
            "Transmissions contained no decoded fields. Check the route's message format and field definitions."
          ))
        }
        fields <- parsed[,
          .(
            first_seen = min(datetime),
            last_seen = max(datetime),
            observation_count = sum(is.finite(value))
          ),
          by = source_field
        ]
        fields <- merge(
          fields,
          mappings[transmission_route_id == route_id],
          by = "source_field",
          all.x = TRUE,
          sort = FALSE
        )
        current <- route$start_datetime_setup <= now &&
          (is.na(route_end) || route_end > now)
        fields[, `:=`(
          station = platform,
          details = sprintf("%s (#%s)", route$route_name, route_id),
          series_key = paste(route_id, source_field, sep = ":"),
          label = source_field,
          evidence = evidence,
          status = data.table::fcase(
            !is.na(timeseries_id) & active %in% TRUE , "registered"   ,
            !is.na(timeseries_id)                    , "inactive"     ,
            rep(!current, .N)                        , "historical"   ,
            observation_count == 0L                  , "needs_review" ,
            default = "available"
          ),
          source_fx_args = rep(
            list(list(transmission_route_id = route_id)),
            .N
          ),
          form_values = lapply(source_field, function(field) {
            list(transmission_route_id = route_id, source_field = field)
          })
        )]
        fields[, c("transmission_route_id", "source_field", "active") := NULL]
        discovery_check(
          target,
          "ok",
          sprintf(
            "Decoded %s field(s) from %s transmission(s).",
            nrow(fields),
            nrow(payloads)
          ),
          fields
        )
      },
      error = function(e) discovery_check(target, "error", conditionMessage(e))
    )
  })
}
