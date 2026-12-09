wsc_discovery_arguments <- function() {
  list(
    discovery_station_argument(
      "Use the seven-character Water Survey of Canada station number. Leave blank to use linked stations or a matching AquaCache location code."
    ),
    sourceAdapterArgument(
      "window_days",
      "user",
      "Look back for numeric Water Office observations. A local HYDAT copy also supplies historical daily-mean coverage.",
      label = "Lookback (days)",
      value_type = "integer",
      control = "select",
      default = 7L,
      choices = c(1L, 7L, 30L)
    )
  )
}

wsc_discovery_observations <- function(station, codes, start, end) {
  response <- httr2::request(
    "https://wateroffice.ec.gc.ca/services/real_time_data/csv/inline"
  ) |>
    httr2::req_url_query(
      `stations[]` = station,
      `parameters[]` = codes,
      start_date = format(start, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      end_date = format(end, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      .multi = "explode"
    ) |>
    httr2::req_timeout(25) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  if (!nzchar(trimws(response))) {
    return(data.table::data.table())
  }
  if (!grepl("^\ufeff?\\s*ID,Date,Parameter/", response)) {
    stop("Water Office did not return its observations CSV.")
  }
  # Select by position after validating the fixed CSV prefix. This avoids
  # differences in the encoding of the bilingual parameter heading.
  data <- data.table::fread(
    text = response,
    select = c(2L, 3L, 4L),
    colClasses = list(character = c(2L, 3L)),
    showProgress = FALSE
  )
  data.table::setnames(data, c("datetime", "parameter", "value"))
  data[, `:=`(
    datetime = eccc_as_utc(datetime),
    parameter = as.character(parameter),
    value = suppressWarnings(as.numeric(value))
  )]
  data[
    is.finite(value) & !is.na(datetime),
    .(
      first_seen = min(datetime),
      last_seen = max(datetime),
      observation_count = .N
    ),
    by = parameter
  ]
}

wsc_discovery_hydat <- function(station) {
  files <- tidyhydat::hy_downloaded_db()
  if (!length(files) || !any(file.exists(files))) {
    return(data.table::data.table())
  }
  coverage <- suppressMessages(tidyhydat::hy_stn_data_range(
    station_number = station
  ))
  coverage <- data.table::as.data.table(coverage)[
    DATA_TYPE %in% c("H", "Q") & !is.na(Year_from) & !is.na(Year_to)
  ]
  coverage[, .(
    parameter = ifelse(DATA_TYPE == "H", "46", "47"),
    history = sprintf("HYDAT daily means %s-%s", Year_from, Year_to)
  )]
}

discoverWSC <- function(location_id, con, options, credentials) {
  assignments <- discovery_station_assignments(con, location_id, "downloadWSC")
  stations <- toupper(discovery_station_ids(
    options$station,
    assignments$station
  ))
  if (!length(stations) && is.null(options$station)) {
    code <- toupper(discovery_location_code(con, location_id))
    stations <- code[grepl("^[0-9]{2}[A-Z]{2}[0-9]{3}$", code)]
  }
  if (!length(stations)) {
    return(discovery_no_station())
  }
  assignments[, `:=`(
    station = toupper(trimws(station)),
    parameter = sub("^0+(?=[0-9])", "", parameter, perl = TRUE)
  )]
  parameters <- data.table::as.data.table(tidyhydat::param_id)[, .(
    parameter = as.character(Parameter),
    label = Name_En,
    unit = Unit
  )]
  days <- options$window_days %||% 7L
  if (
    !is.numeric(days) ||
      length(days) != 1L ||
      !is.finite(days) ||
      days < 1 ||
      days > 30
  ) {
    stop("Water Office lookback must be between 1 and 30 days.")
  }
  end <- Sys.time()
  unlist(
    lapply(stations, function(station) {
      if (!grepl("^[0-9]{2}[A-Z]{2}[0-9]{3}$", station)) {
        return(list(discovery_check(
          station,
          "error",
          "Enter a valid Water Survey of Canada station number."
        )))
      }
      observed <- tryCatch(
        wsc_discovery_observations(
          station,
          parameters$parameter,
          end - days * 86400,
          end
        ),
        error = identity
      )
      coverage <- tryCatch(wsc_discovery_hydat(station), error = identity)
      checks <- list()
      if (inherits(observed, "error")) {
        checks <- c(
          checks,
          list(discovery_check(
            station,
            "error",
            "Could not read recent Water Office observations."
          ))
        )
        observed <- data.table::data.table()
      }
      if (inherits(coverage, "error")) {
        checks <- c(
          checks,
          list(discovery_check(
            station,
            "error",
            "Could not read local HYDAT coverage."
          ))
        )
        coverage <- data.table::data.table()
      }
      if (!nrow(observed) && !nrow(coverage)) {
        if (length(checks)) {
          return(checks)
        }
        return(list(discovery_check(
          station,
          "empty",
          "No numeric Water Office observations in the checked window or coverage in the local HYDAT catalogue."
        )))
      }
      if (!nrow(observed)) {
        observed <- data.table::data.table(
          parameter = character(),
          observation_count = integer()
        )
      }
      if (!nrow(coverage)) {
        coverage <- data.table::data.table(
          parameter = character(),
          history = character()
        )
      }
      rows <- merge(
        observed,
        unique(coverage, by = "parameter"),
        by = "parameter",
        all = TRUE
      )
      rows <- merge(rows, parameters, by = "parameter", all.x = TRUE)
      rows[, `:=`(
        station = station,
        series_key = paste(station, parameter, sep = ":"),
        details = ifelse(
          is.na(history),
          parameter,
          paste(parameter, history, sep = " | ")
        ),
        evidence = ifelse(
          is.na(observation_count),
          "HYDAT daily means",
          ifelse(
            is.na(history),
            "Water Office observations",
            "Water Office observations and HYDAT daily means"
          )
        ),
        status = "available",
        source_fx_args = lapply(parameter, function(parameter) {
          list(location = station, parameter = parameter)
        })
      )]
      target_station <- station
      linked <- assignments[station == target_station]
      rows <- discovery_match_assignments(
        rows,
        linked,
        rows$parameter,
        linked$parameter
      )
      rows[, c("history", "parameter") := NULL]
      c(
        checks,
        list(discovery_check(
          station,
          "ok",
          sprintf(
            "Found %s candidate(s) in Water Office observations or the local HYDAT catalogue.",
            nrow(rows)
          ),
          rows
        ))
      )
    }),
    recursive = FALSE
  )
}
