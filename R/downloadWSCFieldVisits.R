# WSC field visits and rating curves from the wateroffice "real-time data" login area.
#
# The pages under https://wateroffice.ec.gc.ca/rating_curve/ need the WSC partner login
# (a form POST to /login_e.html that sets a session cookie). Credentials are read from
# the environment variables WS_USRNM / WS_PWD (e.g. in ~/.Renviron), never stored here.
#
# Scraping:    wscSession(), downloadWSCFieldVisits(), downloadWSCRatingCurves(),
#              downloadWSCFieldVisitsProvince()
# AquaCache:   wscFieldVisitsToAC(), wscCrossSectionsToAC(), wscRatingCurvesToAC(),
#              wscACSchemaCheck()
#              (read-only: they look up ids and shape data)
#              wscWriteToAC() writes field visits, samples/results, cross sections
#              and rating curves

.wsc_base <- "https://wateroffice.ec.gc.ca"

# Hours behind UTC for the zone label WSC puts in the "Date ( PST )" header.
.wsc_tz_offsets <- c(
  PST = 8, MST = 7, CST = 6, EST = 5, AST = 4, NST = 3.5
)

.wsc_request <- function(session, path) {
  httr2::request(paste0(.wsc_base, path)) |>
    httr2::req_cookie_preserve(session$cookies) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_user_agent("AquaCache")
}

.wsc_get <- function(session, path, query = list()) {
  resp <- .wsc_request(session, path) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_perform()
  if (grepl("/login_e\\.html", httr2::resp_url(resp))) {
    stop("WSC session is not logged in (redirected to the login page).")
  }
  if (httr2::resp_is_error(resp)) {
    stop("WSC request to ", path, " failed with HTTP ", httr2::resp_status(resp), ".")
  }
  resp
}


#' Log in to the WSC wateroffice partner area
#'
#' @description
#' Opens a session on wateroffice.ec.gc.ca with the WSC real-time data partner
#' login. The session (a cookie file) is passed to the other `downloadWSC*`
#' field-visit and rating-curve functions.
#'
#' @param username,password WSC partner credentials. Default to the environment
#'   variables `WS_USRNM` and `WS_PWD` (for example set in `~/.Renviron`).
#'
#' @return A list of class `wsc_session` holding the cookie file path.
#' @export
wscSession <- function(
  username = Sys.getenv("WS_USRNM"),
  password = Sys.getenv("WS_PWD")
) {
  if (!nzchar(username) || !nzchar(password)) {
    stop("WSC credentials missing: set WS_USRNM and WS_PWD (e.g. in ~/.Renviron).")
  }
  session <- structure(list(cookies = tempfile(fileext = ".cookies")), class = "wsc_session")
  .wsc_request(session, "/login_e.html") |> httr2::req_perform()
  resp <- .wsc_request(session, "/login_e.html") |>
    httr2::req_body_form(username = username, password = password) |>
    httr2::req_perform()
  if (grepl('name="password"', httr2::resp_body_string(resp), fixed = TRUE)) {
    stop("WSC login failed: check WS_USRNM / WS_PWD.")
  }
  session
}


# A number from WSC's details text, e.g. "width = 76.5 ( m ) area = 76.5 ( m 2 )
# velocity = 0.831 ( m/s )" -> .wsc_detail(x, "area") = 76.5.
.wsc_detail <- function(x, name) {
  m <- regmatches(x, regexec(paste0("\\b", name, "\\s*=\\s*([-+0-9.eE]+)"), x, ignore.case = TRUE))
  suppressWarnings(as.numeric(vapply(m, function(v) if (length(v) == 2) v[2] else NA_character_, "")))
}

# Every <table> on a page as a character data.frame (header from <th>, body from <td>).
.wsc_html_tables <- function(html) {
  doc <- xml2::read_html(html)
  lapply(rvest::html_elements(doc, "table"), function(tbl) {
    rows <- rvest::html_elements(tbl, "tr")
    cells <- lapply(rows, function(r) {
      rvest::html_text2(rvest::html_elements(r, "td"))
    })
    cells <- cells[lengths(cells) > 0]
    if (!length(cells)) {
      return(NULL)
    }
    ncol <- max(lengths(cells))
    m <- do.call(rbind, lapply(cells, function(x) c(x, rep("", ncol - length(x)))))
    head_cells <- rvest::html_text2(rvest::html_elements(tbl, "thead th"))
    if (!length(head_cells)) {
      head_cells <- rvest::html_text2(rvest::html_elements(tbl, "th"))
    }
    names <- if (length(head_cells) >= ncol) {
      utils::tail(head_cells, ncol)
    } else {
      paste0("col", seq_len(ncol))
    }
    df <- as.data.frame(m, stringsAsFactors = FALSE)
    names(df) <- trimws(gsub("\\s+", " ", names))
    df
  }) |>
    Filter(f = Negate(is.null))
}

.wsc_num <- function(x) {
  suppressWarnings(as.numeric(gsub("[^0-9eE.+-]", "", x)))
}


#' Download WSC field visits (discharge measurements) for stations
#'
#' @description
#' Scrapes the wateroffice field-visit page
#' (`/rating_curve/field_visit_e.html?stn=...`). The page only lists recent
#' visits (about the last year); use [downloadWSCRatingCurves()] for the
#' measurements that support each historical rating curve.
#'
#' Each WSC visit usually appears as two rows: one with the measured discharge
#' and one water-level-only row (the gauge reading taken around the
#' measurement).
#'
#' @param stations Character vector of WSC station numbers, e.g. "09AC001".
#' @param session A [wscSession()]; created if `NULL`.
#'
#' @return A data.frame with columns `station`, `datetime` (POSIXct, UTC),
#'   `water_level_m`, `discharge_m3s`, `deviation_pct`, `curve_number`,
#'   `approval`, `width_m`, `area_m2`, `velocity_ms` (parsed from `details`),
#'   `details`, `control_remarks`, `activity_remarks`.
#' @export
downloadWSCFieldVisits <- function(stations, session = NULL) {
  if (is.null(session)) {
    session <- wscSession()
  }
  out <- lapply(stations, function(stn) {
    resp <- .wsc_get(session, "/rating_curve/field_visit_e.html", list(stn = stn))
    tables <- .wsc_html_tables(httr2::resp_body_string(resp))
    if (!length(tables)) {
      return(NULL)
    }
    df <- tables[[which.max(vapply(tables, nrow, integer(1)))]]
    nm <- names(df)
    col <- function(pattern) {
      i <- grep(pattern, nm, ignore.case = TRUE)[1]
      if (is.na(i)) rep(NA_character_, nrow(df)) else df[[i]]
    }
    date_name <- grep("^Date", nm, value = TRUE)[1]
    zone <- regmatches(date_name, regexpr("[A-Z]{3}", date_name))
    offset <- if (length(zone) && zone %in% names(.wsc_tz_offsets)) {
      .wsc_tz_offsets[[zone]]
    } else {
      warning("Unknown time zone in '", date_name, "' for ", stn, "; assuming UTC-8.")
      8
    }
    data.frame(
      station = stn,
      datetime = as.POSIXct(col("^Date"), tz = "UTC") + offset * 3600,
      water_level_m = .wsc_num(col("Water Level")),
      discharge_m3s = .wsc_num(col("Discharge")),
      deviation_pct = .wsc_num(col("Deviation")),
      curve_number = col("Curve"),
      approval = col("Approval"),
      width_m = .wsc_detail(col("Details"), "width"),
      area_m2 = .wsc_detail(col("Details"), "area"),
      velocity_ms = .wsc_detail(col("Details"), "velocity"),
      details = col("Details"),
      control_remarks = col("Control"),
      activity_remarks = col("Activity"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}


#' Download the WSC field-visit file for a province or territory
#'
#' @description
#' The wateroffice bulk field-visit download. The site only allows the last two
#' years and whole provinces/territories.
#'
#' @param province Two-letter code, e.g. "YT".
#' @param start_date,end_date Dates; default to the last two years.
#' @param session A [wscSession()]; created if `NULL`.
#'
#' @return The downloaded table as a data.frame (parsed with
#'   [data.table::fread()]).
#' @export
downloadWSCFieldVisitsProvince <- function(
  province = "YT",
  start_date = Sys.Date() - 730,
  end_date = Sys.Date(),
  session = NULL
) {
  if (is.null(session)) {
    session <- wscSession()
  }
  resp <- .wsc_get(
    session,
    "/rating_curve/field_visit_download_singular_e.html",
    list(
      start_date = format(as.Date(start_date)),
      end_date = format(as.Date(end_date)),
      province = province,
      download_province = "Download"
    )
  )
  as.data.frame(data.table::fread(text = httr2::resp_body_string(resp)))
}


#' List the rating curves WSC publishes for a station
#'
#' @param station WSC station number.
#' @param session A [wscSession()].
#' @return data.frame with `station`, `curve` (table number), `valid_from`,
#'   `valid_to` (POSIXct, as given by WSC) and the original `label`.
#' @export
wscRatingCurveList <- function(station, session) {
  resp <- .wsc_get(
    session,
    "/rating_curve/index_e.html",
    list(stn = station, data_type = "rating_curve")
  )
  opts <- rvest::html_elements(
    xml2::read_html(httr2::resp_body_string(resp)),
    "select#table-number option"
  )
  if (!length(opts)) {
    return(data.frame())
  }
  label <- rvest::html_text2(opts)
  dates <- regmatches(label, gregexpr("\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}", label))
  to_time <- function(i) {
    x <- vapply(dates, function(d) if (length(d) >= i) d[i] else NA_character_, "")
    x[grepl("^9999", x)] <- NA # open-ended current curve
    as.POSIXct(x, tz = "UTC")
  }
  data.frame(
    station = station,
    curve = rvest::html_attr(opts, "value"),
    valid_from = to_time(1),
    valid_to = to_time(2),
    label = label,
    stringsAsFactors = FALSE
  )
}


# Rating table (stage -> discharge) of one curve from the page's Table mode. Handles
# both a plain two-column table and the expanded layout with one column per
# hundredth of a metre (headers 0.00 ... 0.09).
.wsc_rating_points <- function(session, station, curve) {
  resp <- .wsc_get(
    session,
    "/rating_curve/index_e.html",
    list(mode = "Table", stn = station, table_number = curve, shifted = "false")
  )
  tables <- .wsc_html_tables(httr2::resp_body_string(resp))
  if (!length(tables)) {
    return(data.frame(input_value = numeric(), output_value = numeric()))
  }
  df <- tables[[which.max(vapply(tables, nrow, integer(1)))]]
  increments <- .wsc_num(names(df)[-1])
  if (ncol(df) > 3 && all(!is.na(increments))) {
    stage <- .wsc_num(df[[1]])
    pts <- do.call(rbind, lapply(seq_along(increments), function(j) {
      data.frame(input_value = stage + increments[j], output_value = .wsc_num(df[[j + 1]]))
    }))
  } else {
    # Columns by name: stage (level / gauge height) is the input, discharge the output.
    q_col <- grep("discharge|m\u00b3/s|m3/s", names(df), ignore.case = TRUE)[1]
    h_col <- grep("level|stage|gauge|height", names(df), ignore.case = TRUE)[1]
    if (is.na(q_col) || is.na(h_col)) {
      stop(
        "Rating table for ", station, " curve ", curve, " has unrecognised columns: ",
        paste(names(df), collapse = ", ")
      )
    }
    pts <- data.frame(input_value = .wsc_num(df[[h_col]]), output_value = .wsc_num(df[[q_col]]))
  }
  pts <- pts[!is.na(pts$input_value) & !is.na(pts$output_value), ]
  pts[order(pts$input_value), , drop = FALSE]
}


#' Download WSC rating curves and their supporting measurements
#'
#' @description
#' For every rating curve WSC lists for a station, fetches the rating table
#' (Table mode of `/rating_curve/index_e.html`) and the data behind the
#' rating-curve graph (`/services/rating_curve_graph/json/inline`), which also
#' carries the field measurements used to develop or check that curve.
#'
#' The graph JSON holds one element per curve number (`[discharge, stage]`
#' pairs), `measurements` (`[discharge, stage]` per field measurement) with
#' `measurementDates`, and `minMax` / `minMaxDates`.
#'
#' @param stations Character vector of WSC station numbers.
#' @param session A [wscSession()]; created if `NULL`.
#' @param utc_offset_hours Hours WSC's measurement times are behind UTC (the
#'   pages label them PST, i.e. 8).
#'
#' @return A list with `curves` (one row per station and curve, see
#'   [wscRatingCurveList()]; dates in WSC local standard time), `points` (`station`, `curve`, `input_value` =
#'   water level in m, `output_value` = discharge in m3/s; from the rating
#'   table, else from the graph curve), `measurements` (`station`, `curve`,
#'   `datetime` in UTC, `discharge_m3s`, `stage_m`) and `graph` (the parsed
#'   JSON per curve, named `"<station>_<curve>"`) and `utc_offset_hours`.
#' @export
downloadWSCRatingCurves <- function(stations, session = NULL, utc_offset_hours = 8) {
  if (is.null(session)) {
    session <- wscSession()
  }
  curves <- list()
  points <- list()
  measurements <- list()
  graph <- list()
  for (stn in stations) {
    cl <- wscRatingCurveList(stn, session)
    curves[[stn]] <- cl
    for (curve in cl$curve) {
      key <- paste0(stn, "_", curve)
      cookies <- if (file.exists(session$cookies)) readLines(session$cookies, warn = FALSE) else character()
      token_line <- grep("\ttoken\t", cookies, value = TRUE)
      token <- if (length(token_line)) utils::tail(strsplit(token_line[1], "\t")[[1]], 1) else ""
      resp <- .wsc_get(
        session,
        "/services/rating_curve_graph/json/inline",
        list(
          station = stn, curve = curve, shifted = "false",
          five_recent = "false", param_code = "false", token = token
        )
      )
      g <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE)
      graph[[key]] <- g

      # Points from the graph curve ([discharge, stage] pairs, as the site's own
      # chart code labels them); the Table page is the fallback.
      xy <- .wsc_pairs(g[[curve]])
      if (nrow(xy)) {
        p <- data.frame(input_value = xy[, 2], output_value = xy[, 1])
        p <- p[!is.na(p$input_value) & !is.na(p$output_value), ]
        p <- p[order(p$input_value), , drop = FALSE]
      } else {
        p <- .wsc_rating_points(session, stn, curve)
      }
      if (nrow(p)) {
        points[[key]] <- cbind(station = stn, curve = curve, p)
      }

      xy <- .wsc_pairs(g$measurements)
      if (nrow(xy)) {
        measurements[[key]] <- data.frame(
          station = stn,
          curve = curve,
          datetime = .wsc_time(g$measurementDates, utc_offset_hours)[seq_len(nrow(xy))],
          discharge_m3s = xy[, 1],
          stage_m = xy[, 2],
          stringsAsFactors = FALSE
        )
      }
    }
  }
  list(
    curves = do.call(rbind, curves),
    points = do.call(rbind, points),
    measurements = do.call(rbind, measurements),
    graph = graph,
    utc_offset_hours = utc_offset_hours
  )
}

# [x, y] pairs from the graph JSON (a matrix, data.frame or list) as a numeric matrix.
.wsc_pairs <- function(x) {
  if (is.null(x) || !length(x)) {
    return(matrix(numeric(), 0, 2))
  }
  if (is.list(x) && !is.data.frame(x)) {
    x <- do.call(rbind, lapply(x, function(v) as.numeric(unlist(v))[1:2]))
  }
  x <- as.matrix(x)
  storage.mode(x) <- "numeric"
  x[, 1:2, drop = FALSE]
}

# WSC local-standard-time strings to POSIXct UTC.
.wsc_time <- function(x, utc_offset_hours) {
  x <- unlist(x)
  if (is.null(x)) {
    return(as.POSIXct(character(), tz = "UTC"))
  }
  t <- as.POSIXct(
    sub("^(\\S+ \\S+).*", "\\1", trimws(x)), tz = "UTC",
    tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d"),
    optional = TRUE
  )
  t + utc_offset_hours * 3600
}


# ---- AquaCache mapping (read-only) -------------------------------------------------

# location_id of each WSC station from public.locations: the station number matched
# on location_code, then alias (as YGwater's flow-statistics functions do), then a
# location with a downloadWSC source adapter for that station (as update_hydat() does).
.ac_wsc_locations <- function(con, stations) {
  DBI::dbGetQuery(
    con,
    "SELECT DISTINCT ON (s.station) s.station, m.location_id
     FROM unnest($1::text[]) AS s(station)
     JOIN (
       SELECT l.location_code AS station, l.location_id, 1 AS rank FROM public.locations l
       UNION ALL
       SELECT l.alias, l.location_id, 2 FROM public.locations l
       UNION ALL
       SELECT tsa.source_fx_args->>'location', t.location_id, 3
       FROM continuous.timeseries_source_adapters tsa
       JOIN continuous.timeseries t USING (timeseries_id)
       WHERE tsa.source_fx = 'downloadWSC'
     ) m ON m.station = s.station
     ORDER BY s.station, m.rank, m.location_id",
    params = list(.pg_text_array(stations))
  )
}

# One Postgres text[] literal, so RPostgres binds a single parameter instead of
# running the query once per element.
.pg_text_array <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  paste0("{", paste0("\"", x, "\"", collapse = ","), "}")
}

.ac_lookup <- function(con, sql, ...) {
  params <- list(...)
  x <- if (length(params)) {
    DBI::dbGetQuery(con, sql, params = params)
  } else {
    DBI::dbGetQuery(con, sql)
  }
  if (nrow(x)) x[[1]][1] else NA_integer_
}


#' Check the AquaCache tables the WSC field-visit/rating-curve import targets
#'
#' @description
#' Read-only. Lists the columns of the target tables and the lookup ids the
#' mapping functions rely on, so mismatches show up before anything is written.
#'
#' @param con A read-only connection to AquaCache.
#' @return A list with `columns` (from information_schema) and `lookups`.
#' @export
wscACSchemaCheck <- function(con) {
  tables <- c(
    "field.field_visits", "discrete.samples", "discrete.results",
    "discrete.cross_sections",
    "continuous.rating_curves", "continuous.rating_curve_points",
    "continuous.rating_curve_shifts"
  )
  columns <- DBI::dbGetQuery(
    con,
    "SELECT table_schema || '.' || table_name AS table_name, column_name,
            data_type, is_nullable, column_default
     FROM information_schema.columns
     WHERE table_schema || '.' || table_name = ANY($1::text[])
     ORDER BY table_schema, table_name, ordinal_position",
    params = list(.pg_text_array(tables))
  )
  missing <- setdiff(tables, columns$table_name)
  if (length(missing)) {
    warning("Not visible with this connection: ", paste(missing, collapse = ", "))
  }
  list(columns = columns, lookups = .wsc_ac_ids(con))
}

.wsc_ac_ids <- function(con) {
  list(
    flow = .ac_lookup(con, "SELECT parameter_id FROM public.parameters WHERE param_name = $1", "water flow"),
    level = .ac_lookup(con, "SELECT parameter_id FROM public.parameters WHERE param_name = $1", "water level"),
    media = .ac_lookup(
      con,
      "SELECT media_id FROM public.media_types WHERE lower(btrim(media_type)) IN ('surface water', 'freshwater (surface)') LIMIT 1"
    ),
    wsc = .ac_lookup(con, "SELECT organization_id FROM public.organizations WHERE name = $1", "Water Survey of Canada"),
    approved = .ac_lookup(con, "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = $1", "A"),
    provisional = .ac_lookup(con, "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = $1", "N")
  )
}

# Visit key for each WSC row: a visit is a discharge measurement plus the
# water-level rows within 2 h of it. The key is "<station>|<UTC start of visit>",
# so it is the same whichever function computes it.
.wsc_visit_keys <- function(visits) {
  o <- order(visits$station, visits$datetime)
  st <- visits$station[o]
  dt <- visits$datetime[o]
  new_visit <- c(TRUE, st[-1] != st[-length(st)] |
    as.numeric(difftime(dt[-1], dt[-length(dt)], units = "hours")) > 2)
  start <- dt[new_visit][cumsum(new_visit)]
  key <- character(length(o))
  key[o] <- paste0(st, "|", format(start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  key
}

.wsc_external_id <- function(station, datetime) {
  if (!length(station)) {
    return(character()) # paste0() would return one string for empty input
  }
  paste0("WSC-FV-", station, "-", format(datetime, "%Y%m%dT%H%M%SZ", tz = "UTC"))
}

.wsc_locations_for <- function(con, stations) {
  locs <- .ac_wsc_locations(con, unique(stations))
  location_id <- locs$location_id[match(stations, locs$station)]
  if (anyNA(location_id)) {
    warning(
      "No AquaCache location (location_code, alias or downloadWSC adapter) for: ",
      paste(unique(stations[is.na(location_id)]), collapse = ", ")
    )
  }
  location_id
}


#' Shape WSC field measurements as AquaCache cross sections
#'
#' @description
#' Read-only. Maps the discharge measurements in [downloadWSCFieldVisits()]
#' output to `discrete.cross_sections` rows (one per measurement): wetted width,
#' net (flowing-water) area, mean velocity and discharge, with
#' `source_system = 'WSC wateroffice'` and
#' `source_measurement_id = "WSC-FV-<station>-<UTC datetime>"` for matching on
#' later runs. WSC's pages give only totals, so verticals and points stay empty
#' and `use_calculated_values` is `FALSE`. The gauge height, curve number and
#' deviation from the curve have no column and go in `note`.
#'
#' @param visits Output of [downloadWSCFieldVisits()].
#' @param con A read-only connection to AquaCache.
#'
#' @return A data.frame of `discrete.cross_sections` rows plus `visit_key`, which
#'   [wscWriteToAC()] turns into `field_visit_id`. Rows whose station has no
#'   AquaCache location have `location_id = NA` (and a warning).
#' @export
wscCrossSectionsToAC <- function(visits, con) {
  visit_key <- .wsc_visit_keys(visits)
  keep <- !is.na(visits$discharge_m3s)
  q <- visits[keep, , drop = FALSE]
  note_part <- function(test, text) ifelse(test, text, NA_character_)
  parts <- cbind(
    note_part(!is.na(q$water_level_m), paste0("gauge height ", q$water_level_m, " m")),
    note_part(!is.na(q$curve_number) & nzchar(q$curve_number), paste0("WSC curve ", q$curve_number)),
    note_part(!is.na(q$deviation_pct), paste0("deviation from curve ", q$deviation_pct, "%")),
    note_part(!is.na(q$approval) & nzchar(q$approval), paste0("WSC ", tolower(q$approval)))
  )
  note <- vapply(
    seq_len(nrow(q)),
    function(i) paste(parts[i, !is.na(parts[i, ])], collapse = "; "),
    character(1)
  )
  n <- nrow(q) # may be 0: a station whose visits are all water-level checks
  data.frame(
    location_id = .wsc_locations_for(con, q$station),
    datetime = q$datetime,
    wetted_width_m = q$width_m,
    net_area_m2 = q$area_m2,
    avg_velocity_m_s = q$velocity_ms,
    discharge_m3_s = q$discharge_m3s,
    use_calculated_values = rep(FALSE, n),
    source_system = rep("WSC wateroffice", n),
    source_measurement_id = .wsc_external_id(q$station, q$datetime),
    note = ifelse(nzchar(note), note, NA_character_),
    visit_key = visit_key[keep],
    stringsAsFactors = FALSE
  )
}


#' Shape WSC field visits for AquaCache
#'
#' @description
#' Read-only. Maps [downloadWSCFieldVisits()] output onto AquaCache:
#' - `field_visits`: one `field.field_visits` row per visit (a discharge
#'   measurement plus the water-level rows within 2 h of it);
#' - `samples`: one discrete sample per WSC row, in the `list(sample, results)`
#'   form [addNewDiscrete()] takes, with `water flow` and `water level` results;
#' - `cross_sections`: [wscCrossSectionsToAC()] for the discharge measurements.
#'
#' Samples and cross sections carry `visit_key`; [wscWriteToAC()] replaces it
#' with the `field_visit_id` of the inserted (or existing) visit.
#'
#' @param visits Output of [downloadWSCFieldVisits()].
#' @param con A read-only connection to AquaCache.
#' @param collection_method_id,sample_type_id,result_type_id AquaCache ids for
#'   the samples and results (WSC has no equivalent).
#'
#' @return A list with `field_visits`, `samples` and `cross_sections`.
#' @export
wscFieldVisitsToAC <- function(
  visits,
  con,
  collection_method_id = NA_integer_,
  sample_type_id = NA_integer_,
  result_type_id = NA_integer_
) {
  ids <- .wsc_ac_ids(con)
  visits$visit_key <- .wsc_visit_keys(visits)
  visits$location_id <- suppressWarnings(.wsc_locations_for(con, visits$station))

  fv <- do.call(rbind, lapply(split(visits, visits$visit_key), function(v) {
    remarks <- unique(c(v$control_remarks, v$activity_remarks))
    remarks <- remarks[!is.na(remarks) & nzchar(remarks)]
    data.frame(
      start_datetime = min(v$datetime),
      end_datetime = if (max(v$datetime) > min(v$datetime)) max(v$datetime) else as.POSIXct(NA, tz = "UTC"),
      location_id = v$location_id[1],
      purpose = "WSC discharge measurement",
      note = paste(remarks, collapse = " | "),
      wsc_station = v$station[1],
      visit_key = v$visit_key[1],
      stringsAsFactors = FALSE
    )
  }))
  rownames(fv) <- NULL

  approval_id <- ifelse(grepl("^(Approved|Final)", visits$approval), ids$approved, ids$provisional)
  samples <- lapply(seq_len(nrow(visits)), function(i) {
    v <- visits[i, ]
    res <- data.frame(
      parameter_id = c(ids$flow, ids$level),
      result = c(v$discharge_m3s, v$water_level_m),
      result_type_id = result_type_id,
      approval_type_id = approval_id[i]
    )
    res <- res[!is.na(res$result), ]
    note <- c(
      if (!is.na(v$details) && nzchar(v$details)) v$details,
      if (!is.na(v$curve_number) && nzchar(v$curve_number)) paste("WSC curve", v$curve_number),
      if (!is.na(v$deviation_pct)) paste0("deviation from curve ", v$deviation_pct, "%")
    )
    list(
      sample = data.frame(
        location_id = v$location_id,
        media_id = ids$media,
        datetime = v$datetime,
        collection_method_id = collection_method_id,
        sample_type_id = sample_type_id,
        owner = ids$wsc,
        contributor = ids$wsc,
        external_sample_id = .wsc_external_id(v$station, v$datetime),
        note = if (length(note)) paste(note, collapse = "; ") else NA_character_,
        stringsAsFactors = FALSE
      ),
      results = res,
      visit_key = v$visit_key
    )
  })

  list(
    field_visits = fv,
    samples = samples,
    cross_sections = suppressWarnings(wscCrossSectionsToAC(visits, con))
  )
}


#' Shape WSC rating curves for AquaCache
#'
#' @description
#' Read-only. Maps [downloadWSCRatingCurves()] output to rows for
#' `continuous.rating_curves` (stage -> discharge, input = `water level`,
#' output = `water flow`) and `continuous.rating_curve_points`. `curve_id`
#' is not known until insert, so points carry `station` and `curve` (the WSC
#' table number) as the join key. Columns are trimmed to those present in the
#' database; run [wscACSchemaCheck()] to see what is still missing.
#'
#' `location_id` comes from `public.locations` (station number matched on
#' `location_code`, then `alias`). `valid_from` / `valid_to` are the period in
#' WSC's curve list, converted to UTC; an open-ended current curve keeps
#' `valid_to = NA`. Only a curve WSC gives no period for takes its first and
#' last field-measurement dates. `notes` records which source was used.
#'
#' @param rc Output of [downloadWSCRatingCurves()].
#' @param con A read-only connection to AquaCache.
#' @return A list with `rating_curves` and `rating_curve_points` data.frames.
#' @export
wscRatingCurvesToAC <- function(rc, con) {
  ids <- .wsc_ac_ids(con)
  locs <- .ac_wsc_locations(con, unique(rc$curves$station))
  location_id <- locs$location_id[match(rc$curves$station, locs$station)]
  if (anyNA(location_id)) {
    warning(
      "No AquaCache location (location_code, alias or downloadWSC adapter) for ",
      paste(unique(rc$curves$station[is.na(location_id)]), collapse = ", ")
    )
  }

  offset <- if (is.null(rc$utc_offset_hours)) 8 else rc$utc_offset_hours
  valid_from <- rc$curves$valid_from + offset * 3600 # WSC local standard time -> UTC
  # WSC's end equals the next curve's start; AquaCache's no-overlap constraint
  # treats both ends as inclusive, so end one second earlier.
  valid_to <- rc$curves$valid_to + offset * 3600 - 1
  # WSC's period wins. An open end (WSC's 9999-12-31) stays open; only when WSC
  # gives no start date at all is the period taken from the curve's measurements.
  no_wsc_period <- is.na(valid_from)
  source <- ifelse(no_wsc_period, "no measurements either", "validity = WSC period")
  m <- rc$measurements
  if (any(no_wsc_period) && !is.null(m) && nrow(m)) {
    m <- m[!is.na(m$datetime), ]
    for (i in which(no_wsc_period)) {
      d <- m$datetime[m$station == rc$curves$station[i] & m$curve == rc$curves$curve[i]]
      if (length(d)) {
        valid_from[i] <- min(d)
        valid_to[i] <- max(d)
        source[i] <- paste0("validity from ", length(d), " field measurements")
      }
    }
  }
  wsc_period <- ifelse(
    no_wsc_period,
    "WSC period not given",
    paste0(
      "WSC period ", format(rc$curves$valid_from, "%Y-%m-%d %H:%M"), " to ",
      ifelse(is.na(rc$curves$valid_to), "open", format(rc$curves$valid_to, "%Y-%m-%d %H:%M")),
      " (WSC local standard time)"
    )
  )
  curves <- data.frame(
    station = rc$curves$station,
    curve = rc$curves$curve,
    location_id = location_id,
    input_parameter_id = ids$level,
    output_parameter_id = ids$flow,
    valid_from = valid_from,
    valid_to = valid_to,
    offset_value = 0,
    approval = ids$approved,
    description = paste("WSC rating table", rc$curves$curve),
    notes = paste0(wsc_period, "; ", source),
    source_system = "WSC wateroffice", # patch 79; dropped on older databases
    source_curve_id = rc$curves$curve,
    stringsAsFactors = FALSE
  )
  key <- c("station", "curve")
  cols <- DBI::dbGetQuery(
    con,
    "SELECT table_name, column_name FROM information_schema.columns
     WHERE table_schema = 'continuous' AND table_name IN ('rating_curves', 'rating_curve_points')"
  )
  keep <- function(df, table) {
    have <- cols$column_name[cols$table_name == table]
    if (!length(have)) {
      warning("continuous.", table, " is not visible with this connection; columns not checked.")
      return(df)
    }
    dropped <- setdiff(names(df), c(have, key))
    if (length(dropped)) {
      message("continuous.", table, ": dropping columns not in the database: ", paste(dropped, collapse = ", "))
    }
    df[, intersect(names(df), c(key, have)), drop = FALSE]
  }
  list(
    rating_curves = keep(curves, "rating_curves"),
    rating_curve_points = keep(rc$points, "rating_curve_points")
  )
}


#' Write WSC field visits, samples, cross sections and rating curves to AquaCache
#'
#' @description
#' Writes, in one transaction:
#' - `field.field_visits` from [wscFieldVisitsToAC()] (a visit at the same
#'   location and start time is reused);
#' - its samples and `water flow` / `water level` results via [addNewDiscrete()],
#'   each with `field_visit_id` set (a sample already stored is skipped);
#' - `discrete.cross_sections`: a measurement already stored from WSC (same
#'   `source_system` and `source_measurement_id`) is updated if any of its
#'   values changed; new measurements are inserted. A measurement whose location
#'   and time are already taken by a cross section from another source is
#'   skipped and counted. When field visits are written and the
#'   `field_visit_id` column exists (patch 79), it is set too;
#' - `continuous.rating_curves` and their `rating_curve_points`: a curve with the
#'   same location and description is left untouched, and a curve whose validity
#'   overlaps another curve for the same location and parameters is skipped with
#'   a message (instead of failing the whole write).
#'
#' Samples carry `external_sample_id` only when `source_adapter_function` is
#' registered as an enabled discrete adapter in
#' `public.source_adapter_capabilities` (addNewDiscrete requires both or
#' neither); otherwise duplicates are found by location, datetime, media and owner.
#'
#' By default the transaction is rolled back at the end (a dry run that reports
#' what would be written); set `commit = TRUE` to keep it.
#'
#' @param con A connection with write access (e.g. to the dev database).
#' @param field_visits Output of [wscFieldVisitsToAC()], or `NULL`. Its
#'   `cross_sections` are used when `cross_sections` is `NULL`.
#' @param cross_sections Output of [wscCrossSectionsToAC()], or `NULL`.
#' @param rating_curves Output of [wscRatingCurvesToAC()], or `NULL`.
#' @param commit `FALSE` (default) rolls everything back; `TRUE` commits.
#' @param source_adapter_function Adapter name recorded on samples when registered.
#'
#' @return Invisibly, a named integer vector of rows inserted, updated,
#'   unchanged and skipped per table.
#' @export
wscWriteToAC <- function(
  con,
  field_visits = NULL,
  cross_sections = NULL,
  rating_curves = NULL,
  commit = FALSE,
  source_adapter_function = "downloadWSCFieldVisits"
) {
  if (dbTransCheck(con)) {
    stop("Finish the current transaction before calling wscWriteToAC().")
  }
  if (is.null(cross_sections) && !is.null(field_visits)) {
    cross_sections <- field_visits$cross_sections
  }
  if (!is.null(field_visits) && length(field_visits$samples)) {
    s1 <- field_visits$samples[[1]]
    unset <- c(
      collection_method_id = is.na(s1$sample$collection_method_id),
      sample_type_id = is.na(s1$sample$sample_type_id),
      result_type_id = nrow(s1$results) > 0 && is.na(s1$results$result_type_id[1])
    )
    if (any(unset)) {
      stop("Set ", paste(names(unset)[unset], collapse = ", "), " in wscFieldVisitsToAC() before writing.")
    }
  }
  n <- c(
    visits_new = 0L, visits_existing = 0L, samples_new = 0L, samples_existing = 0L,
    samples_tagged = 0L,
    cross_sections_new = 0L, cross_sections_updated = 0L, cross_sections_unchanged = 0L,
    cross_sections_other_source = 0L, curves_new = 0L, curves_existing = 0L,
    curves_overlapping = 0L, curve_points_new = 0L, skipped_no_location = 0L
  )
  link_xs <- !is.null(field_visits) && nrow(DBI::dbGetQuery(
    con,
    "SELECT 1 FROM information_schema.columns
     WHERE table_schema = 'discrete' AND table_name = 'cross_sections'
       AND column_name = 'field_visit_id'"
  )) > 0
  if (!is.null(field_visits) && !link_xs) {
    message("discrete.cross_sections has no field_visit_id column (patch 79): cross sections are not linked to visits.")
  }
  value_cols <- c(
    "location_id", "datetime", "wetted_width_m", "net_area_m2",
    "avg_velocity_m_s", "discharge_m3_s", "use_calculated_values", "note"
  )
  value_types <- c("int4", "timestamptz", rep("numeric", 4), "boolean", "text")
  if (link_xs) {
    value_cols <- c(value_cols, "field_visit_id")
    value_types <- c(value_types, "int4")
  }

  dbTransBegin(con)
  tryCatch(
    {
      # ---- field visits ----
      visit_ids <- integer()
      if (!is.null(field_visits)) {
        fv <- field_visits$field_visits
        for (i in seq_len(nrow(fv))) {
          v <- fv[i, ]
          if (is.na(v$location_id)) {
            n["skipped_no_location"] <- n["skipped_no_location"] + 1L
            next
          }
          id <- DBI::dbGetQuery(
            con,
            "INSERT INTO field.field_visits (start_datetime, end_datetime, location_id, purpose, note)
             VALUES ($1, $2, $3, $4, NULLIF($5, ''))
             ON CONFLICT ON CONSTRAINT unique_visit DO NOTHING
             RETURNING field_visit_id",
            params = list(v$start_datetime, v$end_datetime, as.integer(v$location_id), v$purpose, v$note)
          )$field_visit_id
          if (length(id)) {
            n["visits_new"] <- n["visits_new"] + 1L
          } else {
            id <- DBI::dbGetQuery(
              con,
              "SELECT field_visit_id FROM field.field_visits
               WHERE location_id = $1 AND sub_location_id IS NULL AND start_datetime = $2",
              params = list(as.integer(v$location_id), v$start_datetime)
            )$field_visit_id
            n["visits_existing"] <- n["visits_existing"] + 1L
          }
          visit_ids[v$visit_key] <- id[1]
        }

        # ---- samples and results ----
        registered <- isTRUE(DBI::dbGetQuery(
          con,
          "SELECT EXISTS (
             SELECT 1 FROM public.source_adapter_capabilities
             WHERE source_fx = $1 AND data_domain = 'discrete' AND enabled
           ) AS ok",
          params = list(source_adapter_function)
        )$ok)
        if (!registered) {
          message(
            "'", source_adapter_function, "' is not a registered discrete source adapter: ",
            "samples are written without external_sample_id and matched on location/datetime/media/owner."
          )
        }
        for (smp_list in field_visits$samples) {
          smp <- smp_list$sample
          if (is.na(smp$location_id)) {
            n["skipped_no_location"] <- n["skipped_no_location"] + 1L
            next
          }
          if (!nrow(smp_list$results)) {
            next
          }
          existing <- if (registered) {
            DBI::dbGetQuery(
              con,
              "SELECT sample_id FROM discrete.samples
               WHERE source_adapter_function = $1 AND external_sample_id = $2",
              params = list(source_adapter_function, smp$external_sample_id)
            )
          } else {
            data.frame(sample_id = integer())
          }
          if (!nrow(existing)) {
            # A sample written before the adapter was registered has no external id.
            existing <- DBI::dbGetQuery(
              con,
              "SELECT sample_id, external_sample_id FROM discrete.samples
               WHERE location_id = $1 AND datetime = $2 AND media_id = $3 AND owner = $4",
              params = list(as.integer(smp$location_id), smp$datetime, as.integer(smp$media_id), as.integer(smp$owner))
            )
            if (registered && nrow(existing) == 1 && is.na(existing$external_sample_id)) {
              DBI::dbExecute(
                con,
                "UPDATE discrete.samples
                 SET source_adapter_function = $1, external_sample_id = $2
                 WHERE sample_id = $3",
                params = list(source_adapter_function, smp$external_sample_id, existing$sample_id)
              )
              n["samples_tagged"] <- n["samples_tagged"] + 1L
            }
          }
          if (nrow(existing)) {
            n["samples_existing"] <- n["samples_existing"] + 1L
            next
          }
          if (registered) {
            smp$source_adapter_function <- source_adapter_function
          } else {
            smp$external_sample_id <- NULL
          }
          smp$field_visit_id <- unname(visit_ids[smp_list$visit_key])
          addNewDiscrete(con, sample = smp, results = smp_list$results)
          n["samples_new"] <- n["samples_new"] + 1L
        }
      }

      # ---- cross sections ----
      xs <- cross_sections
      for (i in seq_len(NROW(xs))) {
        x <- xs[i, setdiff(names(xs), "visit_key"), drop = FALSE]
        if (is.na(x$location_id)) {
          n["skipped_no_location"] <- n["skipped_no_location"] + 1L
          next
        }
        x$location_id <- as.integer(x$location_id)
        if (link_xs) {
          x$field_visit_id <- if ("visit_key" %in% names(xs)) unname(visit_ids[xs$visit_key[i]]) else NA_integer_
        }
        existing <- DBI::dbGetQuery(
          con,
          "SELECT xsection_id FROM discrete.cross_sections
           WHERE source_system = $1 AND source_measurement_id = $2",
          params = list(x$source_system, x$source_measurement_id)
        )$xsection_id
        if (length(existing)) {
          k <- length(value_cols)
          updated <- DBI::dbGetQuery(
            con,
            sprintf(
              "UPDATE discrete.cross_sections SET (%s) = (%s)
               WHERE xsection_id = $%d AND (%s) IS DISTINCT FROM (%s)
               RETURNING xsection_id",
              paste(value_cols, collapse = ", "),
              paste0("$", seq_len(k), collapse = ", "),
              k + 1L,
              paste(value_cols, collapse = ", "),
              paste0("$", seq_len(k), "::", value_types, collapse = ", ")
            ),
            params = c(unname(as.list(x[value_cols])), list(existing[1]))
          )$xsection_id
          key <- if (length(updated)) "cross_sections_updated" else "cross_sections_unchanged"
        } else {
          id <- DBI::dbGetQuery(
            con,
            sprintf(
              "INSERT INTO discrete.cross_sections (%s) VALUES (%s)
               ON CONFLICT DO NOTHING RETURNING xsection_id",
              paste(names(x), collapse = ", "),
              paste0("$", seq_along(x), collapse = ", ")
            ),
            params = unname(as.list(x))
          )$xsection_id
          key <- if (length(id)) "cross_sections_new" else "cross_sections_other_source"
        }
        n[key] <- n[key] + 1L
      }

      if (!is.null(rating_curves)) {
        rcv <- rating_curves$rating_curves
        pts <- rating_curves$rating_curve_points
        for (i in seq_len(nrow(rcv))) {
          r <- rcv[i, ]
          if (is.na(r$location_id)) {
            n["skipped_no_location"] <- n["skipped_no_location"] + 1L
            next
          }
          existing <- DBI::dbGetQuery(
            con,
            "SELECT curve_id FROM continuous.rating_curves WHERE location_id = $1 AND description = $2",
            params = list(as.integer(r$location_id), r$description)
          )
          if (nrow(existing)) {
            n["curves_existing"] <- n["curves_existing"] + 1L
            next
          }
          overlap <- DBI::dbGetQuery(
            con,
            "SELECT curve_id, description, valid_from, valid_to FROM continuous.rating_curves
             WHERE location_id = $1 AND input_parameter_id = $2 AND output_parameter_id = $3
               AND tstzrange(valid_from, valid_to, '[]') && tstzrange($4::timestamptz, $5::timestamptz, '[]')",
            params = list(
              as.integer(r$location_id), as.integer(r$input_parameter_id),
              as.integer(r$output_parameter_id), r$valid_from, r$valid_to
            )
          )
          if (nrow(overlap)) {
            message(
              "Skipping ", r$description, " (", r$station, "): its validity overlaps curve_id ",
              paste(overlap$curve_id, collapse = ", "), " (", paste(overlap$description, collapse = ", "), ")."
            )
            n["curves_overlapping"] <- n["curves_overlapping"] + 1L
            next
          }
          cols <- setdiff(names(r), c("station", "curve"))
          curve_id <- DBI::dbGetQuery(
            con,
            sprintf(
              "INSERT INTO continuous.rating_curves (%s) VALUES (%s) RETURNING curve_id",
              paste(cols, collapse = ", "),
              paste0("$", seq_along(cols), collapse = ", ")
            ),
            params = unname(as.list(r[cols]))
          )$curve_id
          n["curves_new"] <- n["curves_new"] + 1L
          p <- pts[pts$station == r$station & pts$curve == r$curve, c("input_value", "output_value")]
          if (nrow(p)) {
            p$curve_id <- curve_id
            DBI::dbAppendTable(con, DBI::Id(schema = "continuous", table = "rating_curve_points"), p)
            n["curve_points_new"] <- n["curve_points_new"] + nrow(p)
          }
        }
      }

      if (isTRUE(commit)) {
        DBI::dbExecute(con, "COMMIT;")
        message("wscWriteToAC: committed.")
      } else {
        DBI::dbExecute(con, "ROLLBACK;")
        message("wscWriteToAC: dry run, rolled back (use commit = TRUE to keep).")
      }
    },
    error = function(e) {
      DBI::dbExecute(con, "ROLLBACK;")
      stop("wscWriteToAC rolled back: ", conditionMessage(e), call. = FALSE)
    }
  )
  print(n[n > 0])
  invisible(n)
}
