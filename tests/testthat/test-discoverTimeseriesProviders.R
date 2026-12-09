empty_station_assignments <- function() {
  data.table::data.table(
    timeseries_id = integer(),
    active = logical(),
    station = character(),
    parameter = character(),
    interval = character(),
    time_series_id = character()
  )
}

test_that("all registered continuous fetch paths have discoverers", {
  sources <- c(
    "downloadAquarius",
    "downloadECCCPrognos",
    "downloadECCCwx",
    "downloadECCCwxMinute",
    "downloadNESDIS",
    "downloadNWIS",
    "downloadRWIS",
    "downloadWSC"
  )
  local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) {
      data.frame(source_fx = sources)
    },
    .package = "AquaCache"
  )
  result <- getTimeseriesDiscoverySources(NULL)
  expect_setequal(result$source_fx, sources)
  expect_true(all(
    lengths(lapply(result$discovery_argument_schema, `[[`, "arguments")) > 0L
  ))
})

test_that("Water Office discovery includes auxiliary parameters and archived daily coverage", {
  local_mocked_bindings(
    discovery_station_assignments = function(...) {
      data.table::data.table(
        timeseries_id = 14L,
        active = TRUE,
        station = "08AA003",
        parameter = "046"
      )
    },
    wsc_discovery_hydat = function(station) {
      data.table::data.table(
        parameter = c("46", "47"),
        history = "HYDAT daily means 1950-2025"
      )
    },
    .package = "AquaCache"
  )
  httr2::local_mocked_responses(function(req) {
    expect_match(
      req$url,
      "wateroffice.ec.gc.ca/services/real_time_data/",
      fixed = TRUE
    )
    httr2::response(
      headers = list(`Content-Type` = "text/csv"),
      body = charToRaw(paste(
        "ID,Date,Parameter/Parametre,Value/Valeur",
        "08AA003,2026-11-01T02:00:00Z,46,3.1",
        "08AA003,2026-11-01T03:00:00Z,5,4.2",
        "08AA003,2026-11-01T04:00:00Z,4,NA",
        sep = "\n"
      ))
    )
  })
  rows <- discoverWSC(1L, NULL, NULL, NULL)[[1L]]$candidates
  expect_setequal(rows$series_key, paste0("08AA003:", c(5, 46, 47)))
  expect_identical(rows[series_key == "08AA003:46"]$status, "registered")
  expect_identical(
    rows[series_key == "08AA003:47"]$evidence,
    "HYDAT daily means"
  )
  expect_identical(
    rows[series_key == "08AA003:5"]$source_fx_args[[1L]],
    list(location = "08AA003", parameter = "5")
  )
})

test_that("NWIS matches legacy codes and reports ambiguous series separately", {
  local_mocked_bindings(
    discovery_station_assignments = function(...) {
      data.table::data.table(
        timeseries_id = 10L,
        active = TRUE,
        station = "USGS-01010000",
        parameter = "60"
      )
    },
    .package = "AquaCache"
  )
  series <- function(id, parameter, period = "Points") {
    list(
      properties = list(
        id = id,
        parameter_code = parameter,
        computation_period_identifier = period,
        parameter_name = "USGS fixture",
        unit_of_measure = "ft",
        end = "2026-11-01T03:00:00+00:00"
      )
    )
  }
  httr2::local_mocked_responses(function(req) {
    expect_match(req$url, "monitoring_location_id=USGS-01010000", fixed = TRUE)
    httr2::response_json(
      body = list(
        features = list(
          series("flow", "00060"),
          series("daily", "00060", "Daily"),
          series("first-sensor", "00065"),
          series("second-sensor", "00065"),
          series("temp", "00010")
        )
      )
    )
  })
  rows <- discoverNWIS(1L, NULL, NULL, NULL)[[1L]]$candidates
  expect_identical(
    rows$status,
    c("registered", "needs_review", "needs_review", "available")
  )
  expect_identical(rows$unit[[1L]], "m3/s")
  expect_identical(
    rows$source_fx_args[[4L]],
    list(location = "01010000", parameter = "00010")
  )
})

test_that("RWIS fields with multiple readings at one time are flagged for review", {
  time <- as.POSIXct("2026-11-01", tz = "UTC")
  local_mocked_bindings(
    discovery_station_assignments = function(...) {
      data.table::data.table(
        timeseries_id = 7L,
        active = FALSE,
        station = "TKT",
        parameter = "ta"
      )
    },
    rwis_discovery_readings = function(rwis, station) {
      expect_identical(station, "TKT")
      data.table::data.table(
        parameter = c("ta", "wd", "ws"),
        first_seen = time,
        last_seen = time,
        observation_count = c(2L, 3L, 1L),
        repeated_datetime = c(FALSE, TRUE, FALSE)
      )
    },
    .package = "AquaCache"
  )
  rows <- discoverRWIS(1L, NULL, list(rwis = "fixture"), NULL)[[1L]]$candidates
  expect_identical(rows$status, c("inactive", "needs_review", "available"))
  expect_identical(
    rows$source_fx_args[[3L]],
    list(location = "TKT", parameter = "ws")
  )
})

test_that("ECCC climate discovery checks the correct interval and recognizes station aliases", {
  local_mocked_bindings(
    discovery_station_assignments = function(...) {
      data.table::data.table(
        timeseries_id = 21L,
        active = TRUE,
        station = "48168",
        parameter = "temp",
        interval = "hour"
      )
    },
    downloadECCCStations = function(...) {
      data.frame(
        stn_id = 48168,
        climate_identifier = "2101310",
        hly_last_date = "2012-08-31 23:00:00",
        dly_last_date = "2012-08-31 00:00:00",
        mly_last_date = "2012-08-31 00:00:00"
      )
    },
    downloadECCCObservations = function(stations, start, end, interval, ...) {
      expect_identical(end, as.Date("2012-08-31"))
      if (interval == "hour") {
        data.frame(
          utc_date = "2012-08-31T20:00:00Z",
          temp = 1,
          wind_direction = 15,
          wind_speed = NA,
          stn_id = 48168
        )
      } else if (interval == "month") {
        data.frame(local_date = "2012-08", total_snowfall = 5)
      } else {
        data.frame(local_date = "2012-08-31", min_temperature = 2)
      }
    },
    .package = "AquaCache"
  )
  results <- discoverECCCwx(
    1L,
    NULL,
    list(station = "2101310", intervals = c("hour", "day", "month")),
    NULL
  )
  expect_identical(
    results[[1L]]$candidates$status,
    c("registered", "available")
  )
  expect_identical(
    results[[1L]]$candidates$source_fx_args[[2L]],
    list(location = "2101310", parameter = "wind_dir", interval = "hour")
  )
  expect_identical(results[[2L]]$candidates$label, "min_temp")
  expect_identical(results[[3L]]$candidates$label, "total_snow")
})

test_that("the ECCC monthly fetch dates observations at the end of the month", {
  local_mocked_bindings(
    dlECCCwx_find_cache = function(...) NULL,
    dlECCCwx_cache_dir = function() tempdir(),
    dlECCCwx_cache_path = function(...) tempfile(fileext = ".rdata"),
    downloadECCCObservations = function(stations, start, end, interval, ...) {
      expect_identical(start, as.Date("2024-02-01"))
      data.frame(local_date = "2024-02", mean_temperature = -5)
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = function(...) data.frame(id = 1L),
    .package = "DBI"
  )
  result <- downloadECCCwx(
    "2101310",
    "mean_temp",
    as.POSIXct("2024-03-01", tz = "UTC"),
    as.POSIXct("2024-03-02", tz = "UTC"),
    interval = "month",
    con = "fixture"
  )
  expect_equal(result$value, -5)
  expect_identical(result$datetime, as.POSIXct("2024-03-01", tz = "UTC"))
})

test_that("SWOB discovery uses observed numeric channels and recognizes fetch aliases", {
  local_mocked_bindings(
    discovery_station_assignments = function(...) {
      data.table::data.table(
        timeseries_id = 40L,
        active = TRUE,
        station = "CVXY",
        parameter = "temp"
      )
    },
    eccc_get_json = function(endpoint, query, ...) {
      expect_identical(query$url, "CVXY")
      list(
        features = list(list(
          properties = list(
            `date_tm-value` = "2026-11-01T02:00:00Z",
            air_temp = -2,
            `air_temp-uom` = "C",
            rel_hum = 90,
            `rel_hum-uom` = "%",
            precip = NULL,
            `precip-uom` = "mm",
            `tc_id-value` = "CVXY",
            `tc_id-uom` = "unitless"
          )
        ))
      )
    },
    .package = "AquaCache"
  )
  rows <- discoverECCCwxMinute(1L, NULL, NULL, NULL)[[1L]]$candidates
  expect_identical(rows$label, c("air_temp", "rel_hum"))
  expect_identical(rows$status, c("registered", "available"))
  expect_identical(
    rows$source_fx_args[[2L]],
    list(location = "CVXY", parameter = "rel_hum")
  )
})

test_that("PROGNOS discovery separates products and seeds forecast configuration", {
  local_mocked_bindings(
    dbGetQueryDT = function(con, sql, ...) {
      if (grepl("public.locations WHERE", sql, fixed = TRUE)) {
        return(data.table::data.table(longitude = -135, latitude = 60))
      }
      data.table::data.table(
        timeseries_id = 55L,
        active = TRUE,
        model = "HRDPS",
        variable = "AirTemp",
        remote_station = "92",
        airport = NA_character_,
        wmo = NA_character_
      )
    },
    eccc_latest_prognos_run = function(...) {
      as.POSIXct("2026-11-01", tz = "UTC")
    },
    eccc_get_features = function(...) {
      list(list(
        geometry = list(coordinates = list(-135, 60)),
        properties = list(
          prognos_station_id = "92",
          variable = "AirTemp",
          unit = "K",
          station_network = "ca",
          ade_id = "VXY",
          forecast_datetime = "2026-11-01T02:00:00Z",
          forecast_value = 263
        )
      ))
    },
    .package = "AquaCache"
  )
  results <- discoverECCCPrognos(1L, NULL, NULL, NULL)
  expect_identical(
    vapply(results, function(x) x$candidates$status, character(1L)),
    c("registered", "available", "available")
  )
  expect_identical(results[[2L]]$candidates$unit, "deg C")
  expect_equal(
    results[[2L]]$candidates$source_fx_args[[1L]],
    list(
      model = "RDPS",
      variable = "AirTemp",
      prognos_station_id = "92",
      value_offset = -273.15,
      longitude = -135,
      latitude = 60
    )
  )
})
