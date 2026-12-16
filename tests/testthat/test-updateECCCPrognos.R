test_that("PROGNOS forecast rows apply configured unit conversion", {
  forecasts <- data.frame(
    location_id = c("1", "1"),
    model = c("HRDPS", "HRDPS"),
    variable = c("AirTemp", "AirTemp"),
    forecast_value = c(273.15, 274.15),
    reference_datetime = as.POSIXct(
      rep("2026-11-10 12:00:00", 2),
      tz = "UTC"
    ),
    forecast_datetime = as.POSIXct(
      c("2026-11-10 12:00:00", "2026-11-10 13:00:00"),
      tz = "UTC"
    )
  )
  mappings <- data.frame(
    mapping_id = 1L,
    timeseries_id = 489L,
    model = "HRDPS",
    variable = "AirTemp",
    value_multiplier = 1,
    value_offset = -273.15
  )

  result <- AquaCache:::eccc_prognos_forecast_rows(forecasts, mappings)

  expect_equal(result$value, c(0, 1), tolerance = 1e-10)
  expect_equal(result$timeseries_id, c(489L, 489L))
  expect_s3_class(result$datetime, "POSIXct")
})

test_that("PROGNOS batches selected assignments and reports actual writes", {
  downloads <- 0L
  writes <- 0L
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params) {
      if (grepl("FROM continuous.timeseries_source_adapters", statement, fixed = TRUE)) {
        expect_identical(params, list("{489,490}", "{3,5}"))
        return(data.frame(
          mapping_id = c(3L, 5L), timeseries_id = c(489L, 490L),
          model = "HRDPS", variable = "AirTemp", prognos_station_id = c("4", "7"),
          iata_id = NA_character_, wmo_id = NA_character_, data_provider = NA_character_,
          longitude = NA_real_, latitude = NA_real_, max_distance_km = 10,
          value_multiplier = 1, value_offset = -273.15
        ))
      }
      expect_match(statement, "jsonb_to_recordset", fixed = TRUE)
      writes <<- writes + 1L
      rows <- jsonlite::fromJSON(params[[1L]])
      expect_identical(rows$mapping_id, c(3L, 5L))
      expect_identical(rows$timeseries_id, c(489L, 490L))
      expect_equal(rows$value, c(0, 1), tolerance = 1e-10)
      expect_identical(rows$datetime, rep("2026-11-10T13:00:00.000000Z", 2L))
      data.frame(mapping_id = 5L, rows_written = 1L)
    },
    .package = "DBI"
  )
  local_mocked_bindings(
    downloadECCCPrognos = function(stations, models, ...) {
      downloads <<- downloads + 1L
      expect_identical(stations$location_id, c("3", "5"))
      expect_identical(models, "HRDPS")
      data.frame(
        location_id = stations$location_id, model = models, variable = "AirTemp",
        forecast_value = c(273.15, 274.15),
        reference_datetime = as.POSIXct("2026-11-10 12:00:00", tz = "UTC"),
        forecast_datetime = as.POSIXct("2026-11-10 13:00:00", tz = "UTC")
      )
    },
    .package = "AquaCache"
  )

  con <- structure(list(), class = "mock_con")
  result <- updateECCCPrognos(con, timeseries_ids = 489:490, assignment_ids = c(3L, 5L))
  expect_identical(result$rows_downloaded, c(1L, 1L))
  expect_identical(result$rows_written, c(0L, 1L))
  expect_identical(downloads, 1L)

  dry <- updateECCCPrognos(
    con, timeseries_ids = 489:490, assignment_ids = c(3L, 5L), dry_run = TRUE
  )
  expect_identical(dry$rows_downloaded, c(1L, 1L))
  expect_identical(dry$rows_written, c(0L, 0L))
  expect_identical(writes, 1L)
})

test_that("PROGNOS values in an unexpected unit are not loaded", {
  forecasts <- data.frame(
    location_id = "1", model = "HRDPS", variable = "AirTemp",
    forecast_value = 2.5, unit = "deg C",
    reference_datetime = as.POSIXct("2026-11-10 12:00:00", tz = "UTC"),
    forecast_datetime = as.POSIXct("2026-11-10 13:00:00", tz = "UTC")
  )
  converting <- data.frame(
    mapping_id = 1L, timeseries_id = 489L, model = "HRDPS", variable = "AirTemp",
    value_multiplier = 1, value_offset = -273.15, expected_unit = NA_character_
  )
  expect_warning(
    result <- AquaCache:::eccc_prognos_forecast_rows(forecasts, converting),
    "'K' is expected"
  )
  expect_identical(nrow(result), 0L)

  explicit <- transform(converting, value_offset = 0, expected_unit = "Celsius")
  result <- AquaCache:::eccc_prognos_forecast_rows(forecasts, explicit)
  expect_equal(result$value, 2.5)

  forecasts$unit <- "K"
  forecasts$forecast_value <- 275.65
  result <- AquaCache:::eccc_prognos_forecast_rows(forecasts, converting)
  expect_equal(result$value, 2.5, tolerance = 1e-10)
})
