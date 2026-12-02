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
