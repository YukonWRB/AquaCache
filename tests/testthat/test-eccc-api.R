test_that("observation station identifiers are classified", {
  keys <- AquaCache:::eccc_observation_station_keys(c("2101310", "48168"))
  expect_equal(keys$field, c("CLIMATE_IDENTIFIER", "STN_ID"))
  expect_equal(keys$value, c("2101310", "48168"))
})

test_that("station catalogue requests use the same identifier classification", {
  response <- list(features = list(list(
    properties = list(
      STN_ID = 27950,
      CLIMATE_IDENTIFIER = "2100301",
      STATION_NAME = "CARMACKS CS"
    ),
    geometry = list(type = "Point", coordinates = list(-136.19, 62.12))
  )))
  observed <- new.env(parent = emptyenv())
  local_mocked_bindings(
    eccc_get_json = function(endpoint, query, attempts) {
      observed$query <- query
      response
    },
    .env = asNamespace("AquaCache")
  )

  result <- downloadECCCStations(27950)

  expect_equal(observed$query$STN_ID, "27950")
  expect_equal(result$climate_identifier, "2100301")
})

test_that("ECCC date ranges are validated", {
  expect_equal(
    AquaCache:::eccc_date_range("2025-01-01", "2025-01-02")$end,
    "2025-01-02"
  )
  expect_error(
    AquaCache:::eccc_date_range("2025-01-02", "2025-01-01"),
    "on or before"
  )
})

test_that("GeoJSON features become a data frame", {
  features <- list(list(
    properties = list(CLIMATE_IDENTIFIER = "2101310", TEMP = -5.2),
    geometry = list(type = "Point", coordinates = list(-135.1, 60.7))
  ))
  result <- AquaCache:::eccc_features_data_frame(features)
  expect_equal(result$climate_identifier, "2101310")
  expect_equal(result$temp, -5.2)
  expect_equal(result$geometry[[1]]$type, "Point")
})

test_that("PROGNOS station candidates match MSC identifiers", {
  stations <- data.frame(
    MSC_ID = "WHITEHORSE",
    IATA_ID = "CYXY",
    WMO_ID = "71964",
    Data_Provider = "MSC",
    Longitude = -135.1,
    Latitude = 60.7
  )
  normalized <- AquaCache:::eccc_prognos_stations(stations)
  values <- data.frame(
    station_network = "ca",
    ade_id = "YXY",
    variable = "AirTemp",
    forecast_value = 270,
    stringsAsFactors = FALSE
  )
  values$geometry <- list(list(
    type = "Point",
    coordinates = list(-135.1, 60.7)
  ))
  result <- AquaCache:::eccc_match_prognos(values, normalized, 10)
  expect_equal(result$location_id, "WHITEHORSE")
})

test_that("distance uses great-circle kilometres", {
  expect_equal(AquaCache:::eccc_distance_km(-135, 60, -135, 60), 0)
  expect_equal(
    AquaCache:::eccc_distance_km(0, 0, 1, 0),
    111.2,
    tolerance = 0.2
  )
})
