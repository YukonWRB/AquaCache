test_that("GOES discovery decodes unmapped fields without running an import", {
  end <- Sys.time()
  header_time <- format(end - 3600, "%y%j%H%M%S", tz = "UTC")
  payload <- paste0(
    "47002136", header_time, "G4201NN123EAB00042\"",
    ":VB 0 I15 12.5 12.4:TA 0 I15 1.2A 1.1"
  )
  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) data.frame(source_fx = "downloadNESDIS"),
    nesdis_get_routes = function(con, route_ids, effective_at, start_datetime, location_id) {
      expect_identical(location_id, 11L)
      data.table::data.table(
        transmission_route_id = c(41L, 42L), transmission_setup_id = 1L,
        platform_identifier = "47002136", route_name = c("Current", "Earlier"),
        message_format = "SHEF", route_config = '{}',
        start_datetime_setup = c(end - 2 * 86400, end - 3 * 86400),
        end_datetime_setup = c(as.POSIXct(NA), end - 2 * 86400)
      )
    },
    dbGetQueryDT = function(...) data.table::data.table(
      transmission_route_id = 41L, source_field = "VB", timeseries_id = 101L, active = TRUE
    ),
    transmission_fetch_payloads = function(...) data.table::data.table(
      transmission_datetime = end - 3600, payload_text = payload
    ),
    nesdis_fetch_cached = function(...) list(message = payload),
    nesdis_store_payloads = function(...) stop("Discovery must never archive a message"),
    .package = "AquaCache"
  )

  archived <- discoverTimeseries(11L, con = NULL,
    source_options = list(downloadNESDIS = list(end_datetime = end)))
  live <- discoverTimeseries(11L, con = NULL,
    source_options = list(downloadNESDIS = list(end_datetime = end, live = TRUE)))
  for (result in list(archived, live)) {
    expect_identical(result$checks$status, c("ok", "empty"))
    expect_identical(result$candidates[label == "VB"]$status, "registered")
    expect_identical(result$candidates[label == "TA"]$status, "available")
    expect_identical(result$candidates[label == "TA"]$observation_count, 2L)
    expect_identical(result$candidates[label == "TA"]$source_fx_args[[1L]],
      list(transmission_route_id = 41L)
    )
    expect_identical(result$candidates[label == "TA"]$form_values[[1L]],
      list(transmission_route_id = 41L, source_field = "TA")
    )
  }
})

test_that("Aquarius discovery uses the Publish token and keeps temporary login out of candidates", {
  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) data.frame(source_fx = "downloadAquarius"),
    dbGetQueryDT = function(...) data.table::data.table(
      timeseries_id = c(101L, 102L, 103L), active = c(TRUE, FALSE, TRUE),
      station = "SITE", identifier = c("Level.Raw", "Flow.Raw", "Temp.Raw"),
      server = c("https://catalogue.example", "https://catalogue.example/AQUARIUS", NA_character_)
    ),
    .package = "AquaCache"
  )
  requests <- character()
  httr2::local_mocked_responses(function(req) {
    method <- req$method %||% "GET"
    requests <<- c(requests, method)
    expect_match(req$url, "^https://catalogue[.]example/AQUARIUS/Publish/v2/")
    if (identical(method, "POST")) {
      return(httr2::response(body = charToRaw("fixture-token")))
    }
    expect_identical(req$headers[["X-Authentication-Token"]], "fixture-token")
    if (identical(method, "DELETE")) return(httr2::response(status_code = 204L))
    expect_match(req$url, "LocationIdentifier=SITE", fixed = TRUE)
    httr2::response(
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"TimeSeriesDescriptions":[
        {"Identifier":"Level.Raw@SITE","UniqueId":"id1","UnitId":"m"},
        {"Identifier":"Flow.Raw@SITE","UniqueId":"id2"},
        {"Identifier":"Temp.Raw@SITE","UniqueId":"id3"}
      ]}')
    )
  })
  result <- discoverTimeseries(11L, con = NULL,
    source_options = list(downloadAquarius = list(server = "https://default.example")),
    source_credentials = list(downloadAquarius = list(
      server = "https://catalogue.example/AQUARIUS",
      login = c("fixture-user", "fixture-password")
    ))
  )
  expect_identical(result$checks$status, "ok")
  expect_identical(result$candidates$status, c("registered", "inactive", "available"))
  expect_identical(result$candidates$series_key, c("id1", "id2", "id3"))
  expect_identical(result$candidates$source_fx_args[[3L]],
    list(location = "SITE", parameter = "Temp.Raw", server = "https://catalogue.example")
  )
  expect_identical(requests, c("POST", "GET", "DELETE"))
})

test_that("the discovery registry offers enabled companions and validates temporary input metadata", {
  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) data.frame(
      source_fx = c("downloadAquarius", "downloadOther"), enabled = TRUE
    ),
    .package = "AquaCache"
  )
  expect_identical(getTimeseriesDiscoverySources(NULL)$label, "Aquarius")
  expect_identical(getTimeseriesDiscoverySources(NULL)$discovery_argument_schema[[1L]]$arguments[[1L]]$name, "station")
  expect_identical(discoverTimeseries(11L, con = NULL, sources = "downloadNESDIS")$checks$status, "disabled")
  expect_identical(sourceAdapterArgument("account", "environment", "The API login name.",
    test_input = "username")$test_input, "username")
  expect_error(sourceAdapterArgument("con", "runtime", "Database connection.",
    test_input = "server"), "invalid test_input")
})
