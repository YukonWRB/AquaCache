elevation_test_response <- function(body = "{}", status = 200, headers = list()) {
  httr2::response(
    status_code = status,
    headers = c(list("Content-Type" = "application/json"), headers),
    body = charToRaw(body)
  )
}

test_that("get_elevation validates coordinates and sources locally", {
  expect_error(get_elevation(-100, 100), "'lat' must be between -90 and 90.")
  expect_error(get_elevation(50, 300), "'lon' must be between -180 and 180.")
  expect_no_error(get_elevation(50, -120, source = character()))
  expect_error(
    get_elevation(50, -120, source = "not_a_source"),
    "Unknown elevation source"
  )
})

test_that("get_elevation parses and labels all four providers", {
  httr2::local_mocked_responses(list(
    elevation_test_response('{"value":"968.828"}'),
    elevation_test_response('{"value":560.97,"resolution":1}'),
    elevation_test_response('{"altitude":994}'),
    elevation_test_response('{"altitude":995.284}'),
    elevation_test_response('{"altitude":994}')
  ))
  results <- list(
    get_elevation(65.12345, -130.12345, source = "arcticdem"),
    get_elevation(35, -100, source = "usgs"),
    get_elevation(55.1234, -120.1234, source = "cdem"),
    get_elevation(55.1234, -120.1234, source = "cdsm")
  )
  expect_identical(vapply(results, function(x) x$elevation, numeric(1)),
    c(968.828, 560.97, 994, 995.284))
  expect_identical(vapply(results, function(x) x$source, character(1)),
    c("ArcticDEM", "USGS 3DEP", "CDEM", "CDSM"))
  expect_identical(vapply(results, function(x) x$vertical_datum, character(1)),
    c("EGM2008", "NAVD88", "CGVD28:2010", "CGVD28:2010"))
  expect_identical(vapply(results, function(x) x$resolution_x, numeric(1)),
    c(2, 1, 0.75, 0.75))
  expect_identical(vapply(results, function(x) x$resolution_units, character(1)),
    c("m", "m", "arcsec", "arcsec"))
  expect_identical(
    get_elevation(55.1234, -120.1234, source = "cdem", details = FALSE),
    994
  )
})

test_that("ArcticDEM requests only the mosaic value and uses bounded retries", {
  request <- .elevation_arcticdem_request(lat = 64, lon = -135)
  query <- httr2::url_parse(request$url)$query
  expect_identical(query$returnCatalogItems, "false")
  expect_identical(query$returnPixelValues, "false")
  expect_equal(request$policies$retry_max_tries, 2)
  expect_true(request$policies$retry_on_failure)
  transient <- request$policies$retry_is_transient
  expect_true(transient(elevation_test_response(status = 504)))
  expect_false(transient(elevation_test_response(status = 403)))
  expect_false(transient(elevation_test_response(
    status = 429, headers = list("Retry-After" = "60")
  )))
})

test_that("get_elevation tries the next provider on HTTP errors or no data", {
  urls <- character()
  httr2::local_mocked_responses(function(req) {
    urls <<- c(urls, req$url)
    switch(
      length(urls),
      elevation_test_response(status = 504),
      elevation_test_response('{"value":-1000000}'),
      elevation_test_response('{"altitude":994}'),
      stop("Unexpected fourth request")
    )
  })
  result <- get_elevation(55.1234, -120.1234)
  expect_identical(result$source, "CDEM")
  expect_identical(result$elevation, 994)
  expect_identical(vapply(urls, function(url) httr2::url_parse(url)$path,
    character(1), USE.NAMES = FALSE),
    c("/arcgis/rest/services/arcticdem_latest/ImageServer/identify",
      "/v1/json", "/services/elevation/cdem/altitude"))
})

test_that("unavailable elevations keep a consistent result shape", {
  httr2::local_mocked_responses(function(req) {
    if (grepl("ImageServer/identify", req$url, fixed = TRUE)) {
      return(elevation_test_response('{"value":"NoData"}'))
    }
    if (grepl("/cdem/altitude", req$url, fixed = TRUE)) {
      return(elevation_test_response('{"altitude":null}'))
    }
    elevation_test_response(status = 403)
  })
  expect_identical(
    get_elevation(55.1234, -120.1234),
    list(
      elevation = NA_real_,
      elevation_units = "m",
      source = NA_character_,
      resolution_x = NA_real_,
      resolution_y = NA_real_,
      resolution_units = NA_character_,
      vertical_datum = NA_character_
    )
  )
  expect_identical(get_elevation(55.1234, -120.1234, details = FALSE), NA_real_)
})

test_that("CDSM is skipped outside its northern coverage limit", {
  requests <- 0L
  httr2::local_mocked_responses(function(req) {
    requests <<- requests + 1L
    elevation_test_response('{"altitude":995.284}')
  })
  expect_identical(get_elevation(60, -120, source = "cdsm", details = FALSE), NA_real_)
  expect_identical(requests, 0L)
})

test_that("public elevation providers answer known coverage points", {
  skip_if(Sys.getenv("AQUACACHE_TEST_ELEVATION_LIVE") != "true",
    "Set AQUACACHE_TEST_ELEVATION_LIVE=true to probe public elevation APIs")
  points <- list(
    arcticdem = c(65.12345, -130.12345),
    usgs = c(35, -100),
    cdem = c(55.1234, -120.1234),
    cdsm = c(55.1234, -120.1234)
  )
  for (source in names(points)) {
    point <- points[[source]]
    result <- get_elevation(point[1], point[2], source = source, details = FALSE)
    expect_true(is.finite(result), info = source)
  }
})
