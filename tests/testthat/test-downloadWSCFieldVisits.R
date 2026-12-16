# No network or database: WSC pages and AquaCache lookups are mocked.

wsc_page <- function(body) {
  structure(list(body = body), class = "wsc_test_page")
}

wsc_visit_page <- function(zone = "PST") {
  wsc_page(paste0(
    "<html><table><thead><tr><th>Date ( ", zone, " )</th><th>Water Level (m)</th>",
    "<th>Discharge (m3/s)</th><th>Deviation (%)</th><th>Curve Number</th>",
    "<th>Approval</th><th>Details</th><th>Control Remarks</th>",
    "<th>Activity Remarks</th></tr></thead><tbody>",
    "<tr><td>2026-08-05 11:05:00</td><td>4.222</td><td>1,480</td><td>-1.04</td>",
    "<td>7.00</td><td>Provisional</td>",
    "<td>width = 189 ( m ) area = 810 ( m 2 ) velocity = 1.83 ( m/s )</td>",
    "<td>Clear</td><td></td></tr>",
    "<tr><td>2026-08-05 09:45:00</td><td>4.225</td><td></td><td></td><td></td>",
    "<td>Provisional</td><td></td><td></td><td></td></tr>",
    "<tr><td>2026-05-06 15:13:00</td><td>2.599</td><td></td><td></td><td></td>",
    "<td>Approved</td><td></td><td></td><td></td></tr>",
    "</tbody></table></html>"
  ))
}

mock_wsc_lookups <- function(env = parent.frame()) {
  local_mocked_bindings(
    .wsc_ac_ids = function(con) {
      list(flow = 1L, level = 2L, media = 3L, wsc = 4L, approved = 5L, provisional = 6L)
    },
    .ac_wsc_locations = function(con, stations) {
      known <- data.frame(station = "09AH001", location_id = 80L)
      known[known$station %in% stations, ]
    },
    .package = "AquaCache",
    .env = env
  )
}

mock_wsc_visits <- function(env = parent.frame()) {
  local_mocked_bindings(
    .wsc_get = function(session, path, query = list()) wsc_visit_page(),
    .package = "AquaCache",
    .env = env
  )
  local_mocked_bindings(
    resp_body_string = function(resp, ...) resp$body,
    .package = "httr2",
    .env = env
  )
  downloadWSCFieldVisits("09AH001", session = list())
}

test_that("WSC field visits are parsed and converted to UTC", {
  visits <- mock_wsc_visits()

  expect_equal(nrow(visits), 3L)
  expect_equal(
    visits$datetime[1],
    as.POSIXct("2026-08-05 19:05:00", tz = "UTC")
  )
  expect_equal(visits$discharge_m3s, c(1480, NA, NA))
  expect_equal(visits$width_m[1], 189)
  expect_equal(visits$area_m2[1], 810)
  expect_equal(visits$velocity_ms[1], 1.83)
})

test_that("WSC rows within two hours become one field visit", {
  visits <- mock_wsc_visits()
  mock_wsc_lookups()

  result <- wscFieldVisitsToAC(
    visits,
    con = NULL,
    collection_method_id = 1L,
    sample_type_id = 1L,
    result_type_id = 1L
  )

  fv <- result$field_visits[order(result$field_visits$start_datetime), ]
  expect_equal(nrow(fv), 2L)
  expect_true(is.na(fv$end_datetime[1]))
  expect_equal(fv$start_datetime[2], as.POSIXct("2026-08-05 17:45:00", tz = "UTC"))
  expect_equal(fv$end_datetime[2], as.POSIXct("2026-08-05 19:05:00", tz = "UTC"))

  expect_length(result$samples, 3L)
  measured <- result$samples[[1]]
  expect_equal(measured$sample$external_sample_id, "WSC-FV-09AH001-20260805T190500Z")
  expect_equal(measured$results$parameter_id, c(1L, 2L))
  expect_equal(measured$results$approval_type_id, c(6L, 6L))
  expect_equal(result$samples[[2]]$results$parameter_id, 2L)
  expect_equal(result$samples[[3]]$results$approval_type_id, 5L)

  xs <- result$cross_sections
  expect_equal(nrow(xs), 1L)
  expect_equal(xs$discharge_m3_s, 1480)
  expect_equal(xs$source_measurement_id, measured$sample$external_sample_id)
  expect_equal(xs$visit_key, measured$visit_key)
})

test_that("stations without an AquaCache location warn and stay unmatched", {
  visits <- mock_wsc_visits()
  visits$station <- "09ZZ999"
  mock_wsc_lookups()

  expect_warning(xs <- wscCrossSectionsToAC(visits, con = NULL), "09ZZ999")
  expect_true(is.na(xs$location_id))
})

test_that("WSC rating curves keep their source id and do not overlap", {
  mock_wsc_lookups()
  local_mocked_bindings(
    dbGetQuery = function(con, statement, ...) {
      columns <- c(
        "location_id", "input_parameter_id", "output_parameter_id", "valid_from",
        "valid_to", "offset_value", "approval", "description", "notes",
        "source_system", "source_curve_id"
      )
      data.frame(
        table_name = c(rep("rating_curves", length(columns)), rep("rating_curve_points", 2L)),
        column_name = c(columns, "input_value", "output_value")
      )
    },
    .package = "DBI"
  )
  switch_time <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  rc <- list(
    curves = data.frame(
      station = "09AH001",
      curve = c("6.00", "7.00"),
      valid_from = c(as.POSIXct("2020-01-01", tz = "UTC"), switch_time),
      valid_to = c(switch_time, as.POSIXct(NA, tz = "UTC"))
    ),
    points = data.frame(
      station = "09AH001", curve = "7.00", input_value = 1, output_value = 10
    ),
    measurements = NULL,
    utc_offset_hours = 8
  )

  result <- wscRatingCurvesToAC(rc, con = NULL)
  curves <- result$rating_curves

  expect_equal(curves$source_system, rep("WSC wateroffice", 2L))
  expect_equal(curves$source_curve_id, c("6.00", "7.00"))
  expect_equal(curves$valid_from[2], switch_time + 8 * 3600)
  expect_lt(as.numeric(curves$valid_to[1]), as.numeric(curves$valid_from[2]))
  expect_true(is.na(curves$valid_to[2]))
  expect_equal(nrow(result$rating_curve_points), 1L)
})

test_that("the WSC field visit arguments can be registered", {
  schema <- list(
    schema_version = 1L,
    arguments = list(
      sourceAdapterArgument("stations", "runtime", "WSC station numbers."),
      sourceAdapterArgument("session", "environment", "WSC login.")
    )
  )
  expect_no_error(AquaCache:::validateSourceAdapterArgumentSchema(
    schema,
    source_fx = "downloadWSCFieldVisits"
  ))
})
