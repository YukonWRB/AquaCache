test_that("forecast selections are batched by updater with series-level status", {
  con <- structure(list(), class = "mock_con")
  calls <- 0L
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params) {
      expect_match(statement, "capability.enabled", fixed = TRUE)
      expect_match(statement, "ORDER BY tsa.timeseries_id, tsa.fetch_priority", fixed = TRUE)
      expect_identical(params, list(TRUE, "{10,11,12,13}"))
      data.frame(
        timeseries_id = 10:13,
        timeseries_source_adapter_id = c(104L, 110L, 115L, 121L),
        source_fx = c("ForecastA", "ForecastB", "ForecastC", "ForecastB"),
        forecast_update_fx = c(
          "missingForecastUpdater", rep("updateECCCPrognos", 3L)
        )
      )
    },
    .package = "DBI"
  )
  local_mocked_bindings(
    updateECCCPrognos = function(con, timeseries_ids, assignment_ids) {
      calls <<- calls + 1L
      expect_s3_class(con, "mock_con")
      expect_identical(timeseries_ids, 11:13)
      expect_identical(assignment_ids, c(110L, 115L, 121L))
      data.frame(timeseries_id = c(12L, 11L), rows_downloaded = c(2L, 6L), rows_written = c(0L, 4L))
    },
    .package = "AquaCache"
  )

  result <- getNewContinuousForecasts(con, c(10:13, 12L), active = "all")
  expect_identical(calls, 1L)
  expect_identical(result$state, c("failed", "updated", "no_new_data", "skipped"))
  expect_identical(result$rows_downloaded, c(NA_integer_, 6L, 2L, NA_integer_))
  expect_identical(result$rows_written, c(NA_integer_, 4L, 0L, NA_integer_))
  expect_match(result$message[1L], "missingForecastUpdater")
})

test_that("empty selections return an empty report and invalid IDs are rejected", {
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params) {
      expect_identical(params, list(FALSE, NA_character_))
      data.frame(
        timeseries_id = integer(), timeseries_source_adapter_id = integer(),
        source_fx = character(), forecast_update_fx = character()
      )
    },
    .package = "DBI"
  )
  con <- structure(list(), class = "mock_con")
  expect_identical(nrow(getNewContinuousForecasts(con)), 0L)
  expect_error(getNewContinuousForecasts(con, c("all", "1")), "positive integer")
  expect_error(getNewContinuousForecasts(con, 1.5), "positive integer")
})
