test_that("addNewContinuous inserts and overwrites data.table measurements", {
  con <- connect_test()
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = TRUE)

  tsid <- DBI::dbGetQuery(
    con,
    "SELECT t.timeseries_id
     FROM continuous.timeseries t
     JOIN continuous.measurements_continuous mc
       ON mc.timeseries_id = t.timeseries_id
     WHERE t.timeseries_type = 'basic'
     GROUP BY t.timeseries_id
     LIMIT 1"
  )[[1]]
  if (is.na(tsid)) {
    testthat::skip("No timeseries data available for addNewContinuous test.")
  }

  last_row <- DBI::dbGetQuery(
    con,
    "SELECT datetime, value, period FROM continuous.measurements_continuous WHERE timeseries_id = $1 ORDER BY datetime DESC LIMIT 1",
    params = list(tsid)
  )
  if (nrow(last_row) == 0) {
    testthat::skip(
      "No continuous measurements available for the test timeseries."
    )
  }

  new_datetime <- last_row$datetime + lubridate::dhours(1)
  df <- data.table::data.table(
    datetime = new_datetime + lubridate::dhours(0:5),
    value = last_row$value + seq_len(6) * 0.123
  )
  if (!is.na(last_row$period)) {
    df$period <- rep(last_row$period, nrow(df))
  }
  expect_true(data.table::is.data.table(df))

  active <- dbTransBegin(con)
  on.exit(DBI::dbExecute(con, "ROLLBACK;"), add = TRUE, after = FALSE)

  expect_no_warning(addNewContinuous(tsid, df, con = con, overwrite = "no"))
  expect_true(data.table::is.data.table(df))

  inserted <- DBI::dbGetQuery(
    con,
    "SELECT COUNT(*) FROM continuous.measurements_continuous
     WHERE timeseries_id = $1
       AND datetime >= $2
       AND datetime < $2 + INTERVAL '6 hours'",
    params = list(tsid, new_datetime)
  )[[1]]
  expect_equal(inserted, 6)

  replacement <- df
  replacement$value <- replacement$value + 1
  expect_no_warning(addNewContinuous(
    tsid,
    replacement,
    con = con,
    overwrite = "conflict"
  ))

  overwritten <- DBI::dbGetQuery(
    con,
    "
    SELECT value
    FROM continuous.measurements_continuous
    WHERE timeseries_id = $1 AND datetime = $2
    ",
    params = list(tsid, new_datetime)
  )
  expect_equal(nrow(overwritten), 1L)
  expect_equal(overwritten$value[[1]], replacement$value[[1]])

  audit_actions <- DBI::dbGetQuery(
    con,
    "
    SELECT action, count(*) AS n
    FROM audit.measurements_continuous_log
    WHERE transaction_id = txid_current()
      AND timeseries_id = $1
      AND measurement_datetime = $2
    GROUP BY action
    ",
    params = list(tsid, new_datetime)
  )
  expect_equal(audit_actions$action, "UPDATE")
  expect_equal(as.numeric(audit_actions$n), 1)
})

test_that("addNewContinuous errors when datetime is missing", {
  testthat::skip_on_cran()

  con <- connect_test()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tsid <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id
     FROM continuous.timeseries
     WHERE timeseries_type = 'basic'
     LIMIT 1"
  )[[1]]
  if (is.na(tsid)) {
    testthat::skip("No timeseries data available for addNewContinuous test.")
  }
  input <- data.frame(value = 1)
  expect_error(
    addNewContinuous(
      tsid,
      input,
      con = con
    ),
    "must contain a column named 'datetime'"
  )
  expect_false(data.table::is.data.table(input))
})

test_that("addNewContinuous rejects compound timeseries", {
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params = NULL, ...) {
      data.frame(
        timeseries_id = params[[1]],
        timeseries_type = "compound"
      )
    },
    .package = "DBI"
  )

  expect_error(
    addNewContinuous(
      9001L,
      data.frame(
        datetime = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
        value = 1
      ),
      con = structure(list(), class = "mock_con")
    ),
    "only be added to basic timeseries"
  )
})
