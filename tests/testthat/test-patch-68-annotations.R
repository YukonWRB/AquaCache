test_that("Patch 68 translates only the annotation range identifiers", {
  con <- list()
  qc_con <- con
  attr(qc_con, "AquaCache.patch68") <- TRUE
  sql <- paste(
    "SELECT a.start_datetime AS start_dt, a.end_datetime AS end_dt",
    "FROM continuous.approvals a WHERE a.start_datetime <= $1",
    "AND a.end_datetime >= $2 ORDER BY a.start_datetime"
  )
  expect_identical(annotation_range_sql(con, sql), sql)
  expect_identical(
    annotation_range_sql(qc_con, sql),
    paste(
      "SELECT a.start_dt AS start_dt, a.end_dt AS end_dt",
      "FROM continuous.approvals a WHERE a.start_dt <= $1",
      "AND a.end_dt >= $2 ORDER BY a.start_dt"
    )
  )
})

test_that("Patch 68 inserts and extends ranges using the same transaction", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con), add = TRUE)
  DBI::dbBegin(con)
  DBI::dbExecute(con, "CREATE TEMP TABLE patch68_ranges (
    qualifier_id serial PRIMARY KEY, timeseries_id integer, qualifier_type_id integer,
    start_dt timestamptz, end_dt timestamptz, no_source_update boolean
  ) ON COMMIT DROP")
  qc_con <- con
  attr(qc_con, "AquaCache.patch68") <- TRUE
  write_ranges <- function(old, new) {
    reconcile_segment_changes(
      qc_con, "pg_temp.patch68_ranges", "qualifier_id",
      "qualifier_type_id", "qualifier_type_id", old, new,
      protection_col = "no_source_update", source_update = TRUE
    )
  }
  read_ranges <- function() DBI::dbGetQuery(con, "SELECT * FROM pg_temp.patch68_ranges")
  start <- as.POSIXct("2020-01-01", tz = "UTC")
  row <- data.frame(
    qualifier_id = NA_integer_, timeseries_id = 1L, qualifier_type_id = 2L,
    start_dt = start, end_dt = start + 60, no_source_update = FALSE
  )
  expect_true(write_ranges(read_ranges(), row))
  old <- read_ranges()
  expect_equal(nrow(old), 1L)
  expect_true(write_ranges(old, transform(old, end_dt = start + 120)))
  expect_equal(as.numeric(read_ranges()$end_dt), as.numeric(start) + 120)
  expect_null(attr(con, "AquaCache.patch68"))
})
