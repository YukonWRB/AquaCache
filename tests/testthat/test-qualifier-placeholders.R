test_that("qualifier values resolve independently and distinct instants stay distinct", {
  expect_identical(
    annotation_type_ids(
      c(NA, "ICE", "002", "missing"),
      1:3,
      c("UNK", "UNS", "ICE")
    ),
    c(2L, 3L, 2L, 1L)
  )
  datetime <- as.POSIXct(
    c("2026-11-01 08:15:00", "2026-11-01 09:15:00"),
    tz = "UTC"
  )
  attr(datetime, "tzone") <- "America/Vancouver"
  incoming <- data.frame(
    datetime = datetime[c(1L, 2L, 2L)],
    qualifier = c(1L, 1L, 3L),
    rank = c(1L, 1L, 2L)
  )
  preferred <- annotation_prefer_input(
    incoming,
    "qualifier",
    c(1L, 2L),
    qualifiers = TRUE
  )
  expect_equal(preferred$datetime, datetime)
  expect_identical(preferred$qualifier, c(1L, 3L))
})

test_that("final known qualifier ranges trim protected and incoming placeholders", {
  t0 <- as.POSIXct("2026-01-01", tz = "UTC")
  existing <- data.frame(
    qualifier_id = 1L,
    timeseries_id = 1L,
    qualifier_type_id = 2L,
    start_dt = t0,
    end_dt = t0 + 10,
    no_source_update = TRUE
  )
  incoming <- rbind(
    transform(
      existing,
      qualifier_id = NA_integer_,
      qualifier_type_id = 3L,
      start_dt = t0 + 3,
      end_dt = t0 + 7,
      no_source_update = FALSE
    ),
    transform(
      existing,
      qualifier_id = NA_integer_,
      qualifier_type_id = 1L,
      start_dt = t0 + 1,
      end_dt = t0 + 9,
      no_source_update = FALSE
    )
  )
  plan <- reconcile_qualifier_ranges(existing, incoming, c(1L, 2L), TRUE)
  known <- plan$segments[plan$segments$qualifier_type_id == 3L, ]
  retained <- plan$segments[plan$segments$no_source_update, ]
  expect_identical(plan$override_protected_ids, 1L)
  expect_equal(known$start_dt, t0 + 3)
  expect_equal(known$end_dt, t0 + 7)
  expect_equal(retained$start_dt, c(t0, annotation_shift(t0 + 7, 1L)))
  expect_equal(retained$end_dt, c(annotation_shift(t0 + 3, -1L), t0 + 10))
  expect_identical(retained$qualifier_id, c(1L, NA_integer_))
  expect_false(any(plan$segments$qualifier_type_id == 1L))
})

test_that("sync placeholder coverage preserves an existing known qualifier", {
  t0 <- as.POSIXct("2026-01-01", tz = "UTC")
  existing <- data.frame(
    qualifier_id = 1L,
    timeseries_id = 1L,
    qualifier_type_id = 3L,
    start_dt = t0 + 3,
    end_dt = t0 + 5,
    no_source_update = FALSE
  )
  incoming <- transform(
    existing,
    qualifier_id = NA_integer_,
    qualifier_type_id = 1L,
    start_dt = t0,
    end_dt = t0 + 8
  )
  plan <- reconcile_qualifier_ranges(
    existing,
    incoming,
    c(1L, 2L),
    TRUE,
    sync_delete_ids = 1L
  )
  expect_equal(
    plan$segments[plan$segments$qualifier_type_id == 3L, ],
    existing,
    ignore_attr = TRUE
  )
  placeholders <- plan$segments[plan$segments$qualifier_type_id == 1L, ]
  expect_equal(placeholders$start_dt, c(t0, annotation_shift(t0 + 5, 1L)))
  expect_equal(placeholders$end_dt, c(annotation_shift(t0 + 3, -1L), t0 + 8))
})
