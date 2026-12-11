insert_test_org <- function(con, prefix) {
  suffix <- sample.int(16^7 - 1L, 1L)
  org_name <- paste0(prefix, "_", suffix)
  fields <- DBI::dbListFields(con, DBI::Id(schema = "public", table = "organizations"))
  if ("organization_code" %in% fields) {
    inserted <- DBI::dbGetQuery(
      con,
      "INSERT INTO public.organizations (name, organization_code) VALUES ($1, $2)
       RETURNING organization_id;",
      params = list(org_name, sprintf("T%07X", suffix))
    )
  } else {
    inserted <- DBI::dbGetQuery(
      con,
      "INSERT INTO public.organizations (name) VALUES ($1) RETURNING organization_id;",
      params = list(org_name)
    )
  }
  list(id = inserted$organization_id[1], name = org_name)
}

test_that("splitting a closed annotation gives a point its own instant", {
  point <- as.POSIXct("2025-01-01 10:15:00", tz = "UTC")
  existing <- data.frame(
    grade_id = 1L, timeseries_id = 1L, grade = 10L,
    start_dt = point - 60, end_dt = point + 60
  )
  replacement <- data.frame(
    grade_id = NA_integer_, timeseries_id = 1L, grade = 20L,
    start_dt = point, end_dt = point
  )
  result <- collapse_segments_with_split(
    existing, replacement, "grade", "grade_id", 1L
  )
  result <- result[result$timeseries_id == 1L, ]
  expect_equal(result$grade, c(10L, 20L, 10L))
  expect_identical(
    annotation_timestamp_utc(result$end_dt),
    c("2025-01-01 10:14:59.999999", "2025-01-01 10:15:00", "2025-01-01 10:16:00")
  )
  expect_identical(
    annotation_timestamp_utc(result$start_dt[3]),
    "2025-01-01 10:15:00.000001"
  )
  expect_identical(annotation_covers(point, result$start_dt, result$end_dt),
    c(FALSE, TRUE, FALSE)
  )
  expect_false(segments_identical(
    existing, transform(existing, end_dt = annotation_shift(end_dt, -1L)),
    "grade_id", "grade"
  ))
})

test_that("a protected singleton clips both sides of an imported grade", {
  point <- as.POSIXct("2025-01-01 10:15:00", tz = "UTC")
  result <- clip_segments_around_protected(
    data.frame(start_dt = point - 60, end_dt = point + 60),
    data.frame(start_dt = point, end_dt = point)
  )
  expect_identical(
    annotation_timestamp_utc(result$end_dt[1]), "2025-01-01 10:14:59.999999"
  )
  expect_identical(
    annotation_timestamp_utc(result$start_dt[2]), "2025-01-01 10:15:00.000001"
  )
  expect_false(any(annotation_covers(point, result$start_dt, result$end_dt)))
})

test_that("identical qualifier segments merge without affecting other types", {
  segments <- data.frame(
    qualifier_id = c(NA, 30L, 40L, NA),
    timeseries_id = rep(183L, 4),
    qualifier_type_id = c(18L, 18L, 1L, 1L),
    no_source_update = FALSE,
    start_dt = as.POSIXct(
      c(
        "2024-06-07 07:00:00",
        "2023-09-13 16:00:00",
        "2024-10-19 11:15:00",
        "2025-05-08 08:00:00"
      ),
      tz = "UTC"
    ),
    end_dt = as.POSIXct(
      c(
        "2024-07-31 19:45:00",
        "2025-10-28 12:30:00",
        "2025-01-01 22:00:00",
        "2025-10-28 10:45:00"
      ),
      tz = "UTC"
    )
  )

  result <- reconcile_qualifier_ranges(segments[!is.na(segments$qualifier_id), ],
    segments[is.na(segments$qualifier_id), ], c(2L, 3L), FALSE)

  expect_equal(nrow(result$segments), 3)
  expect_equal(
    sort(result$segments$qualifier_type_id),
    c(1L, 1L, 18L)
  )
  expect_equal(
    result$segments[result$segments$qualifier_type_id == 18L, "qualifier_id"],
    30L
  )
  expect_equal(
    result$segments[result$segments$qualifier_type_id == 18L, "start_dt"],
    as.POSIXct("2023-09-13 16:00:00", tz = "UTC")
  )
  expect_equal(
    result$segments[result$segments$qualifier_type_id == 18L, "end_dt"],
    as.POSIXct("2025-10-28 12:30:00", tz = "UTC")
  )
  expect_length(result$delete_ids, 0)
})

test_that("merging qualifier segments reports redundant existing IDs", {
  segments <- data.frame(
    qualifier_id = c(10L, 11L),
    timeseries_id = rep(183L, 2),
    qualifier_type_id = rep(18L, 2),
    no_source_update = FALSE,
    start_dt = as.POSIXct(
      c("2024-01-01", "2024-03-01"),
      tz = "UTC"
    ),
    end_dt = c(annotation_shift(as.POSIXct("2024-03-01", tz = "UTC"), -1L),
               as.POSIXct("2024-04-01", tz = "UTC"))
  )

  incoming <- transform(segments[1L, ], qualifier_id = NA_integer_, end_dt = segments$end_dt[2L])
  result <- reconcile_qualifier_ranges(segments, incoming, c(1L, 2L), FALSE)

  expect_equal(nrow(result$segments), 1)
  expect_equal(result$segments$qualifier_id, 10L)
  expect_equal(result$delete_ids, 11L)
})

test_that("adjust_qualifier merges a qualifier repeated across rank streams", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))

  DBI::dbExecute(con, "BEGIN;")

  ts_id <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1;"
  )[1, 1]
  qualifier_types <- DBI::dbGetQuery(
    con,
    "SELECT qualifier_type_id
       FROM public.qualifier_types
      WHERE qualifier_type_code NOT IN ('UNK', 'UNS')
      ORDER BY qualifier_type_id
      LIMIT 3;"
  )$qualifier_type_id

  expect_length(qualifier_types, 3)
  qualifier_a <- qualifier_types[1]
  qualifier_b <- qualifier_types[2]
  qualifier_c <- qualifier_types[3]

  DBI::dbExecute(
    con,
    "INSERT INTO continuous.qualifiers
       (timeseries_id, qualifier_type_id, start_datetime, end_datetime)
     VALUES
       ($1, $2, '2099-01-01 00:00:00+00', '2099-01-10 00:00:00+00'),
       ($1, $3, '2099-01-01 00:00:00+00', '2099-01-10 00:00:00+00'),
       ($1, $4, '2099-01-01 00:00:00+00', '2099-01-10 00:00:00+00');",
    params = list(ts_id, qualifier_a, qualifier_b, qualifier_c)
  )

  update_data <- data.frame(
    datetime = as.POSIXct(
      c(
        "2099-01-02 00:00:00",
        "2099-01-03 00:00:00",
        "2099-01-04 00:00:00",
        "2099-01-05 00:00:00"
      ),
      tz = "UTC"
    ),
    qualifier = c(
      qualifier_c,
      qualifier_b,
      paste(qualifier_a, qualifier_b, sep = ","),
      paste(qualifier_a, qualifier_b, sep = ",")
    )
  )

  expect_warning(
    adjust_qualifier(con, ts_id, update_data),
    NA
  )

  qualifier_b_out <- DBI::dbGetQuery(
    con,
    "SELECT start_datetime AS start_dt, end_datetime AS end_dt
       FROM continuous.qualifiers
      WHERE timeseries_id = $1
        AND qualifier_type_id = $2
        AND start_datetime >= '2099-01-01 00:00:00+00'
        AND end_datetime <= '2099-01-10 00:00:00+00'
      ORDER BY start_dt;",
    params = list(ts_id, qualifier_b)
  )

  expect_equal(nrow(qualifier_b_out), 1)
  expect_equal(
    qualifier_b_out$start_dt,
    as.POSIXct("2099-01-01 00:00:00", tz = "UTC")
  )
  expect_equal(
    qualifier_b_out$end_dt,
    as.POSIXct("2099-01-10 00:00:00", tz = "UTC")
  )

  qualifier_a_out <- DBI::dbGetQuery(
    con,
    "SELECT start_datetime AS start_dt, end_datetime AS end_dt
       FROM continuous.qualifiers
      WHERE timeseries_id = $1
        AND qualifier_type_id = $2
        AND start_datetime >= '2099-01-01 00:00:00+00'
        AND end_datetime <= '2099-01-10 00:00:00+00'
      ORDER BY start_dt;",
    params = list(ts_id, qualifier_a)
  )

  expect_equal(nrow(qualifier_a_out), 1)
  expect_equal(
    qualifier_a_out$start_dt,
    as.POSIXct("2099-01-01 00:00:00", tz = "UTC")
  )
  expect_equal(
    qualifier_a_out$end_dt,
    as.POSIXct("2099-01-10 00:00:00", tz = "UTC")
  )

  ids_after_first_adjustment <- DBI::dbGetQuery(
    con,
    "SELECT qualifier_id, qualifier_type_id, start_datetime AS start_dt, end_datetime AS end_dt
       FROM continuous.qualifiers
      WHERE timeseries_id = $1
        AND start_datetime >= '2099-01-01 00:00:00+00'
        AND end_datetime <= '2099-01-10 00:00:00+00'
      ORDER BY qualifier_type_id, start_dt, end_dt;",
    params = list(ts_id)
  )

  expect_warning(
    adjust_qualifier(con, ts_id, update_data),
    NA
  )

  ids_after_second_adjustment <- DBI::dbGetQuery(
    con,
    "SELECT qualifier_id, qualifier_type_id, start_datetime AS start_dt, end_datetime AS end_dt
       FROM continuous.qualifiers
      WHERE timeseries_id = $1
        AND start_datetime >= '2099-01-01 00:00:00+00'
        AND end_datetime <= '2099-01-10 00:00:00+00'
      ORDER BY qualifier_type_id, start_dt, end_dt;",
    params = list(ts_id)
  )

  expect_equal(
    ids_after_second_adjustment,
    ids_after_first_adjustment
  )
})

test_that("grade and approval writers give known codes precedence over protected placeholders", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))
  DBI::dbExecute(con, "BEGIN")
  tsid <- DBI::dbGetQuery(con, "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1")$timeseries_id
  t0 <- as.POSIXct("2099-06-01", tz = "UTC")

  for (kind in c("grade", "approval")) {
    adjust <- get(paste0("adjust_", kind))
    type <- paste0(kind, "_type_id")
    code <- paste0(kind, "_type_code")
    data <- data.frame(datetime = t0 + c(0, 2), code = "UNK", no_source_update = TRUE)
    names(data)[2L] <- kind
    adjust(con, tsid, data)
    data <- data.frame(datetime = t0 + 1, code = "A")
    names(data)[2L] <- kind
    adjust(con, tsid, data, source_update = TRUE)
    data[[kind]] <- "UNS"
    adjust(con, tsid, data, source_update = TRUE)
    rows <- DBI::dbGetQuery(con, sprintf(
      "SELECT %s AS code, start_datetime, end_datetime, no_source_update
       FROM continuous.%ss JOIN public.%s_types USING (%s)
       WHERE timeseries_id = $1 AND start_datetime <= $3 AND end_datetime >= $2
       ORDER BY start_datetime", code, kind, kind, type
    ), params = list(tsid, t0, t0 + 2))
    expect_identical(rows$code, c("UNK", "A", "UNK"))
    expect_identical(rows$no_source_update, c(TRUE, FALSE, TRUE))
    expect_equal(rows$start_datetime, c(t0, t0 + 1, annotation_shift(t0 + 1, 1L)))
    expect_equal(rows$end_datetime, c(annotation_shift(t0 + 1, -1L), t0 + 1, t0 + 2))
  }
})

test_that("adjust_owner maps organization names and updates owner segments", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))

  DBI::dbExecute(con, "BEGIN;")

  ts_id <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1;"
  )[1, 1]

  org_a <- insert_test_org(con, "owner_test_a")
  org_b <- insert_test_org(con, "owner_test_b")

  DBI::dbExecute(
    con,
    sprintf(
      paste0(
        "INSERT INTO continuous.owners (timeseries_id, organization_id, start_datetime, end_datetime) VALUES ",
        "(%d, %d, '2099-01-01 00:00:00+00', '2099-01-03 23:59:59.999999+00'),",
        "(%d, %d, '2099-01-04 00:00:00+00', '2099-01-10 00:00:00+00');"
      ),
      ts_id,
      org_a$id,
      ts_id,
      org_b$id
    )
  )

  update_data <- data.frame(
    datetime = as.POSIXct(
      c(
        "2099-01-01 00:00:00",
        "2099-01-02 00:00:00",
        "2099-01-03 00:00:00",
        "2099-01-04 00:00:00"
      ),
      tz = "UTC"
    ),
    owner = c(org_a$name, org_a$name, org_b$name, org_b$name),
    stringsAsFactors = FALSE
  )

  adjust_owner(con, ts_id, update_data)

  owners_out <- DBI::dbGetQuery(
    con,
    sprintf(
      paste0(
        "SELECT organization_id, start_datetime::text AS start_dt, end_datetime::text AS end_dt ",
        "FROM continuous.owners WHERE timeseries_id = %d ",
        "AND start_datetime >= '2099-01-01 00:00:00+00' ",
        "AND end_datetime <= '2099-01-10 00:00:00+00' ORDER BY start_dt;"
      ),
      ts_id
    )
  )

  expect_equal(nrow(owners_out), 2)
  expect_equal(owners_out$organization_id, c(org_a$id, org_b$id))
  expect_equal(
    owners_out$start_dt,
    c("2099-01-01 00:00:00+00", "2099-01-03 00:00:00+00")
  )
  expect_equal(
    owners_out$end_dt,
    c("2099-01-02 23:59:59.999999+00", "2099-01-10 00:00:00+00")
  )
})

test_that("an invalid annotation is rejected inside the writer's savepoint", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))
  dbTransBegin(con)
  tsid <- DBI::dbGetQuery(con, "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1")$timeseries_id
  datetime <- as.POSIXct("2099-07-01", tz = "UTC")
  adjust_grade(con, tsid, data.frame(datetime = datetime, grade = "A"))
  expect_error(write_annotations(con, tsid, "grades", function() {
    DBI::dbExecute(con,
      "INSERT INTO continuous.grades (timeseries_id, grade_type_id, start_datetime, end_datetime)
       SELECT $1, grade_type_id, $2, $2 FROM public.grade_types WHERE grade_type_code = 'UNK'",
      params = list(tsid, annotation_db_timestamp(datetime)))
    TRUE
  }), "grades_no_overlap")
  remaining <- DBI::dbGetQuery(con,
    "SELECT grade_type_code FROM continuous.grades JOIN public.grade_types USING (grade_type_id)
     WHERE timeseries_id = $1 AND start_datetime = $2",
    params = list(tsid, annotation_db_timestamp(datetime)))
  expect_identical(remaining$grade_type_code, "A")
})

test_that("adjust_contributor accepts date column and delete removes later segments", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))

  DBI::dbExecute(con, "BEGIN;")

  ts_id <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1;"
  )[1, 1]

  org_a <- insert_test_org(con, "contrib_test_a")
  org_b <- insert_test_org(con, "contrib_test_b")

  DBI::dbExecute(
    con,
    sprintf(
      paste0(
        "INSERT INTO continuous.contributors (timeseries_id, organization_id, start_datetime, end_datetime) VALUES ",
        "(%d, %d, '2099-02-01 00:00:00+00', '2099-02-02 23:59:59.999999+00'),",
        "(%d, %d, '2099-02-03 00:00:00+00', '2099-02-10 00:00:00+00');"
      ),
      ts_id,
      org_a$id,
      ts_id,
      org_b$id
    )
  )

  update_data <- data.frame(
    date = as.Date(c("2099-02-02", "2099-02-03", "2099-02-04")),
    contributor = c(org_a$name, org_a$name, org_a$name),
    stringsAsFactors = FALSE
  )

  adjust_contributor(con, ts_id, update_data, delete = TRUE)

  contributors_out <- DBI::dbGetQuery(
    con,
    sprintf(
      paste0(
        "SELECT organization_id, start_datetime::text AS start_dt, end_datetime::text AS end_dt ",
        "FROM continuous.contributors WHERE timeseries_id = %d ",
        "AND start_datetime >= '2099-02-01 00:00:00+00' ",
        "AND end_datetime <= '2099-02-10 00:00:00+00' ORDER BY start_dt;"
      ),
      ts_id
    )
  )

  expect_equal(nrow(contributors_out), 2)
  expect_equal(contributors_out$organization_id, c(org_a$id, org_b$id))
  expect_equal(
    contributors_out$start_dt,
    c("2099-02-01 00:00:00+00", "2099-02-04 00:00:00.000001+00")
  )
  expect_equal(
    contributors_out$end_dt,
    c("2099-02-04 00:00:00+00", "2099-02-10 00:00:00+00")
  )
})

test_that("adjust_grade splits an existing contiguous period when inserting a mid-period grade", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))

  DBI::dbExecute(con, "BEGIN;")

  ts_id <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id FROM continuous.timeseries ORDER BY timeseries_id LIMIT 1;"
  )[1, 1]

  grade_types <- DBI::dbGetQuery(
    con,
    "SELECT grade_type_id FROM public.grade_types WHERE grade_type_code NOT IN ('UNK', 'UNS') ORDER BY grade_type_id LIMIT 2;"
  )

  expect_gte(nrow(grade_types), 2)

  old_grade <- grade_types$grade_type_id[1]
  new_grade <- grade_types$grade_type_id[2]

  DBI::dbExecute(
    con,
    sprintf(
      paste0(
        "INSERT INTO continuous.grades (timeseries_id, grade_type_id, start_datetime, end_datetime) VALUES ",
        "(%d, %d, '2099-01-01 00:00:00+00', '2099-04-01 00:00:00+00');"
      ),
      ts_id,
      old_grade
    )
  )

  update_data <- data.frame(
    datetime = as.POSIXct(
      c("2099-02-01 00:00:00", "2099-02-15 00:00:00", "2099-03-01 00:00:00"),
      tz = "UTC"
    ),
    grade = c(new_grade, new_grade, new_grade)
  )

  adjust_grade(con, ts_id, update_data)

  grades_out <- DBI::dbGetQuery(
    con,
    sprintf(
      paste0(
        "SELECT grade_type_id, start_datetime::text AS start_dt, end_datetime::text AS end_dt ",
        "FROM continuous.grades WHERE timeseries_id = %d ",
        "AND start_datetime >= '2099-01-01 00:00:00+00' ",
        "AND end_datetime <= '2099-04-01 00:00:00+00' ORDER BY start_dt;"
      ),
      ts_id
    )
  )

  expect_equal(nrow(grades_out), 3)
  expect_equal(grades_out$grade_type_id, c(old_grade, new_grade, old_grade))
  expect_equal(
    grades_out$start_dt,
    c(
      "2099-01-01 00:00:00+00",
      "2099-02-01 00:00:00+00",
      "2099-03-01 00:00:00.000001+00"
    )
  )
  expect_equal(
    grades_out$end_dt,
    c(
      "2099-01-31 23:59:59.999999+00",
      "2099-03-01 00:00:00+00",
      "2099-04-01 00:00:00+00"
    )
  )
})


# Tests for adjust_notes
test_that("adjust_note validates explicit note intervals before connecting", {
  expect_error(
    adjust_note(
      NULL,
      1L,
      data.frame(
        note = "",
        start_datetime = as.POSIXct("2026-01-01", tz = "UTC"),
        end_datetime = as.POSIXct("2026-01-02", tz = "UTC")
      )
    ),
    "non-blank text"
  )

  expect_error(
    adjust_note(
      NULL,
      1L,
      data.frame(
        note = "Range is reversed",
        start_datetime = as.POSIXct("2026-01-02", tz = "UTC"),
        end_datetime = as.POSIXct("2026-01-01", tz = "UTC")
      )
    ),
    "start_datetime <= end_datetime",
    fixed = TRUE
  )

  expect_error(
    adjust_note(
      NULL,
      1L,
      data.frame(
        note_id = 1.5,
        note = "Invalid identifier",
        start_datetime = as.POSIXct("2026-01-01", tz = "UTC"),
        end_datetime = as.POSIXct("2026-01-02", tz = "UTC")
      )
    ),
    "positive integer",
    fixed = TRUE
  )
})

test_that("adjust_note inserts a validated explicit interval", {
  statements <- character()
  select_params <- NULL
  fake_db_get_query <- function(conn, statement, params = NULL, ...) {
    statements <<- c(statements, statement)
    if (grepl("SELECT note_id", statement, fixed = TRUE)) {
      select_params <<- params
      return(data.frame(
        note_id = integer(),
        note = character(),
        start_datetime = as.POSIXct(character(), tz = "UTC"),
        end_datetime = as.POSIXct(character(), tz = "UTC"),
        no_source_update = logical()
      ))
    }
    data.frame(note_id = 101L)
  }
  fake_db_execute <- function(conn, statement, params = NULL, ...) {
    statements <<- c(statements, statement)
    1L
  }

  inserted_id <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      adjust_note(
        structure(list(), class = "test_connection"),
        17L,
        data.frame(
          note = "Ice affected",
          start_datetime = as.POSIXct("2026-01-01", tz = "UTC"),
          end_datetime = as.POSIXct("2026-01-15", tz = "UTC")
        )
      ),
      dbGetQuery = fake_db_get_query,
      dbExecute = fake_db_execute,
      .package = "DBI"
    ),
    dbTransBegin = function(con) TRUE,
    .package = "AquaCache"
  )

  expect_identical(inserted_id, 101L)
  expect_length(select_params, 2L)
  expect_false(any(grepl("ANY(", statements, fixed = TRUE)))
  expect_true(any(grepl(
    "INSERT INTO continuous.notes",
    statements,
    fixed = TRUE
  )))
  expect_true(any(grepl("COMMIT", statements, fixed = TRUE)))
})


# Database-backed tests
test_that("adjust_note inserts overlapping notes and updates by note_id", {
  con <- connect_test()
  on.exit(cleanup_postgres_session(con))

  DBI::dbExecute(con, "BEGIN;")
  ts_id <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id
       FROM continuous.timeseries
      ORDER BY timeseries_id
      LIMIT 1"
  )$timeseries_id[[1L]]

  inserted_ids <- adjust_note(
    con,
    ts_id,
    data.frame(
      note = c("Ice affected", "Sensor inspection"),
      start_datetime = as.POSIXct(
        c("2099-01-01", "2099-01-05"),
        tz = "UTC"
      ),
      end_datetime = as.POSIXct(
        c("2099-01-10", "2099-01-06"),
        tz = "UTC"
      )
    )
  )

  expect_length(inserted_ids, 2L)
  expect_true(all(!is.na(inserted_ids)))

  updated_ids <- adjust_note(
    con,
    ts_id,
    data.frame(
      note_id = inserted_ids[[1L]],
      note = "Ice affected; interpret cautiously",
      start_datetime = as.POSIXct("2099-01-01", tz = "UTC"),
      end_datetime = as.POSIXct("2099-01-12", tz = "UTC"),
      no_source_update = TRUE
    )
  )

  expect_identical(updated_ids, inserted_ids[[1L]])
  notes <- DBI::dbGetQuery(
    con,
    "SELECT note, no_source_update
       FROM continuous.notes
      WHERE note_id = $1",
    params = list(inserted_ids[[1L]])
  )
  expect_identical(notes$note, "Ice affected; interpret cautiously")
  expect_true(notes$no_source_update)
})
