test_that("shared makes and explicit slot states work in testdb", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_INSTRUMENT_CATALOGUES") != "true",
    "Patch 74 testdb opt-in required"
  )
  con <- AquaConnect(
    name = "testdb",
    host = Sys.getenv("aquacacheTestHost", "127.0.0.1"),
    check = FALSE,
    silent = TRUE
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  stopifnot(
    DBI::dbGetQuery(con, "SELECT current_database()")[[1L]][[1L]] == "testdb"
  )
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), after = FALSE, add = TRUE)

  get <- function(sql, ...) {
    params <- list(...)
    if (!length(params)) {
      params <- NULL
    }
    DBI::dbGetQuery(con, sql, params = params)[[1L]]
  }
  run <- function(sql, ...) {
    params <- list(...)
    if (!length(params)) {
      params <- NULL
    }
    DBI::dbExecute(con, sql, params = params)
  }
  rejected <- function(expr, pattern) {
    DBI::dbExecute(con, "SAVEPOINT rejected_catalogue")
    on.exit(suppressWarnings(DBI::dbExecute(
      con,
      "ROLLBACK TO SAVEPOINT rejected_catalogue"
    )))
    expect_error(force(expr), pattern)
  }
  tag <- basename(tempfile("p74-catalogue-"))
  manufacturer <- get(
    "INSERT INTO instruments.instrument_makes (make) VALUES ($1) RETURNING make_id",
    tag
  )
  model <- get(
    "INSERT INTO instruments.sensor_models (make_id, model) VALUES ($1, $2) RETURNING model_id",
    manufacturer,
    tag
  )
  ysi <- get(
    "SELECT make_id FROM instruments.instrument_makes WHERE make = 'YSI'"
  )
  ott <- get(
    "SELECT make_id FROM instruments.instrument_makes WHERE make = 'OTT'"
  )
  exo <- get(
    "SELECT model_id FROM instruments.instrument_models WHERE model = 'EXO'"
  )
  add_instrument <- function(make, model, serial) {
    get(
      "INSERT INTO instruments.instruments (
       obs_datetime, observer, instrument_make_id, instrument_model_id, instrument_type_id,
       serial_no, owner, takes_measurements, holds_replaceable_sensors
     )
     VALUES (now(), (SELECT min(observer_id) FROM instruments.observers), $1, $2,
             (SELECT min(type_id) FROM instruments.instrument_types), $3,
             (SELECT min(organization_id) FROM public.organizations), TRUE, TRUE)
     RETURNING instrument_id",
      make,
      model,
      serial
    )
  }
  holder <- add_instrument(ysi, exo, tag)
  event <- get(
    "INSERT INTO instruments.instrument_sensor_events (instrument_id, observer, obs_datetime)
                VALUES ($1, (SELECT min(observer_id) FROM instruments.observers), now()) RETURNING event_id",
    holder
  )
  sensor <- get(
    "INSERT INTO instruments.sensors (sensor_type, make_id, sensor_model, sensor_serial)
     VALUES ((SELECT min(sensor_type_id) FROM instruments.sensor_types),
             $1, $2, $3) RETURNING sensor_id",
    manufacturer,
    model,
    tag
  )
  run(
    "INSERT INTO instruments.instrument_sensor_event_slots (event_id, slot_number, sensor_id, slot_state, note)
       VALUES ($1, 1, $2, 'installed', NULL), ($1, 2, NULL, 'empty', NULL),
              ($1, 3, NULL, 'unknown', 'Recorded a note')",
    event,
    sensor
  )

  expect_false(get(
    "SELECT to_regclass('instruments.sensor_makes') IS NOT NULL"
  ))
  rejected(
    run(
      "INSERT INTO instruments.instrument_makes (make) VALUES (' [Unmapped manufacturer] ')"
    ),
    "instrument_makes_no_placeholder_chk"
  )

  slots <- DBI::dbGetQuery(
    con,
    "SELECT slot_state, sensor_id, note
       FROM instruments.instrument_sensor_current WHERE instrument_id = $1 ORDER BY slot_number",
    params = list(holder)
  )
  expect_identical(slots$slot_state, c("installed", "empty", "unknown"))
  expect_identical(slots$sensor_id, c(sensor, NA_integer_, NA_integer_))
  expect_identical(slots$note[[3L]], "Recorded a note")
  expect_identical(
    get(
      "SELECT k.make FROM instruments.sensors s
       JOIN instruments.instrument_makes k USING (make_id) WHERE s.sensor_id = $1",
      sensor
    ),
    tag
  )
  expect_identical(
    get(
      "SELECT k.make FROM instruments.sensor_models m
       JOIN instruments.instrument_makes k USING (make_id) WHERE m.model_id = $1",
      model
    ),
    tag
  )
  expect_identical(
    get(
      "SELECT make_id FROM instruments.instrument_models WHERE model = 'PLS-C'"
    ),
    ott
  )
  rejected(
    add_instrument(ott, exo, paste(tag, "mismatch")),
    "instruments_model_manufacturer_fkey"
  )
  run(
    "INSERT INTO instruments.instrument_models (make_id, model) VALUES ($1, 'EXO')",
    ott
  )
  rejected(
    run(
      "INSERT INTO instruments.instrument_models (make_id, model) VALUES ($1, ' exo ')",
      ysi
    ),
    "instrument_models_make_name_uidx"
  )
  rejected(
    run(
      "UPDATE instruments.sensors SET make_id = $1 WHERE sensor_id = $2",
      ott,
      sensor
    ),
    "sensors_model_manufacturer_fkey"
  )
  rejected(
    run(
      "UPDATE instruments.sensors SET sensor_serial = ' BLANK ' WHERE sensor_id = $1",
      sensor
    ),
    "sensors_serial_not_blank_chk"
  )
  rejected(
    run(
      "INSERT INTO instruments.instrument_sensor_event_slots (event_id, slot_number, sensor_id, slot_state)
                VALUES ($1, 4, $2, 'empty')",
      event,
      sensor
    ),
    "instrument_sensor_slot_state_chk"
  )
  rejected(
    run(
      "INSERT INTO instruments.instrument_sensor_event_slots (event_id, slot_number, sensor_id)
                VALUES ($1, 4, $2)",
      event,
      sensor
    ),
    "null value in column \"slot_state\""
  )
  rejected(
    {
      run(
        "INSERT INTO instruments.instrument_sensor_event_slots (event_id, slot_number, sensor_id, slot_state)
                  VALUES ($1, 4, $2, 'installed')",
        event,
        sensor
      )
      run("SET CONSTRAINTS ALL IMMEDIATE")
    },
    "currently assigned to multiple instrument slots"
  )
  run(
    "INSERT INTO instruments.instrument_sensor_event_slots (event_id, slot_number, slot_state)
       VALUES ($1, 4, 'empty')",
    event
  )
})
