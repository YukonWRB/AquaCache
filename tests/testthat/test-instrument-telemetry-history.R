test_that("patch 74 preserves deployment, component and GOES history in testdb", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_INSTRUMENT_HISTORY") != "true",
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
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)

  get <- function(sql, ...) DBI::dbGetQuery(con, sql, params = list(...))[[1L]]
  run <- function(sql, ...) DBI::dbExecute(con, sql, params = list(...))
  rejected <- function(expr, message) {
    DBI::dbExecute(con, "SAVEPOINT rejected_metadata")
    on.exit(suppressWarnings(DBI::dbExecute(
      con,
      "ROLLBACK TO SAVEPOINT rejected_metadata"
    )))
    expect_error(force(expr), message)
  }
  stem <- basename(tempfile("p74-"))
  site <- get(
    "INSERT INTO public.locations (location_code, name, latitude, longitude)
     VALUES ($1, $1, 61, -135) RETURNING location_id",
    stem
  )
  other_site <- get(
    "INSERT INTO public.locations (location_code, name, latitude, longitude)
     VALUES ($1, $1, 61, -135) RETURNING location_id",
    paste0(stem, "b")
  )
  outside_sub <- get(
    "INSERT INTO public.sub_locations (location_id, sub_location_name)
     VALUES ($1, 'Other site') RETURNING sub_location_id",
    other_site
  )
  outside_z <- get(
    "INSERT INTO public.locations_z (location_id, z_meters) VALUES ($1, 0) RETURNING z_id",
    other_site
  )
  visit <- get(
    "INSERT INTO field.field_visits (location_id, start_datetime)
     VALUES ($1, '2026-08-01 UTC') RETURNING field_visit_id",
    site
  )
  ids <- get(
    "INSERT INTO instruments.instruments (
       obs_datetime, observer, instrument_make_id, instrument_model_id, instrument_type_id,
       serial_no, owner, takes_measurements, can_be_logger, can_be_telemetry_component
     )
     SELECT now(), (SELECT min(observer_id) FROM instruments.observers),
            model.make_id, model.model_id,
            (SELECT min(type_id) FROM instruments.instrument_types),
            $1 || '-' || n, (SELECT min(organization_id) FROM public.organizations),
            TRUE, TRUE, TRUE
     FROM generate_series(1, 3) n CROSS JOIN (
       SELECT make_id, model_id FROM instruments.instrument_models ORDER BY model_id LIMIT 1
     ) model RETURNING instrument_id",
    stem
  )
  d <- get(
    "INSERT INTO public.locations_metadata_instruments
       (location_id, instrument_id, start_datetime, deployment_visit_id,
        firmware_version, logger_program_revision, record_interval_seconds)
     SELECT $1, instrument_id, '2026-08-01 UTC', $2, '1.0', 'program-a', 900
     FROM unnest($3::integer[]) instrument_id RETURNING metadata_id",
    site,
    visit,
    paste0("{", paste(ids, collapse = ","), "}")
  )
  ts <- get(
    "INSERT INTO continuous.timeseries (
       parameter_id, media_id, matrix_state_id, aggregation_type_id, default_owner,
       location_id, sensor_priority, timeseries_type
     )
     SELECT seed.parameter_id, seed.media_id, seed.matrix_state_id, seed.aggregation_type_id,
            seed.default_owner, $1, n, 'basic'
     FROM (SELECT * FROM continuous.timeseries WHERE timeseries_type = 'basic'
           ORDER BY timeseries_id LIMIT 1) seed CROSS JOIN generate_series(1, 2) n
     RETURNING timeseries_id",
    site
  )
  connection <- get(
    "INSERT INTO public.locations_metadata_instrument_connections
       (instrument_metadata_id, logger_metadata_id, protocol_id, start_datetime)
     SELECT $1, $1, protocol_id, '2026-08-01 UTC'
     FROM instruments.communication_protocols WHERE protocol_code = 'SYSTEM_INTERNAL'
     RETURNING connection_id",
    d[[1L]]
  )
  run(
    "INSERT INTO public.locations_metadata_instrument_connection_signals
       (connection_id, signal_name, timeseries_id) VALUES ($1, 'pressure', $2)",
    connection,
    ts[[1L]]
  )
  run(
    "INSERT INTO public.locations_metadata_instrument_timeseries (metadata_id, timeseries_id)
     VALUES ($1, $2)",
    d[[1L]],
    ts[[2L]]
  )
  DBI::dbExecute(con, "SET CONSTRAINTS ALL IMMEDIATE")
  service <- get(
    "INSERT INTO instruments.instrument_maintenance (
       instrument_id, observer, obs_datetime, note, field_visit_id, firmware_version, logger_program_revision
     ) VALUES ($1, (SELECT min(observer_id) FROM instruments.observers), '2026-08-04 12:30 UTC',
               'Updated the logger', $2, '1.1', 'program-b') RETURNING event_id",
    ids[[1L]],
    visit
  )
  expect_equal(
    get(
      "SELECT logger_program_revision FROM instruments.instrument_maintenance
                    WHERE event_id = $1 AND field_visit_id = $2",
      service,
      visit
    ),
    "program-b"
  )
  rejected(
    run(
      "INSERT INTO public.locations_metadata_instrument_timeseries (metadata_id, timeseries_id)
     VALUES ($1, $2)",
      d[[1L]],
      ts[[1L]]
    ),
    "overlapping acquisition sources"
  )
  rejected(
    run(
      "UPDATE public.locations_metadata_instruments SET sub_location_id = $1 WHERE metadata_id = $2",
      outside_sub,
      d[[1L]]
    ),
    "foreign key constraint"
  )
  rejected(
    run(
      "UPDATE public.locations_metadata_instruments SET z_id = $1 WHERE metadata_id = $2",
      outside_z,
      d[[1L]]
    ),
    "elevation/depth"
  )
  outside_deployment <- get(
    "INSERT INTO public.locations_metadata_instruments (location_id, start_datetime)
     VALUES ($1, '2026-08-01 UTC') RETURNING metadata_id",
    other_site
  )
  rejected(
    run(
      "UPDATE public.locations_metadata_instruments SET recovery_visit_id = $1 WHERE metadata_id = $2",
      visit,
      outside_deployment
    ),
    "foreign key constraint"
  )

  setup <- get(
    "INSERT INTO public.locations_metadata_transmission_setups (
       location_id, logger_metadata_id, transmission_method_id, platform_identifier, start_datetime
     )
     SELECT $1, $2, transmission_method_id, '2C63D7C4', '2026-08-01 UTC'
     FROM instruments.transmission_methods WHERE method_code='GOES_DCS'
     RETURNING transmission_setup_id",
    site,
    d[[1L]]
  )
  cutoff <- as.POSIXct("2026-08-04 12:30:00", tz = "UTC")
  old_component <- get(
    "INSERT INTO public.locations_metadata_transmission_components (
       transmission_setup_id, component_metadata_id, transmission_component_role_id, is_primary
     ) SELECT $1, $2, min(transmission_component_role_id), TRUE
       FROM instruments.transmission_component_roles RETURNING transmission_component_id",
    setup,
    d[[2L]]
  )
  add_replacement <- function() {
    run(
      "INSERT INTO public.locations_metadata_transmission_components (
       transmission_setup_id, component_metadata_id, transmission_component_role_id,
       is_primary, start_datetime
     ) SELECT $1, $2, min(transmission_component_role_id), TRUE, $3
       FROM instruments.transmission_component_roles",
      setup,
      d[[3L]],
      cutoff
    )
  }
  rejected(add_replacement(), "telemetry_primary_component_period_exclusion")
  run(
    "UPDATE public.locations_metadata_transmission_components SET end_datetime=$1
       WHERE transmission_component_id=$2",
    cutoff,
    old_component
  )
  expect_equal(add_replacement(), 1)
  expect_equal(
    get(
      "SELECT count(*)::integer FROM public.locations_metadata_transmission_components
     WHERE transmission_setup_id = $1",
      setup
    ),
    2L
  )

  route <- get(
    "INSERT INTO public.locations_metadata_transmission_routes
       (transmission_setup_id, route_name, message_format)
     VALUES ($1, 'Primary', 'SHEF') RETURNING transmission_route_id",
    setup
  )
  run(
    "INSERT INTO continuous.transmission_timeseries_mappings
         (transmission_route_id, source_field, timeseries_id)
       VALUES ($1, 'VB', $2)",
    route,
    ts[[1L]]
  )
  newer <- get("SELECT public.revise_transmission_route($1, $2)", route, cutoff)
  rejected(
    run(
      "UPDATE public.locations_metadata_transmission_setups SET end_datetime = $1
                WHERE transmission_setup_id = $2",
      cutoff,
      setup
    ),
    "component|overlap its routes"
  )
  expect_equal(
    get(
      "SELECT source_field FROM continuous.transmission_timeseries_mappings
     WHERE transmission_route_id = $1",
      newer
    ),
    "VB"
  )
  run(
    "UPDATE public.locations_metadata_transmission_routes SET message_format='comma-delimited',
       route_config='{\"parser_config\":{\"has_header\":true,\"datetime_field\":\"datetime_utc\",
         \"datetime_format\":\"%Y/%m/%d %H:%M:%S\",\"datetime_timezone\":\"UTC\"}}'
     WHERE transmission_route_id=$1",
    newer
  )
  run(
    "UPDATE continuous.transmission_timeseries_mappings SET source_field='ta', value_multiplier=2
       WHERE transmission_route_id=$1",
    newer
  )

  old_payload <- '2C63D7C426216100000G4201NN123EAB00042":VB 0 I15 12.5'
  new_payload <- paste(
    '2C63D7C426216123000G4201NN123EAB00180"',
    "STN,datetime_utc,ta",
    "JPK,2026/08/04 11:00:00,7.2",
    sep = "\n"
  )
  payload <- paste(old_payload, new_payload, sep = "\n")
  saved <- nesdis_store_payloads(
    con,
    setup,
    "2C63D7C4",
    payload,
    "test fixture",
    list(),
    DBI::dbGetQuery(
      con,
      "SELECT transmission_setup_id, start_datetime AS setup_start, end_datetime AS setup_end
       FROM public.locations_metadata_transmission_setups WHERE transmission_setup_id = $1",
      params = list(setup)
    )
  )
  expect_equal(saved$transmissions_inserted, 2)
  replay <- downloadNESDIS(
    con = con,
    timeseries_id = ts[[1L]],
    transmission_route_id = route,
    start_datetime = as.POSIXct("2026-08-04 08:00", tz = "UTC"),
    end_datetime = as.POSIXct("2026-08-04 14:00", tz = "UTC"),
    from_storage = TRUE,
    write = FALSE,
    cache = FALSE
  )
  expect_equal(replay$value, c(12.5, 14.4))
})
