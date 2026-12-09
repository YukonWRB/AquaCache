rwis_discovery_arguments <- function() {
  list(discovery_station_argument(
    "Use the RWIS station abbreviation. Leave blank to check linked stations or a matching AquaCache location code."
  ))
}

rwis_discovery_readings <- function(rwis, station) {
  dbGetQueryDT(
    rwis,
    "WITH station AS (
       SELECT id FROM public.stations_station WHERE upper(abbreviation) = $1
     ), recent AS (
       SELECT m.measurement_time, to_jsonb(m) AS fields
       FROM station s JOIN public.measurements_measurement m ON m.station_id = s.id
       ORDER BY m.measurement_time DESC NULLS LAST LIMIT 2000
     ), numeric_fields AS (
       SELECT column_name FROM information_schema.columns
       WHERE table_schema = 'public' AND table_name = 'measurements_measurement'
         AND udt_name IN ('_float4', '_float8', '_numeric', '_int2', '_int4', '_int8')
     ), readings AS (
       SELECT fields.column_name AS parameter, r.measurement_time, count(*) AS readings
       FROM recent r CROSS JOIN numeric_fields fields
       CROSS JOIN LATERAL jsonb_array_elements(CASE
         WHEN jsonb_typeof(r.fields -> fields.column_name) = 'array' THEN r.fields -> fields.column_name
         ELSE '[]'::jsonb END) AS item(value)
       WHERE r.measurement_time IS NOT NULL AND jsonb_typeof(item.value) = 'number'
         AND item.value <> '-9999'::jsonb
       GROUP BY 1, 2
     )
     SELECT parameter, min(measurement_time) AS first_seen, max(measurement_time) AS last_seen,
            sum(readings)::integer AS observation_count, bool_or(readings > 1) AS repeated_datetime
     FROM readings GROUP BY parameter ORDER BY parameter",
    params = list(station)
  )
}

discoverRWIS <- function(location_id, con, options, credentials) {
  assignments <- discovery_station_assignments(con, location_id, "downloadRWIS")
  stations <- toupper(discovery_station_ids(
    options$station,
    assignments$station
  ))
  if (!length(stations) && is.null(options$station)) {
    code <- toupper(discovery_location_code(con, location_id))
    stations <- code[grepl("^[A-Z]{3}$", code)]
  }
  if (!length(stations)) {
    return(discovery_no_station())
  }
  rwis <- options$rwis
  if (is.null(rwis)) {
    rwis <- tryCatch(
      RWISConnect(
        username = credentials$username %||% Sys.getenv("rwisUser"),
        password = credentials$password %||% Sys.getenv("rwisPass"),
        connect_timeout = 5L
      ),
      error = identity
    )
    if (inherits(rwis, "error")) {
      return(list(discovery_check(
        "",
        "error",
        "Could not connect to the Road Weather Information System. Check Yukon network access and credentials."
      )))
    }
    on.exit(DBI::dbDisconnect(rwis))
    DBI::dbExecute(rwis, "SET default_transaction_read_only = on")
    DBI::dbExecute(rwis, "SET statement_timeout = '15s'")
  }
  lapply(stations, function(station_id) {
    tryCatch(
      {
        rows <- rwis_discovery_readings(rwis, station_id)
        if (!nrow(rows)) {
          return(discovery_check(
            station_id,
            "empty",
            "The recent RWIS station records contained no numeric readings."
          ))
        }
        # Preserve the feed spelling used by the existing fetch adapter.
        linked <- assignments[toupper(trimws(station)) == station_id]
        station_name <- if (nrow(linked)) linked$station[[1L]] else station_id
        rows[, `:=`(
          series_key = paste(station_id, parameter, sep = ":"),
          station = station_name,
          label = parameter,
          evidence = "RWIS measurements",
          status = ifelse(repeated_datetime, "needs_review", "available"),
          details = ifelse(
            repeated_datetime,
            "Multiple values at the same observation time",
            NA_character_
          ),
          source_fx_args = lapply(parameter, function(parameter) {
            list(location = station_name, parameter = parameter)
          })
        )]
        rows <- discovery_match_assignments(
          rows,
          linked,
          rows$parameter,
          linked$parameter
        )
        rows[, c("parameter", "repeated_datetime") := NULL]
        discovery_check(
          station_id,
          "ok",
          sprintf(
            "Found %s numeric measurement field(s) in the latest RWIS station records.",
            nrow(rows)
          ),
          rows
        )
      },
      error = function(e) {
        discovery_check(
          station_id,
          "error",
          "Could not read recent RWIS station measurements."
        )
      }
    )
  })
}
