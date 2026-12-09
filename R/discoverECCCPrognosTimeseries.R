eccc_prognos_discovery_arguments <- function() {
  list(discovery_station_argument(
    "Use a numeric PROGNOS station ID. Leave blank to check stations close to the AquaCache location."
  ))
}

discoverECCCPrognos <- function(location_id, con, options, credentials) {
  location <- dbGetQueryDT(
    con,
    "SELECT longitude, latitude FROM public.locations WHERE location_id = $1",
    params = list(location_id)
  )
  if (!nrow(location)) {
    return(list(discovery_check(
      "",
      "no_target",
      "AquaCache location was not found."
    )))
  }
  stations <- eccc_prognos_stations(data.frame(
    location_id = location_id,
    location
  ))
  station_id <- trimws(options$station %||% "")
  if (
    length(station_id) != 1L ||
      is.na(station_id) ||
      (nzchar(station_id) && !grepl("^[0-9]+$", station_id))
  ) {
    stop("Enter one numeric PROGNOS station ID.")
  }
  coordinates <- is.finite(stations$lon) && is.finite(stations$lat)
  if (!coordinates && !nzchar(station_id)) {
    return(list(discovery_check(
      "",
      "no_target",
      "Enter a PROGNOS station ID when the AquaCache location has no coordinates."
    )))
  }
  assignments <- dbGetQueryDT(
    con,
    "SELECT t.timeseries_id, t.active AND a.active AND a.fetch_priority IS NOT NULL AS active,
            COALESCE(a.source_fx_args ->> 'model', 'HRDPS') AS model,
            COALESCE(a.source_fx_args ->> 'variable', 'AirTemp') AS variable,
            a.source_fx_args ->> 'prognos_station_id' AS remote_station,
            a.source_fx_args ->> 'iata_id' AS airport,
            a.source_fx_args ->> 'wmo_id' AS wmo
     FROM continuous.timeseries_source_adapters a JOIN continuous.timeseries t USING (timeseries_id)
     WHERE t.location_id = $1 AND a.source_fx = 'downloadECCCPrognos'",
    params = list(location_id)
  )
  models <- eccc_prognos_models()
  reference <- Sys.time()
  run_stations <- stations
  if (nzchar(station_id)) {
    run_stations[c("lon", "lat")] <- NA_real_
  }
  lapply(names(models), function(model) {
    tryCatch(
      {
        endpoint <- paste0(
          "https://api.weather.gc.ca/collections/prognos-",
          tolower(model),
          "-realtime/items"
        )
        run <- eccc_latest_prognos_run(
          endpoint,
          models[[model]],
          reference,
          36,
          run_stations,
          1L
        )
        if (is.null(run)) {
          return(discovery_check(
            model,
            "empty",
            "No complete PROGNOS run was found in the checked window."
          ))
        }
        query <- list(
          f = "json",
          reference_datetime = format(run, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
          limit = 1000L
        )
        if (nzchar(station_id)) {
          query$prognos_station_id <- station_id
        } else {
          query$bbox <- eccc_station_bbox(stations, pad = 0.25)
        }
        data <- eccc_features_data_frame(eccc_get_features(
          endpoint,
          query,
          1000L,
          1L
        ))
        if (!nrow(data)) {
          return(discovery_check(
            model,
            "empty",
            "The current PROGNOS run contained no matching station forecasts."
          ))
        }
        data <- data.table::as.data.table(data)
        data <- data[
          !is.na(prognos_station_id) &
            nzchar(prognos_station_id) &
            is.finite(suppressWarnings(as.numeric(forecast_value)))
        ]
        if (nzchar(station_id)) {
          data <- data[prognos_station_id == station_id]
        }
        if (!nrow(data)) {
          return(discovery_check(
            model,
            "empty",
            "The current PROGNOS run contained no numeric forecasts at a configurable station."
          ))
        }
        data <- data[,
          .(
            lon = geometry[[1L]]$coordinates[[1L]] %||% NA_real_,
            lat = geometry[[1L]]$coordinates[[2L]] %||% NA_real_,
            first_seen = min(eccc_as_utc(forecast_datetime), na.rm = TRUE),
            last_seen = max(eccc_as_utc(forecast_datetime), na.rm = TRUE),
            observation_count = .N
          ),
          by = .(prognos_station_id, variable, unit, station_network, ade_id)
        ]
        if (coordinates && !nzchar(station_id)) {
          data[,
            distance := eccc_distance_km(stations$lon, stations$lat, lon, lat)
          ]
          data <- data[is.finite(distance) & distance <= 10]
        } else {
          data[, distance := NA_real_]
        }
        if (!nrow(data)) {
          return(discovery_check(
            model,
            "empty",
            "No PROGNOS forecasts were found within 10 km. Enter a station ID to check it directly."
          ))
        }
        data.table::setorder(
          data,
          distance,
          prognos_station_id,
          variable,
          na.last = TRUE
        )
        data <- unique(data, by = c("prognos_station_id", "variable"))
        data[, `:=`(
          series_key = paste(model, prognos_station_id, variable, sep = ":"),
          station = as.character(prognos_station_id),
          label = paste(model, variable),
          details = ifelse(
            is.na(distance),
            paste(station_network, ade_id),
            sprintf(
              "%s %s | %.1f km from location",
              station_network,
              ade_id,
              distance
            )
          ),
          evidence = "ECCC PROGNOS forecast run",
          status = "available"
        )]
        data[,
          source_fx_args := Map(
            function(id, variable, lon, lat, unit) {
              c(
                list(
                  model = model,
                  variable = variable,
                  prognos_station_id = as.character(id),
                  value_offset = if (unit %in% c("K", "kelvin")) -273.15 else 0
                ),
                if (is.finite(lon) && is.finite(lat)) {
                  list(longitude = lon, latitude = lat)
                }
              )
            },
            prognos_station_id,
            variable,
            lon,
            lat,
            unit
          )
        ]
        data[unit %in% c("K", "kelvin"), unit := "deg C"]
        current_model <- model
        linked <- assignments[toupper(model) == current_model]
        keys <- paste(linked$remote_station, linked$variable, sep = ":")
        data <- discovery_match_assignments(
          data,
          linked,
          paste(data$station, data$variable, sep = ":"),
          keys
        )
        # Older configurations can match the same forecast through an airport
        # or WMO alias even when the PROGNOS ID was not stored.
        missing_id <- is.na(linked$remote_station) |
          !nzchar(linked$remote_station)
        if (any(missing_id) && any(data$status == "available")) {
          for (i in which(data$status == "available")) {
            row <- data[i]
            aliases <- if (identical(row$station_network, "synop")) {
              linked$wmo
            } else {
              linked$airport
            }
            observed <- if (identical(row$station_network, "ca")) {
              paste0("C", row$ade_id)
            } else {
              row$ade_id
            }
            match <- which(
              missing_id &
                linked$variable == row$variable &
                toupper(aliases) == toupper(observed)
            )
            if (length(match)) {
              match <- match[order(
                !(linked$active[match] %in% TRUE),
                linked$timeseries_id[match]
              )][[1L]]
              data[
                i,
                `:=`(
                  timeseries_id = linked$timeseries_id[[match]],
                  status = if (linked$active[[match]]) {
                    "registered"
                  } else {
                    "inactive"
                  }
                )
              ]
            }
          }
        }
        data[,
          c(
            "prognos_station_id",
            "variable",
            "station_network",
            "ade_id",
            "lon",
            "lat",
            "distance"
          ) := NULL
        ]
        discovery_check(
          model,
          "ok",
          sprintf(
            "Found %s station forecast candidate(s) in the latest complete model run.",
            nrow(data)
          ),
          data
        )
      },
      error = function(e) {
        discovery_check(
          model,
          "error",
          "Could not read the ECCC PROGNOS forecasts for this model."
        )
      }
    )
  })
}
