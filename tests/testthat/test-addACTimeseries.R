test_that("addACTimeseries accepts mixed sub-locations and routes registered forecasts", {
  inserted_locations <- list()
  inserted_forecast <- NULL
  updated_forecast <- NULL

  local_mocked_bindings(
    dbGetQuery = function(con, statement, params = NULL, ...) {
      if (
        grepl(
          "SELECT location_id FROM public.locations",
          statement,
          fixed = TRUE
        )
      ) {
        return(data.frame(location_id = 1L))
      }
      if (
        grepl(
          "SELECT location_code, name FROM public.locations",
          statement,
          fixed = TRUE
        )
      ) {
        return(data.frame(location_code = "LOC-1", name = "Location 1"))
      }
      if (grepl("public.sub_locations", statement, fixed = TRUE)) {
        return(data.frame(sub_location_id = 7L))
      }
      if (grepl("public.parameters", statement, fixed = TRUE)) {
        return(data.frame(parameter_id = 1L))
      }
      if (grepl("public.media_types", statement, fixed = TRUE)) {
        return(data.frame(media_id = 1L))
      }
      if (grepl("public.organizations", statement, fixed = TRUE)) {
        return(data.frame(organization_id = 1L))
      }
      if (grepl("continuous.aggregation_types", statement, fixed = TRUE)) {
        return(data.frame(aggregation_type_id = 1L))
      }
      if (
        grepl(
          "to_regclass('public.qc_rule_capabilities')",
          statement,
          fixed = TRUE
        )
      ) {
        return(data.frame(available = FALSE))
      }
      if (
        grepl("SELECT z_id FROM public.locations_z", statement, fixed = TRUE)
      ) {
        if (grepl("sub_location_id IS NULL", statement, fixed = TRUE)) {
          return(data.frame(z_id = 10L))
        }
        if (grepl("sub_location_id = '7'", statement, fixed = TRUE)) {
          return(data.frame(z_id = 11L))
        }
      }
      if (grepl("INSERT INTO continuous.timeseries", statement, fixed = TRUE)) {
        inserted_locations[[length(inserted_locations) + 1L]] <<- params[1:3]
        return(data.frame(timeseries_id = 200L + length(inserted_locations)))
      }
      if (
        grepl("SELECT DISTINCT ON (tsa.timeseries_id)", statement, fixed = TRUE)
      ) {
        expect_identical(params, list(FALSE, "{202}"))
        return(data.frame(
          timeseries_id = inserted_forecast$series_id,
          timeseries_source_adapter_id = 901L,
          source_fx = "otherForecastSource",
          forecast_update_fx = "updateECCCPrognos"
        ))
      }
      stop("Unexpected query in addACTimeseries test: ", statement)
    },
    dbExecute = function(con, statement, params = NULL, ...) {
      if (grepl("INSERT INTO public.locations_z", statement, fixed = TRUE)) {
        return(1L)
      }
      stop("Unexpected statement in addACTimeseries test: ", statement)
    },
    .package = "DBI"
  )
  local_mocked_bindings(
    resolve_parameter_matrix_state = function(...) 1L,
    getSourceAdapterCapabilities = function(...) {
      data.frame(
        source_fx = c("otherForecastSource", "downloadWSC"),
        forecast_update_fx = c("updateECCCPrognos", NA_character_)
      )
    },
    source_adapter_assignments_insert = function(
      con,
      data_domain,
      series_id,
      assignments
    ) {
      inserted_forecast <<- list(
        series_id = as.integer(series_id),
        sources = assignments$source_fx
      )
    },
    updateECCCPrognos = function(con, timeseries_ids, assignment_ids) {
      expect_identical(as.integer(timeseries_ids), inserted_forecast$series_id)
      expect_identical(assignment_ids, 901L)
      updated_forecast <<- as.integer(timeseries_ids)
      data.frame(
        timeseries_id = timeseries_ids,
        rows_downloaded = 1L,
        rows_written = 1L
      )
    },
    getNewContinuous = function(...) stop("Unexpected observation fetch"),
    .package = "AquaCache"
  )

  expect_no_warning(suppressMessages(addACTimeseries(
    start_datetime = rep(as.POSIXct("2026-01-01", tz = "UTC"), 2),
    location = c(1L, 1L),
    sub_location = c(NA_integer_, 7L),
    z = c(0L, 0L),
    parameter = c(1L, 1L),
    media = c(1L, 1L),
    matrix_state_id = c(1L, 1L),
    sensor_priority = c(1L, 1L),
    aggregation_type = c("instantaneous", "instantaneous"),
    record_rate = c("1 hour", "1 hour"),
    share_with = c("public_reader", "public_reader"),
    owner = c(1L, 1L),
    source_adapters = list(
      NULL,
      data.frame(
        source_fx = c("downloadWSC", "otherForecastSource"),
        fetch_priority = c(2L, 1L)
      )
    ),
    note = c(NA_character_, NA_character_),
    con = structure(list(), class = "mock_con")
  )))
  expect_identical(
    inserted_locations,
    list(list(1L, NA_integer_, 10L), list(1L, 7L, 11L))
  )
  expect_identical(
    inserted_forecast$sources,
    c("downloadWSC", "otherForecastSource")
  )
  expect_identical(updated_forecast, 202L)
})
