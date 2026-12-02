test_that("addACTimeseries accepts integer IDs and mixed sub-locations", {
  inserted_locations <- list()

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
    source_adapter_assignments_normalize = function(...) {
      data.frame(
        active = logical(),
        fetch_priority = integer(),
        source_fx = character()
      )
    },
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
    note = c(NA_character_, NA_character_),
    con = structure(list(), class = "mock_con")
  )))
  expect_identical(
    inserted_locations,
    list(list(1L, NA_integer_, 10L), list(1L, 7L, 11L))
  )
})
