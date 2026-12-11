mock_getnew_timeseries_table <- function(
  timeseries_ids,
  source_fx_name,
  source_fx_args = rep(NA_character_, length(timeseries_ids)),
  last_data_point = rep(as.POSIXct(NA, tz = "UTC"), length(timeseries_ids)),
  aggregation_type = rep("instantaneous", length(timeseries_ids)),
  timeseries_type = rep("basic", length(timeseries_ids)),
  transmission_platform_identifier = rep(
    NA_character_,
    length(timeseries_ids)
  )
) {
  source_fx <- if (length(source_fx_name) == 1L) {
    rep(source_fx_name, length(timeseries_ids))
  } else {
    source_fx_name
  }

  data.frame(
    parameter_id = rep(1L, length(timeseries_ids)),
    timeseries_id = timeseries_ids,
    timeseries_type = timeseries_type,
    timeseries_source_adapter_id = seq_along(timeseries_ids),
    source_fx = source_fx,
    source_fx_args = source_fx_args,
    fetch_priority = rep(1L, length(timeseries_ids)),
    aggregation_type = aggregation_type,
    default_owner = rep(NA_integer_, length(timeseries_ids)),
    default_data_sharing_agreement_id = rep(
      NA_integer_,
      length(timeseries_ids)
    ),
    active = rep(TRUE, length(timeseries_ids)),
    last_data_point = last_data_point,
    transmission_platform_identifier = transmission_platform_identifier,
    stringsAsFactors = FALSE
  )
}


mock_getnew_db_get_query <- function(
  timeseries_ids,
  source_fx_name,
  source_fx_args = rep(NA_character_, length(timeseries_ids)),
  last_data_point = rep(as.POSIXct(NA, tz = "UTC"), length(timeseries_ids)),
  timeseries_type = rep("basic", length(timeseries_ids)),
  transmission_platform_identifier = rep(
    NA_character_,
    length(timeseries_ids)
  )
) {
  function(con, statement, params = NULL, ...) {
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
      grepl("timeseries_aggregation_methods", statement, fixed = TRUE) &&
        grepl("to_regclass", statement, fixed = TRUE)
    ) {
      # This mock has no aggregation-method table; exercise the legacy fallback.
      return(data.frame(available = FALSE))
    }
    if (
      grepl(
        "FROM public.source_adapter_capabilities",
        statement,
        fixed = TRUE
      ) &&
        !grepl("FROM continuous.timeseries t", statement, fixed = TRUE)
    ) {
      return(data.frame(
        source_fx = c(
          "downloadAquarius",
          "downloadECCCwx",
          "downloadECCCwxMinute",
          "downloadNESDIS",
          "downloadNWIS",
          "downloadRWIS",
          "downloadWSC"
        ),
        data_domain = rep("continuous", 7L),
        adapter_kind = c(
          "standard",
          "standard",
          "standard",
          "transmission",
          "standard",
          "standard",
          "standard"
        ),
        requires_transmission_mapping = c(
          FALSE,
          FALSE,
          FALSE,
          TRUE,
          FALSE,
          FALSE,
          FALSE
        ),
        inject_timeseries_id = c(
          FALSE,
          FALSE,
          FALSE,
          TRUE,
          FALSE,
          FALSE,
          FALSE
        ),
        parallel_group_strategy = c(
          "timeseries",
          "source_args",
          "timeseries",
          "transmission_platform",
          "timeseries",
          "timeseries",
          "timeseries"
        ),
        parallel_group_args_json = c(
          "[]",
          '["location","interval"]',
          "[]",
          "[]",
          "[]",
          "[]",
          "[]"
        ),
        allow_empty_initial_fetch = c(
          FALSE,
          FALSE,
          FALSE,
          TRUE,
          FALSE,
          FALSE,
          FALSE
        ),
        transmission_method_codes_json = c(
          "[]",
          "[]",
          "[]",
          '["GOES_DCS"]',
          "[]",
          "[]",
          "[]"
        ),
        argument_schema_json = rep(
          '{"schema_version":1,"arguments":[]}',
          7L
        ),
        ui_config_json = c(
          "{}",
          "{}",
          "{}",
          '{"provider_name":"NESDIS","source_field_label":"Payload field"}',
          "{}",
          "{}",
          "{}"
        ),
        enabled = TRUE,
        note = NA_character_
      ))
    }
    if (grepl("FROM continuous.timeseries t", statement, fixed = TRUE)) {
      return(mock_getnew_timeseries_table(
        timeseries_ids = timeseries_ids,
        source_fx_name = source_fx_name,
        source_fx_args = source_fx_args,
        last_data_point = last_data_point,
        timeseries_type = timeseries_type,
        transmission_platform_identifier = transmission_platform_identifier
      ))
    }
    if (grepl("FROM public.grade_types", statement, fixed = TRUE)) {
      return(data.frame(grade_type_id = 1L))
    }
    if (grepl("FROM public.approval_types", statement, fixed = TRUE)) {
      return(data.frame(approval_type_id = 1L))
    }
    if (grepl("FROM public.qualifier_types", statement, fixed = TRUE)) {
      return(data.frame(qualifier_type_id = 1L))
    }
    if (
      grepl(
        "SELECT MAX(datetime) FROM continuous.measurements_continuous WHERE timeseries_id = $1",
        statement,
        fixed = TRUE
      )
    ) {
      tsid <- params[[1]]
      idx <- match(tsid, timeseries_ids)
      if (is.na(idx)) {
        stop(sprintf("Unexpected timeseries_id in worker query: %s", tsid))
      }
      return(data.frame(last_data_point = last_data_point[[idx]]))
    }

    stop(sprintf("Unexpected dbGetQuery statement in test: %s", statement))
  }
}

test_that("getNewContinuous rejects compound timeseries", {
  local_mocked_bindings(
    dbExecute = function(...) invisible(0L),
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = 9001L,
      source_fx_name = "downloadSomething",
      timeseries_type = "compound"
    ),
    .package = "DBI"
  )

  expect_error(
    getNewContinuous(
      con = structure(list(), class = "mock_con"),
      timeseries_id = 9001L,
      active = "all"
    ),
    "can only be fetched for basic timeseries"
  )
})

test_that("getNewContinuous rejects an unregistered source adapter", {
  local_mocked_bindings(
    dbExecute = function(...) invisible(0L),
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = 9002L,
      source_fx_name = "downloadUnregistered"
    ),
    .package = "DBI"
  )

  expect_error(
    getNewContinuous(
      con = structure(list(), class = "mock_con"),
      timeseries_id = 9002L,
      active = "all"
    ),
    paste0(
      "Every source_fx.*downloadUnregistered ",
      "\\(timeseries_id: 9002\\)"
    )
  )
})

test_that("getNewContinuous groups cache-sharing ECCC tasks in parallel", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doSNOW")

  connect_calls <- 0L
  captured <- new.env(parent = emptyenv())
  captured$parameters <- character()
  captured$connect_args <- list()
  captured$cluster_exports <- character()

  adapter_capabilities <- data.frame(
    source_fx = c("downloadAquarius", "downloadECCCwx"),
    inject_timeseries_id = c(FALSE, FALSE),
    parallel_group_strategy = c("timeseries", "source_args"),
    stringsAsFactors = FALSE
  )
  adapter_capabilities$parallel_group_args <- I(list(
    character(),
    c("location", "interval")
  ))

  timeseries_ids <- c(1323L, 1322L, 2000L)
  last_data_point <- as.POSIXct(
    c("2026-01-02 00:00:00", "2026-01-01 00:00:00", "2026-01-03 00:00:00"),
    tz = "UTC"
  )
  source_fx_args <- c(
    '{"location":"27950","parameter":"temp","interval":"hour"}',
    '{"location":"27950","parameter":"wind_spd","interval":"hour"}',
    '{"location":"88888","parameter":"temp","interval":"hour"}'
  )

  mock_dopar <- function(obj, expr) {
    expr_sub <- substitute(expr)
    parent_env <- parent.frame()
    rows <- lapply(
      obj$iter,
      function(i) {
        eval(expr_sub, envir = list2env(list(i = i), parent = parent_env))
      }
    )
    do.call(obj$combine, rows)
  }

  local_mocked_bindings(
    AquaConnect = function(
      name = Sys.getenv("aquacacheName"),
      host = Sys.getenv("aquacacheHost"),
      port = Sys.getenv("aquacachePort"),
      username = Sys.getenv("aquacacheAdminUser"),
      password = Sys.getenv("aquacacheAdminPass"),
      silent = FALSE,
      check = TRUE
    ) {
      connect_calls <<- connect_calls + 1L
      captured$connect_args[[length(captured$connect_args) + 1L]] <- list(
        name = name,
        host = host,
        port = port,
        username = username,
        password = password,
        silent = silent
      )
      structure(list(), class = "mock_con")
    },
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) invisible(TRUE),
    getSourceAdapterCapabilities = function(...) adapter_capabilities,
    downloadECCCwx = function(
      start_datetime,
      con,
      location,
      parameter,
      interval,
      ...
    ) {
      captured$parameters <- c(captured$parameters, parameter)
      data.frame(
        datetime = start_datetime,
        value = 1
      )
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = timeseries_ids,
      source_fx_name = "downloadECCCwx",
      source_fx_args = source_fx_args,
      last_data_point = last_data_point
    ),
    dbExecute = function(con, statement, ...) 1L,
    dbDisconnect = function(con, ...) invisible(TRUE),
    dbIsValid = function(con, ...) TRUE,
    .package = "DBI"
  )
  local_mocked_bindings(
    detectCores = function(...) 4L,
    makeCluster = function(...) structure(list(), class = "mock_cluster"),
    stopCluster = function(cl) invisible(TRUE),
    clusterEvalQ = function(cl, expr) {
      eval(substitute(expr), envir = parent.frame())
      invisible(list(NULL))
    },
    clusterExport = function(cl, varlist, envir) {
      captured$cluster_exports <- varlist
      invisible(TRUE)
    },
    .package = "parallel"
  )
  local_mocked_bindings(
    registerDoSNOW = function(cl) invisible(TRUE),
    .package = "doSNOW"
  )
  local_mocked_bindings(
    foreach = function(i, .combine = rbind, ...) {
      list(iter = i, combine = .combine)
    },
    `%dopar%` = mock_dopar,
    .package = "foreach"
  )

  expect_message(
    res <- getNewContinuous(
      con = NULL,
      timeseries_id = timeseries_ids,
      active = "all",
      dbName = "mock_db",
      dbHost = "mock_host",
      dbPort = "5432",
      dbUser = "mock_user",
      dbPass = "mock_pass"
    ),
    regexp = "Parallel plan: 3 timeseries across 2 task groups"
  )

  expect_s3_class(res, "data.frame")
  expect_equal(res$timeseries_id, timeseries_ids)
  expect_equal(connect_calls, 2L)
  expect_equal(captured$parameters, c("wind_spd", "temp", "temp"))
  expect_true("source_adapter_args_decode" %in% captured$cluster_exports)
  expect_true(
    "transmission_finalize_import_runs_worker" %in%
      captured$cluster_exports
  )
  expect_true(
    "transmission_fail_import_runs_worker" %in% captured$cluster_exports
  )
  expect_true(all(vapply(
    captured$connect_args,
    function(args) {
      identical(
        args,
        list(
          name = "mock_db",
          host = "mock_host",
          port = "5432",
          username = "mock_user",
          password = "mock_pass",
          silent = TRUE
        )
      )
    },
    logical(1)
  )))
})

test_that("getNewContinuous groups NESDIS tasks by DCP and injects timeseries ID", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doSNOW")

  connect_calls <- 0L
  captured <- new.env(parent = emptyenv())
  captured$timeseries_ids <- integer()
  captured$route_ids <- integer()

  timeseries_ids <- c(1323L, 1322L, 2000L)
  last_data_point <- as.POSIXct(
    c("2026-01-02 00:00:00", "2026-01-01 00:00:00", "2026-01-03 00:00:00"),
    tz = "UTC"
  )
  dcp_addresses <- c("ABCDEF12", "abcdef12", "12345678")

  mock_dopar <- function(obj, expr) {
    expr_sub <- substitute(expr)
    parent_env <- parent.frame()
    rows <- lapply(
      obj$iter,
      function(i) {
        eval(expr_sub, envir = list2env(list(i = i), parent = parent_env))
      }
    )
    do.call(obj$combine, rows)
  }

  local_mocked_bindings(
    AquaConnect = function(
      name = Sys.getenv("aquacacheName"),
      host = Sys.getenv("aquacacheHost"),
      port = Sys.getenv("aquacachePort"),
      username = Sys.getenv("aquacacheAdminUser"),
      password = Sys.getenv("aquacacheAdminPass"),
      silent = FALSE,
      check = TRUE
    ) {
      connect_calls <<- connect_calls + 1L
      structure(list(), class = "mock_con")
    },
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) invisible(TRUE),
    downloadNESDIS = function(
      start_datetime,
      con,
      timeseries_id,
      transmission_route_id,
      ...
    ) {
      captured$timeseries_ids <- c(
        captured$timeseries_ids,
        timeseries_id
      )
      captured$route_ids <- c(
        captured$route_ids,
        transmission_route_id
      )
      data.frame(datetime = start_datetime, value = 1)
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = timeseries_ids,
      source_fx_name = "downloadNESDIS",
      source_fx_args = sprintf(
        '{"transmission_route_id":%d}',
        c(71L, 72L, 73L)
      ),
      last_data_point = last_data_point,
      transmission_platform_identifier = dcp_addresses
    ),
    dbExecute = function(con, statement, ...) 1L,
    dbDisconnect = function(con, ...) invisible(TRUE),
    dbIsValid = function(con, ...) TRUE,
    .package = "DBI"
  )
  local_mocked_bindings(
    detectCores = function(...) 4L,
    makeCluster = function(...) structure(list(), class = "mock_cluster"),
    stopCluster = function(cl) invisible(TRUE),
    clusterEvalQ = function(cl, expr) {
      eval(substitute(expr), envir = parent.frame())
      invisible(list(NULL))
    },
    clusterExport = function(cl, varlist, envir) invisible(TRUE),
    .package = "parallel"
  )
  local_mocked_bindings(
    registerDoSNOW = function(cl) invisible(TRUE),
    .package = "doSNOW"
  )
  local_mocked_bindings(
    foreach = function(i, .combine = rbind, ...) {
      list(iter = i, combine = .combine)
    },
    `%dopar%` = mock_dopar,
    .package = "foreach"
  )

  expect_message(
    res <- getNewContinuous(
      con = NULL,
      timeseries_id = timeseries_ids,
      active = "all",
      dbName = "mock_db",
      dbHost = "mock_host",
      dbPort = "5432",
      dbUser = "mock_user",
      dbPass = "mock_pass"
    ),
    regexp = "Parallel plan: 3 timeseries across 2 task groups"
  )

  expect_s3_class(res, "data.frame")
  expect_equal(res$timeseries_id, timeseries_ids)
  expect_equal(connect_calls, 2L)
  expect_equal(captured$timeseries_ids, c(1322L, 1323L, 2000L))
  expect_equal(captured$route_ids, c(72L, 71L, 73L))
})

test_that("getNewContinuous orders NESDIS cache groups in sequential mode", {
  captured_ids <- integer()
  finalized <- list()
  timeseries_ids <- c(1323L, 2000L, 1322L)
  last_data_point <- as.POSIXct(
    c("2026-01-02 00:00:00", "2026-01-03 00:00:00", "2026-01-01 00:00:00"),
    tz = "UTC"
  )

  local_mocked_bindings(
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) invisible(TRUE),
    downloadNESDIS = function(start_datetime, con, timeseries_id, ...) {
      captured_ids <<- c(captured_ids, timeseries_id)
      result <- data.frame(datetime = start_datetime, value = 1)
      attr(result, "transmission_import_run_ids") <- timeseries_id + 10000L
      result
    },
    transmission_finalize_import_runs = function(
      con,
      transmission_import_run_ids,
      measurements_inserted,
      workflow
    ) {
      finalized[[length(finalized) + 1L]] <<- list(
        run_id = transmission_import_run_ids,
        measurements_inserted = measurements_inserted,
        workflow = workflow
      )
      invisible(1L)
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = timeseries_ids,
      source_fx_name = "downloadNESDIS",
      last_data_point = last_data_point,
      transmission_platform_identifier = c(
        "ABCDEF12",
        "12345678",
        "ABCDEF12"
      )
    ),
    dbExecute = function(con, statement, ...) 1L,
    .package = "DBI"
  )

  expect_message(
    result <- getNewContinuous(
      con = structure(list(), class = "mock_con"),
      timeseries_id = timeseries_ids,
      active = "all"
    ),
    regexp = "sequential mode can reuse the session cache"
  )

  expect_equal(result$timeseries_id, timeseries_ids)
  expect_equal(captured_ids, c(1322L, 1323L, 2000L))
  expect_equal(
    vapply(finalized, `[[`, numeric(1), "run_id"),
    c(11322, 11323, 12000)
  )
  expect_equal(
    vapply(finalized, `[[`, integer(1), "measurements_inserted"),
    rep(1L, 3L)
  )
  expect_true(all(vapply(
    finalized,
    function(x) x$workflow == "getNewContinuous",
    logical(1)
  )))
})

test_that("getNewContinuous fails unfinished transmission run history", {
  failed <- NULL
  tsid <- 1322L
  last_data_point <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")

  local_mocked_bindings(
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(...) {
      stop("simulated measurement write failure")
    },
    downloadNESDIS = function(start_datetime, con, timeseries_id, ...) {
      result <- data.frame(datetime = start_datetime, value = 1)
      attr(result, "transmission_import_run_ids") <- 7201
      result
    },
    transmission_finalize_import_runs = function(...) {
      stop("a failed write must not be finalized as successful")
    },
    transmission_fail_import_runs = function(...) {
      failed <<- list(...)
      invisible(1L)
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = tsid,
      source_fx_name = "downloadNESDIS",
      last_data_point = last_data_point,
      transmission_platform_identifier = "ABCDEF12"
    ),
    dbExecute = function(con, statement, ...) 1L,
    .package = "DBI"
  )

  result <- getNewContinuous(
    con = structure(list(), class = "mock_con"),
    timeseries_id = tsid,
    active = "all"
  )

  # getNewContinuous returns only successfully updated timeseries. The failed
  # worker is reported through its summary message and therefore returns NULL
  # when it is the only requested timeseries.
  expect_null(result)
  expect_equal(failed$transmission_import_run_ids, 7201)
  expect_equal(failed$workflow, "getNewContinuous")
})

test_that("getNewContinuous applies registry behavior to another provider", {
  captured_ids <- integer()
  timeseries_ids <- c(1323L, 1322L)
  last_data_point <- as.POSIXct(
    c("2026-01-02 00:00:00", "2026-01-01 00:00:00"),
    tz = "UTC"
  )
  capabilities <- data.table::data.table(
    source_fx = "downloadRWIS",
    adapter_kind = "transmission",
    requires_transmission_mapping = TRUE,
    inject_timeseries_id = TRUE,
    parallel_group_strategy = "transmission_platform",
    parallel_group_args = list(character()),
    allow_empty_initial_fetch = TRUE,
    transmission_method_codes = list("IRIDIUM_SBD"),
    ui_config = list(list(provider_name = "Example")),
    enabled = TRUE,
    note = NA_character_
  )

  local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) capabilities,
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) invisible(TRUE),
    downloadRWIS = function(
      start_datetime,
      con,
      timeseries_id,
      username = NULL,
      password = NULL,
      ...
    ) {
      captured_ids <<- c(captured_ids, timeseries_id)
      data.frame(datetime = start_datetime, value = 1)
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = timeseries_ids,
      source_fx_name = "downloadRWIS",
      last_data_point = last_data_point,
      transmission_platform_identifier = c("PLATFORM-1", "platform-1")
    ),
    dbExecute = function(con, statement, ...) 1L,
    .package = "DBI"
  )

  expect_message(
    result <- getNewContinuous(
      con = structure(list(), class = "mock_con"),
      timeseries_id = timeseries_ids,
      active = "all"
    ),
    regexp = "sequential mode can reuse the session cache"
  )

  expect_equal(result$timeseries_id, timeseries_ids)
  expect_equal(captured_ids, c(1322L, 1323L))
})

test_that("getNewContinuous does not group ECCC minute tasks", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doSNOW")

  connect_calls <- 0L
  captured <- new.env(parent = emptyenv())
  captured$parameters <- character()
  captured$connect_args <- list()

  timeseries_ids <- c(1323L, 1322L, 2000L)
  last_data_point <- as.POSIXct(
    c("2026-01-02 00:00:00", "2026-01-01 00:00:00", "2026-01-03 00:00:00"),
    tz = "UTC"
  )
  source_fx_args <- c(
    '{"location":"CVXY","parameter":"temp"}',
    '{"location":"CVXY","parameter":"wind_spd"}',
    '{"location":"CYXY","parameter":"temp"}'
  )

  mock_dopar <- function(obj, expr) {
    expr_sub <- substitute(expr)
    parent_env <- parent.frame()
    rows <- lapply(
      obj$iter,
      function(i) {
        eval(expr_sub, envir = list2env(list(i = i), parent = parent_env))
      }
    )
    do.call(obj$combine, rows)
  }

  local_mocked_bindings(
    AquaConnect = function(
      name = Sys.getenv("aquacacheName"),
      host = Sys.getenv("aquacacheHost"),
      port = Sys.getenv("aquacachePort"),
      username = Sys.getenv("aquacacheAdminUser"),
      password = Sys.getenv("aquacacheAdminPass"),
      silent = FALSE,
      check = TRUE
    ) {
      connect_calls <<- connect_calls + 1L
      captured$connect_args[[length(captured$connect_args) + 1L]] <- list(
        name = name,
        host = host,
        port = port,
        username = username,
        password = password,
        silent = silent
      )
      structure(list(), class = "mock_con")
    },
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) invisible(TRUE),
    downloadECCCwxMinute = function(
      start_datetime,
      con,
      location,
      parameter
    ) {
      captured$parameters <- c(captured$parameters, parameter)
      data.frame(
        datetime = start_datetime,
        value = 1
      )
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = timeseries_ids,
      source_fx_name = "downloadECCCwxMinute",
      source_fx_args = source_fx_args,
      last_data_point = last_data_point
    ),
    dbExecute = function(con, statement, ...) 1L,
    dbDisconnect = function(con, ...) invisible(TRUE),
    dbIsValid = function(con, ...) TRUE,
    .package = "DBI"
  )
  local_mocked_bindings(
    detectCores = function(...) 4L,
    makeCluster = function(...) structure(list(), class = "mock_cluster"),
    stopCluster = function(cl) invisible(TRUE),
    clusterEvalQ = function(cl, expr) {
      eval(substitute(expr), envir = parent.frame())
      invisible(list(NULL))
    },
    clusterExport = function(cl, varlist, envir) invisible(TRUE),
    .package = "parallel"
  )
  local_mocked_bindings(
    registerDoSNOW = function(cl) invisible(TRUE),
    .package = "doSNOW"
  )
  local_mocked_bindings(
    foreach = function(i, .combine = rbind, ...) {
      list(iter = i, combine = .combine)
    },
    `%dopar%` = mock_dopar,
    .package = "foreach"
  )

  expect_message(
    res <- getNewContinuous(
      con = NULL,
      timeseries_id = timeseries_ids,
      active = "all",
      dbName = "mock_db",
      dbHost = "mock_host",
      dbPort = "5432",
      dbUser = "mock_user",
      dbPass = "mock_pass"
    ),
    regexp = "Parallel plan: 3 timeseries across 3 task groups"
  )

  expect_s3_class(res, "data.frame")
  expect_equal(res$timeseries_id, timeseries_ids)
  expect_equal(connect_calls, 2L)
  expect_equal(captured$parameters, c("temp", "wind_spd", "temp"))
  expect_true(all(vapply(
    captured$connect_args,
    function(args) {
      identical(
        args,
        list(
          name = "mock_db",
          host = "mock_host",
          port = "5432",
          username = "mock_user",
          password = "mock_pass",
          silent = TRUE
        )
      )
    },
    logical(1)
  )))
})

test_that("getNewContinuous does not delete history when period calculation needs context", {
  con <- connect_test()
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = TRUE)

  candidate <- DBI::dbGetQuery(
    con,
    "SELECT t.timeseries_id
     FROM continuous.timeseries t
     JOIN continuous.aggregation_types at ON at.aggregation_type_id = t.aggregation_type_id
     JOIN continuous.measurements_continuous mc ON mc.timeseries_id = t.timeseries_id
     WHERE at.aggregation_type <> 'instantaneous'
     GROUP BY t.timeseries_id
     HAVING COUNT(mc.datetime) > 20
     ORDER BY COUNT(mc.datetime) DESC
     LIMIT 1"
  )
  if (nrow(candidate) == 0) {
    testthat::skip("No non-instantaneous timeseries with enough history found.")
  }

  tsid <- candidate$timeseries_id[[1]]
  history <- DBI::dbGetQuery(
    con,
    "SELECT datetime, value
     FROM continuous.measurements_continuous
     WHERE timeseries_id = $1
     ORDER BY datetime DESC
     LIMIT 5",
    params = list(tsid)
  )
  if (nrow(history) < 2) {
    testthat::skip(
      "Not enough history to build a regression test for getNewContinuous."
    )
  }

  step_seconds <- median(as.numeric(
    diff(sort(history$datetime)),
    units = "secs"
  ))
  if (is.na(step_seconds) || step_seconds <= 0) {
    step_seconds <- 3600
  }

  last_datetime <- max(history$datetime)
  new_rows <- data.table::data.table(
    datetime = last_datetime + step_seconds * seq_len(3),
    value = as.numeric(history$value[[1]]) + c(0.1, 0.2, 0.3)
  )

  AquaCache:::dbTransBegin(con)
  on.exit(DBI::dbExecute(con, "ROLLBACK;"), add = TRUE, after = FALSE)

  DBI::dbExecute(
    con,
    "CREATE TEMP TABLE ac_delete_log (n integer NOT NULL DEFAULT 0)"
  )
  DBI::dbExecute(con, "INSERT INTO ac_delete_log DEFAULT VALUES")
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE FUNCTION pg_temp.ac_log_measurements_delete()
     RETURNS trigger
     LANGUAGE plpgsql
     AS $$
     BEGIN
       UPDATE ac_delete_log SET n = n + 1;
       RETURN OLD;
     END;
     $$;"
  )
  DBI::dbExecute(
    con,
    paste0(
      "CREATE TRIGGER ac_log_measurements_delete
       BEFORE DELETE ON measurements_continuous
       FOR EACH ROW
       WHEN (OLD.timeseries_id = ",
      tsid,
      ")
       EXECUTE FUNCTION pg_temp.ac_log_measurements_delete();"
    )
  )

  DBI::dbExecute(
    con,
    "DELETE FROM continuous.timeseries_source_adapters
     WHERE timeseries_id = $1",
    params = list(tsid)
  )
  DBI::dbExecute(
    con,
    "INSERT INTO continuous.timeseries_source_adapters (
       timeseries_id, source_fx, source_fx_args, fetch_priority,
       synchronize_priority, active
     ) VALUES ($1, 'downloadRWIS', $2::jsonb, 1, 1, TRUE)",
    params = list(tsid, '{"location":"TEST","parameter":"TEST"}')
  )

  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) {
      data.table::data.table(
        source_fx = "downloadRWIS",
        parallel_group_strategy = "timeseries",
        parallel_group_args = list(character()),
        inject_timeseries_id = FALSE
      )
    },
    downloadRWIS = function(
      start_datetime,
      con,
      username = NULL,
      password = NULL,
      ...
    ) {
      new_rows
    },
    .package = "AquaCache"
  )

  result <- AquaCache::getNewContinuous(
    con = con,
    timeseries_id = tsid,
    active = "all"
  )

  delete_count <- DBI::dbGetQuery(con, "SELECT n FROM ac_delete_log")[[1]]
  inserted_count <- DBI::dbGetQuery(
    con,
    "SELECT COUNT(*)
     FROM continuous.measurements_continuous
     WHERE timeseries_id = $1
       AND datetime >= $2",
    params = list(tsid, min(new_rows$datetime))
  )[[1]]

  expect_equal(delete_count, 0)
  expect_equal(inserted_count, nrow(new_rows))
  expect_true(tsid %in% result$timeseries_id)
})

test_that("getNewContinuous rolls back a failed series write to its savepoint", {
  con <- connect_test()
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = TRUE)

  candidate <- DBI::dbGetQuery(
    con,
    "SELECT t.timeseries_id, max(m.datetime) AS latest
     FROM continuous.timeseries t
     JOIN continuous.measurements_continuous m
       ON m.timeseries_id = t.timeseries_id
     GROUP BY t.timeseries_id
     ORDER BY max(m.datetime) DESC
     LIMIT 1"
  )
  if (nrow(candidate) != 1L || is.na(candidate$latest[[1L]])) {
    testthat::skip("No measured timeseries is available in testdb.")
  }

  tsid <- candidate$timeseries_id[[1L]]
  new_datetime <- as.POSIXct(candidate$latest[[1L]], tz = "UTC") + 3600
  invalid_rows <- data.table::data.table(
    datetime = new_datetime,
    value = 1,
    period = "not-an-interval"
  )
  captured <- new.env(parent = emptyenv())
  AquaCache:::dbTransBegin(con)
  on.exit(DBI::dbExecute(con, "ROLLBACK;"), add = TRUE, after = FALSE)
  DBI::dbExecute(
    con,
    "DELETE FROM continuous.timeseries_source_adapters
     WHERE timeseries_id = $1",
    params = list(tsid)
  )
  DBI::dbExecute(
    con,
    "INSERT INTO continuous.timeseries_source_adapters (
       timeseries_id, source_fx, source_fx_args, fetch_priority,
       synchronize_priority, active
     ) VALUES ($1, 'downloadRWIS', '{}'::jsonb, 1, 1, TRUE)",
    params = list(tsid)
  )
  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) {
      data.table::data.table(
        source_fx = "downloadRWIS",
        parallel_group_strategy = "timeseries",
        parallel_group_args = list(character()),
        inject_timeseries_id = FALSE
      )
    },
    downloadRWIS = function(
      start_datetime,
      con,
      username = NULL,
      password = NULL,
      ...
    ) {
      captured$called <- TRUE
      invalid_rows
    },
    .package = "AquaCache"
  )

  expect_message(
    result <- AquaCache::getNewContinuous(
      con = con,
      timeseries_id = tsid,
      active = "all"
    ),
    regexp = "invalid input syntax for type interval"
  )

  expect_true(AquaCache:::dbTransCheck(con))
  expect_true(isTRUE(captured$called))
  expect_equal(
    DBI::dbGetQuery(
      con,
      "SELECT count(*) AS n FROM continuous.measurements_continuous
     WHERE timeseries_id = $1 AND datetime = $2",
      params = list(tsid, new_datetime)
    )$n[[1L]],
    0L
  )
  expect_equal(
    DBI::dbGetQuery(
      con,
      "SELECT count(*) AS n FROM continuous.qualifiers
     WHERE timeseries_id = $1 AND start_datetime <= $2 AND end_datetime >= $2",
      params = list(tsid, new_datetime)
    )$n[[1L]],
    0L
  )
})

test_that("getNewContinuous passes current source_fx_args to downloadECCCwxMinute", {
  con <- connect_test()
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = TRUE)

  candidate <- DBI::dbGetQuery(
    con,
    "SELECT t.timeseries_id, MAX(mc.datetime) AS last_datetime
     FROM continuous.timeseries t
     JOIN continuous.aggregation_types at ON at.aggregation_type_id = t.aggregation_type_id
     JOIN continuous.measurements_continuous mc ON mc.timeseries_id = t.timeseries_id
     WHERE at.aggregation_type = 'instantaneous'
     GROUP BY t.timeseries_id
     ORDER BY MAX(mc.datetime) DESC
     LIMIT 1"
  )
  if (nrow(candidate) == 0) {
    testthat::skip("No instantaneous timeseries with history found.")
  }

  tsid <- candidate$timeseries_id[[1]]
  last_datetime <- candidate$last_datetime[[1]]
  new_rows <- data.frame(
    datetime = last_datetime + c(60, 120),
    value = c(1.1, 1.2)
  )
  captured <- new.env(parent = emptyenv())

  AquaCache:::dbTransBegin(con)
  on.exit(DBI::dbExecute(con, "ROLLBACK;"), add = TRUE, after = FALSE)

  DBI::dbExecute(
    con,
    "DELETE FROM continuous.timeseries_source_adapters
     WHERE timeseries_id = $1",
    params = list(tsid)
  )
  DBI::dbExecute(
    con,
    "INSERT INTO continuous.timeseries_source_adapters (
       timeseries_id, source_fx, source_fx_args, fetch_priority,
       synchronize_priority, active
     ) VALUES ($1, 'downloadECCCwxMinute', $2::jsonb, 1, 1, TRUE)",
    params = list(tsid, '{"location":"CVXY","parameter":"temp"}')
  )

  testthat::local_mocked_bindings(
    getSourceAdapterCapabilities = function(...) {
      data.table::data.table(
        source_fx = "downloadECCCwxMinute",
        parallel_group_strategy = "timeseries",
        parallel_group_args = list(character()),
        inject_timeseries_id = FALSE
      )
    },
    downloadECCCwxMinute = function(
      start_datetime,
      con,
      location,
      parameter
    ) {
      captured$start_datetime <- start_datetime
      captured$location <- location
      captured$parameter <- parameter
      new_rows
    },
    .package = "AquaCache"
  )

  result <- AquaCache::getNewContinuous(
    con = con,
    timeseries_id = tsid,
    active = "all"
  )

  inserted_count <- DBI::dbGetQuery(
    con,
    "SELECT COUNT(*)
     FROM continuous.measurements_continuous
     WHERE timeseries_id = $1
       AND datetime >= $2",
    params = list(tsid, min(new_rows$datetime))
  )[[1]]

  expect_true(inherits(captured$start_datetime, "POSIXct"))
  expect_equal(captured$start_datetime, last_datetime + 1)
  expect_equal(captured$location, "CVXY")
  expect_equal(captured$parameter, "temp")
  expect_equal(inserted_count, nrow(new_rows))
  expect_true(tsid %in% result$timeseries_id)
})

test_that("getNewContinuous leaves daily refresh to database triggers", {
  captured <- new.env(parent = emptyenv())
  tsid <- 1323L
  new_rows <- data.table::data.table(
    datetime = as.POSIXct(
      c(
        "2026-01-03 12:00:00",
        "2026-01-04 12:00:00",
        "2026-01-05 12:00:00"
      ),
      tz = "UTC"
    ),
    value = c(1, 2, 3),
    period = c(NA_character_, "PT1H", NA_character_)
  )

  local_mocked_bindings(
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    dbTransBegin = function(con, silent = TRUE) TRUE,
    adjust_grade = function(...) invisible(TRUE),
    adjust_approval = function(...) invisible(TRUE),
    adjust_qualifier = function(...) invisible(TRUE),
    adjust_owner = function(...) invisible(TRUE),
    adjust_contributor = function(...) invisible(TRUE),
    adjust_data_sharing_agreement = function(...) invisible(TRUE),
    dbAppendTableRLS = function(con, table, value) {
      captured$table <- table
      captured$value <- value
      invisible(TRUE)
    },
    downloadRWIS = function(
      start_datetime,
      con,
      username = NULL,
      password = NULL,
      ...
    ) {
      new_rows
    },
    .package = "AquaCache"
  )
  local_mocked_bindings(
    dbGetQuery = mock_getnew_db_get_query(
      timeseries_ids = tsid,
      source_fx_name = "downloadRWIS",
      source_fx_args = '{"location":"TEST","parameter":"TEST"}',
      last_data_point = as.POSIXct("2026-01-02 00:00:00", tz = "UTC")
    ),
    dbExecute = function(con, statement, ...) 1L,
    .package = "DBI"
  )

  # Exercise the worker when data.table falls back to data.frame subsetting.
  local_mocked_bindings(cedta = function(...) FALSE, .package = "data.table")
  result <- getNewContinuous(
    con = structure(list(), class = "mock_con"),
    timeseries_id = tsid,
    active = "all"
  )

  expect_equal(captured$table, "continuous.measurements_continuous")
  expect_equal(min(captured$value$datetime), min(new_rows$datetime))
  expect_named(captured$value, c("datetime", "value", "timeseries_id", "imputed", "period"))
  expect_identical(captured$value$period, c("PT0S", "PT1H", "PT0S"))
  expect_true(tsid %in% result$timeseries_id)
})
