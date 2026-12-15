#' Bring EQWin water quality data into AquaCache
#'
#' @description
#' Brings water quality data from an EQWin Access database into the list format
#' expected by [getNewDiscrete()] and [synchronize_discrete()]. Parameter
#' mapping is read from `discrete.import_parameter_mappings` when the requested
#' key/source code has been loaded with [upsertImportParameterMappings()]. EQWin
#' parameters are matched by `eqparams.ParamCode` and `eqparams.Units` because
#' `ParamDesc` can be missing or vary between EQWin databases.
#' Laboratory identity is resolved by name against AquaCache's laboratory
#' catalogue. Result-level laboratory identifiers take precedence over sample
#' fields, and sample-level lab details are never copied to field results.
#' EQWin `SampleClass` values are mapped to AquaCache sample types where
#' possible: regular monitoring (`M`) to routine samples, QA/QC duplicate or
#' split samples (`D`) to generic QC samples, incident samples (`I`) to
#' `sample-other`, and unset/default samples (`XX`) to `unknown`. Blank sample
#' wording in the sample number or comments is mapped to field, trip, or lab
#' blank sample types when present.
#' Source-wide result-flag rules match `ResultCode`, `ResultQuality`, or the
#' leading `<` or `>` in `Result`. Censoring thresholds come from the
#' reported result and are converted to AquaCache units. `LMDL` is ignored.
#'
#' @param location EQWin station code from `eqstns.StnCode`.
#' @param start_datetime Inclusive start for `eqsampls.CollectDateTime`.
#'   Dates and date-only strings use midnight in `tz`. Datetime strings use UTC.
#'   POSIXct values retain their instant.
#' @param end_datetime End for `eqsampls.CollectDateTime`. Dates and date-only
#'   strings include the entire local day. Datetime values are inclusive.
#' @param EQpath File path to the target EQWin database. Used to open an
#'   Access connection when `EQCon` is `NULL` and, unless `EQsource_id` is
#'   provided, to identify the source database in sample import IDs.
#' @param key Import mapping source code. Defaults to the stable
#'   EQWin source code used by [upsertImportParameterMappings()].
#' @param con AquaCache connection.
#' @param EQCon Optional existing Access database connection, primarily used by
#'   [getNewDiscrete()] and [synchronize_discrete()] to reuse connections for
#'   sample series that share the same `EQpath`.
#' @param EQsource_id Stable identifier for the EQWin database being imported.
#'   This value is combined with EQWin `SampleId` in
#'   `discrete.samples.external_sample_id` so samples from different EQWin
#'   databases do not collide. Defaults to the normalized `EQpath` when an
#'   `EQpath` is supplied, otherwise `"EQWin"` for caller-managed connections.
#' @param tz Time zone used to interpret EQWin collection datetimes.
#' @param unknown_time_local Optional local time to substitute for midnight.
#'   The default, `NULL`, preserves midnight.
#' @param media_id Optional AquaCache media ID override.
#' @param collection_method_id Optional AquaCache collection method ID override.
#' @param sample_type_id Optional AquaCache sample type ID override.
#' @param mode `"data"` returns samples/results for import. `"missing_mappings"`
#'   returns EQWin parameter/unit combinations in the requested data that do not
#'   have a complete database import mapping.
#'
#' @return A list of samples and associated results. Returns an empty list when
#'   no mapped data are found.
#' @export
downloadEQWin <- function(
  location,
  start_datetime,
  end_datetime = Sys.time(),
  EQpath = NULL,
  key = "EQWin",
  con = NULL,
  EQCon = NULL,
  EQsource_id = NULL,
  tz = "MST",
  unknown_time_local = "12:00:00",
  media_id = NULL,
  collection_method_id = NULL,
  sample_type_id = NULL,
  mode = c("data", "missing_mappings")
) {
  mode <- match.arg(mode)
  start_local <- eqwin_access_datetime(start_datetime, tz)
  end_is_date <- inherits(end_datetime, "Date") ||
    (is.character(end_datetime) && nchar(end_datetime) == 10L)
  end_local <- if (end_is_date) {
    eqwin_access_datetime(as.Date(end_datetime) + 1L, tz)
  } else {
    eqwin_access_datetime(end_datetime, tz)
  }

  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }
  DBI::dbExecute(con, "SET timezone = 'UTC'")

  if (is.null(EQCon)) {
    if (is.null(EQpath) || is.na(EQpath) || !nzchar(EQpath)) {
      stop("Provide either 'EQCon' or 'EQpath'.")
    }
    EQCon <- AccessConnect(EQpath, silent = TRUE)
    on.exit(DBI::dbDisconnect(EQCon), add = TRUE)
  }
  eqwin_source_namespace <- eqwin_source_identifier(EQpath, EQsource_id)

  key_source <- key
  mapping <- import_mapping_load_db(con, key)
  if (is.null(mapping)) {
    stop(
      "No database import mapping rows found for EQWin key/source code '",
      key_source,
      "'. Load the key into discrete.import_parameter_mappings before calling downloadEQWin()."
    )
  }

  station <- DBI::dbGetQuery(
    EQCon,
    paste0(
      "SELECT StnId, StnCode, StnDesc, StnType
       FROM eqstns
       WHERE StnCode = '",
      eqwin_access_escape(location),
      "'"
    )
  )
  if (nrow(station) == 0) {
    stop("No EQWin station found for location '", location, "'.")
  }
  if (nrow(station) > 1) {
    stop("More than one EQWin station found for location '", location, "'.")
  }

  # These user-defined fields are optional across EQWin database files.
  sample_lab_fields <- c("udf_LabName", "udf_LabSmplNo", "udf_LabRportNo")
  available_fields <- if (mode == "data") {
    sample_lab_fields[
      tolower(sample_lab_fields) %in%
        tolower(DBI::dbListFields(EQCon, "eqsampls"))
    ]
  } else {
    character()
  }
  samples <- DBI::dbGetQuery(
    EQCon,
    paste0(
      "SELECT SampleId, SampleNo, StnId, SampleClass, SampleMatrixCode,
              SampleComments, Format(CollectDateTime,'yyyy-mm-dd hh:nn:ss') AS CollectWallTime",
      paste(sprintf(", %s", available_fields), collapse = ""),
      "
       FROM eqsampls
       WHERE StnId = ",
      station$StnId[[1]],
      " AND CollectDateTime >= #",
      start_local,
      if (end_is_date) {
        "# AND CollectDateTime < #"
      } else {
        "# AND CollectDateTime <= #"
      },
      end_local,
      "#"
    )
  )
  if (nrow(samples) == 0) {
    if (identical(mode, "missing_mappings")) {
      return(downloadEQWin_missing_mappings(
        data.table::as.data.table(samples),
        data.table::data.table(),
        mapping
      ))
    }
    return(list())
  }

  sample_ids <- paste(samples$SampleId, collapse = ",")
  results <- DBI::dbGetQuery(
    EQCon,
    paste0(
      "SELECT
          d.SampleId,
          d.ParamId,
          d.Result,
          d.ResultCode,
          d.ProtocolId,
          d.LabId,
          d.LabSampleNo,
          d.ConfLimit,
          d.ResultQuality,
          d.DetailComment,
          p.ParamCode,
          p.ParamDesc,
          p.Units
       FROM eqdetail AS d
       INNER JOIN eqparams AS p ON d.ParamId = p.ParamId
       WHERE d.SampleId IN (",
      sample_ids,
      ")"
    )
  )
  if (nrow(results) == 0) {
    if (identical(mode, "missing_mappings")) {
      return(downloadEQWin_missing_mappings(
        data.table::as.data.table(samples),
        data.table::as.data.table(results),
        mapping
      ))
    }
    return(list())
  }

  samples <- data.table::as.data.table(samples)
  results <- data.table::as.data.table(results)
  # Access formats its wall clock before ODBC can reinterpret the time zone
  # or truncate a datetime stored a fraction of a second below a whole second.
  samples[,
    CollectDateTime := eqwin_collect_datetime_to_utc(
      CollectWallTime,
      tz,
      unknown_time_local
    )
  ]
  if (identical(mode, "missing_mappings")) {
    return(downloadEQWin_missing_mappings(samples, results, mapping))
  }
  for (field in setdiff(sample_lab_fields, names(samples))) {
    samples[, (field) := NA_character_]
  }
  lab <- eqwin_result_laboratories(con, EQCon, samples, results)
  flag_mappings <- getImportResultFlagMappings(con, source_code = key_source)
  result_prefix <- substr(trimws(results$Result), 1L, 1L)
  result_prefix[!result_prefix %in% c("<", ">")] <- NA_character_
  flag_indices <- import_mapping_match_result_flags(
    flag_mappings,
    data.frame(
      ResultCode = results$ResultCode,
      ResultQuality = results$ResultQuality,
      Result = result_prefix
    )
  )

  defaults <- eqwin_discrete_defaults(
    con = con,
    stn_type = station$StnType[[1]],
    media_id = media_id,
    collection_method_id = collection_method_id,
    sample_type_id = sample_type_id
  )

  result_conditions <- DBI::dbGetQuery(
    con,
    "SELECT result_condition_id, result_condition FROM discrete.result_conditions;"
  )
  below_detection <- result_conditions[
    grep(
      "below detection",
      result_conditions$result_condition,
      ignore.case = TRUE
    ),
    "result_condition_id"
  ][[1]]
  above_detection <- result_conditions[
    grep(
      "above detection",
      result_conditions$result_condition,
      ignore.case = TRUE
    ),
    "result_condition_id"
  ][[1]]

  out <- vector("list", nrow(samples))
  out_i <- 0L
  for (i in seq_len(nrow(samples))) {
    sample_row <- samples[i]
    sample_indices <- results[
      SampleId == sample_row$SampleId[[1]],
      which = TRUE
    ]
    sample_results <- results[sample_indices]
    if (nrow(sample_results) == 0) {
      next
    }

    result_rows <- vector("list", nrow(sample_results))
    result_i <- 0L
    skipped_parameter_ids <- integer()
    for (j in seq_len(nrow(sample_results))) {
      source_row <- sample_results[j]
      param_row <- import_mapping_resolve_match(
        mapping,
        utils::modifyList(
          as.list(source_row),
          list(input_unit = source_row$Units[[1]])
        )
      )
      if (is.null(param_row) || is.na(param_row$parameter_id[[1]])) {
        next
      }

      flag_index <- flag_indices[sample_indices[[j]]]
      if (!is.na(flag_index)) {
        rule <- flag_mappings[flag_index, , drop = FALSE]
        if (rule$result_action[[1L]] == "skip_result") {
          skipped_parameter_ids <- c(
            skipped_parameter_ids,
            param_row$parameter_id[[1L]]
          )
          next
        }
        if (rule$result_action[[1L]] == "reject_row") {
          stop(
            "An EQWin result flag rejects SampleId ",
            source_row$SampleId[[1]],
            ", ParamCode ",
            source_row$ParamCode[[1]],
            ".",
            call. = FALSE
          )
        }
      }

      parsed <- eqwin_parse_result(
        source_row$Result[[1]],
        conversion = param_row$conversion[[1]],
        result_offset = param_row$result_offset[[1]],
        below_detection = below_detection,
        above_detection = above_detection
      )
      if (
        is.null(parsed) &&
          (is.na(flag_index) || rule$result_action[[1L]] == "note_only")
      ) {
        warning(
          "Skipping non-numeric EQWin result for SampleId ",
          source_row$SampleId[[1]],
          ", ParamCode ",
          source_row$ParamCode[[1]],
          "."
        )
        next
      }
      if (is.null(parsed)) {
        parsed <- list(
          result = NA_real_,
          result_condition_id = NA_integer_,
          result_condition_value = NA_real_
        )
      }
      parsed$note <- eqwin_collapse_note(c(
        source_row$ResultCode[[1]],
        source_row$ResultQuality[[1]],
        source_row$DetailComment[[1]]
      ))
      if (!is.na(flag_index)) {
        if (
          identical(
            rule$result_condition_value_source[[1]],
            "method_detection_limit"
          )
        ) {
          rule$result_condition_value_source <- "result"
        }
        parsed <- import_mapping_apply_result_flag(parsed, rule)
      }

      result_index <- sample_indices[[j]]
      result_type_id <- param_row$result_type_id[[1]]
      use_lab <- !is.null(lab) &&
        (result_type_id %in%
          lab$lab_type_id ||
          (lab$explicit[[result_index]] &&
            !result_type_id %in% lab$field_type_id))
      if (
        use_lab &&
          is.na(lab$id[[result_index]]) &&
          !is.na(lab$name[[result_index]])
      ) {
        parsed$note <- eqwin_collapse_note(c(
          parsed$note,
          paste0("EQWin laboratory: ", lab$name[[result_index]])
        ))
      }
      result_i <- result_i + 1L
      result_rows[[result_i]] <- data.frame(
        result_type_id = result_type_id,
        parameter_id = param_row$parameter_id[[1]],
        protocol_method_id = param_row$protocol_method_id[[1]],
        sample_fraction_id = param_row$sample_fraction_id[[1]],
        result = parsed$result,
        result_condition_id = parsed$result_condition_id,
        result_condition_value = parsed$result_condition_value,
        result_value_type_id = param_row$result_value_type_id[[1]],
        reporting_basis_id = param_row$reporting_basis_id[[1]],
        result_speciation_id = param_row$result_speciation_id[[1]],
        result_target_id = param_row$result_target_id[[1]],
        endpoint_mode = param_row$endpoint_mode[[1]],
        endpoint_ph = param_row$endpoint_ph[[1]],
        analysis_conditions = param_row$analysis_conditions[[1]],
        matrix_state_id = param_row$matrix_state_id[[1]],
        lab_id = if (use_lab) lab$id[[result_index]] else NA_integer_,
        lab_sample_no = if (use_lab) {
          lab$sample_no[[result_index]]
        } else {
          NA_character_
        },
        lab_report_no = if (use_lab) {
          lab$report_no[[result_index]]
        } else {
          NA_character_
        },
        note = parsed$note,
        stringsAsFactors = FALSE
      )
    }

    result_rows <- if (result_i > 0L) {
      eqwin_drop_incomplete_required_targets(
        con,
        data.table::rbindlist(result_rows[seq_len(result_i)], fill = TRUE)
      )
    } else {
      data.frame()
    }
    if (!nrow(result_rows) && !length(skipped_parameter_ids)) {
      next
    }
    sample_type_i <- eqwin_sample_type(
      sample_class = sample_row$SampleClass[[1]],
      sample_no = sample_row$SampleNo[[1]],
      sample_comments = sample_row$SampleComments[[1]],
      defaults = defaults
    )

    out_i <- out_i + 1L
    out[[out_i]] <- list(
      sample = data.frame(
        media_id = defaults$media_id,
        datetime = sample_row$CollectDateTime,
        collection_method_id = defaults$collection_method_id,
        sample_type_id = sample_type_i,
        external_sample_id = paste0(
          eqwin_source_namespace,
          "-",
          as.character(sample_row$SampleId[[1]])
        ),
        source_adapter_function = "downloadEQWin",
        import_source_id = unique(mapping$import_source_id)[[1]],
        note = eqwin_collapse_note(c(
          sample_row$SampleNo[[1]],
          paste0("EQWin SampleClass: ", sample_row$SampleClass[[1]]),
          sample_row$SampleComments[[1]]
        )),
        stringsAsFactors = FALSE
      ),
      results = as.data.frame(result_rows)
    )
    if (length(skipped_parameter_ids)) {
      out[[out_i]]$skipped_parameter_ids <- unique(skipped_parameter_ids)
    }
  }

  if (out_i == 0L) {
    return(list())
  }
  out[seq_len(out_i)]
}

eqwin_source_identifier <- function(EQpath, EQsource_id) {
  if (!is.null(EQsource_id) && !is.na(EQsource_id) && nzchar(EQsource_id)) {
    return(as.character(EQsource_id))
  }
  if (!is.null(EQpath) && !is.na(EQpath) && nzchar(EQpath)) {
    path <- tryCatch(
      normalizePath(EQpath, winslash = "/", mustWork = FALSE),
      error = function(e) as.character(EQpath)
    )
    return(path)
  }
  "EQWin"
}

eqwin_connection_cache_new <- function() {
  cache <- new.env(parent = emptyenv())
  cache$connections <- list()
  cache
}

eqwin_connection_cache_get <- function(cache, EQpath) {
  if (
    is.null(EQpath) ||
      length(EQpath) == 0 ||
      is.na(EQpath[[1]]) ||
      !nzchar(EQpath[[1]])
  ) {
    return(NULL)
  }

  path <- tryCatch(
    normalizePath(EQpath[[1]], winslash = "/", mustWork = FALSE),
    error = function(e) EQpath[[1]]
  )
  con <- cache$connections[[path]]
  if (!is.null(con)) {
    if (isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) {
      return(con)
    }
    cache$connections[[path]] <- NULL
  }

  con <- AccessConnect(path, silent = TRUE)
  if (
    is.null(con) ||
      !isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))
  ) {
    stop("Could not connect to EQWin database at '", path, "'.")
  }
  cache$connections[[path]] <- con
  con
}

eqwin_connection_cache_disconnect <- function(cache) {
  if (is.null(cache) || is.null(cache$connections)) {
    return(invisible(NULL))
  }

  for (con in cache$connections) {
    if (isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) {
      try(DBI::dbDisconnect(con), silent = TRUE)
    }
  }
  cache$connections <- list()
  invisible(NULL)
}

downloadEQWin_missing_mappings <- function(samples, results, mapping) {
  output_cols <- c(
    "ParamCode",
    "input_unit",
    "ParamDesc",
    "n_results",
    "n_samples",
    "first_sample_id",
    "first_collect_datetime",
    "last_collect_datetime",
    "example_result",
    "import_mapping_id",
    "missing_reason",
    "mapping_error",
    "source_match"
  )
  empty_report <- data.table::data.table(
    ParamCode = character(),
    input_unit = character(),
    ParamDesc = character(),
    n_results = integer(),
    n_samples = integer(),
    first_sample_id = character(),
    first_collect_datetime = as.POSIXct(character(), tz = "UTC"),
    last_collect_datetime = as.POSIXct(character(), tz = "UTC"),
    example_result = character(),
    import_mapping_id = integer(),
    missing_reason = character(),
    mapping_error = character(),
    source_match = character()
  )
  if (nrow(results) == 0L) {
    return(empty_report)
  }

  first_non_missing <- function(x) {
    x <- as.character(x)
    x <- x[!is.na(x) & nzchar(x)]
    if (length(x) == 0L) {
      return(NA_character_)
    }
    x[[1]]
  }
  collapse_non_missing <- function(x) {
    x <- trimws(as.character(x))
    x <- unique(x[!is.na(x) & nzchar(x)])
    if (length(x) == 0L) {
      return(NA_character_)
    }
    paste(x, collapse = " | ")
  }
  min_datetime <- function(x) {
    x <- suppressWarnings(as.POSIXct(x, tz = "UTC"))
    x <- x[!is.na(x)]
    if (length(x) == 0L) {
      return(as.POSIXct(NA, tz = "UTC"))
    }
    min(x)
  }
  max_datetime <- function(x) {
    x <- suppressWarnings(as.POSIXct(x, tz = "UTC"))
    x <- x[!is.na(x)]
    if (length(x) == 0L) {
      return(as.POSIXct(NA, tz = "UTC"))
    }
    max(x)
  }

  source <- merge(
    data.table::copy(results),
    data.table::copy(samples[, .(SampleId, CollectDateTime)]),
    by = "SampleId",
    all.x = TRUE
  )
  source[,
    ParamCode := data.table::fifelse(
      is.na(ParamCode),
      "",
      as.character(ParamCode)
    )
  ]
  source[,
    input_unit := data.table::fifelse(is.na(Units), "", as.character(Units))
  ]
  source <- source[nzchar(ParamCode)]
  if (nrow(source) == 0L) {
    return(empty_report)
  }

  match_columns <- import_mapping_source_columns(
    mapping,
    source,
    c("ParamCode", "input_unit")
  )
  report <- source[,
    .(
      ParamDesc = collapse_non_missing(ParamDesc),
      n_results = .N,
      n_samples = data.table::uniqueN(SampleId),
      first_sample_id = first_non_missing(SampleId),
      first_collect_datetime = min_datetime(CollectDateTime),
      last_collect_datetime = max_datetime(CollectDateTime),
      example_result = first_non_missing(Result)
    ),
    by = match_columns
  ]

  statuses <- lapply(seq_len(nrow(report)), function(i) {
    import_mapping_match_status(
      mapping,
      as.list(report[i, match_columns, with = FALSE])
    )
  })
  report[, missing_reason := vapply(statuses, `[[`, character(1), "status")]
  report[,
    mapping_error := vapply(statuses, function(x) x$message, character(1))
  ]
  report[,
    import_mapping_id := vapply(
      statuses,
      function(x) {
        if (is.null(x$mapping)) {
          return(NA_integer_)
        }
        as.integer(x$mapping$import_mapping_id[[1]])
      },
      integer(1)
    )
  ]
  report <- report[missing_reason != "mapped"]
  if (nrow(report) == 0L) {
    return(empty_report)
  }

  report[,
    source_match := vapply(
      seq_len(.N),
      function(i) {
        jsonlite::toJSON(
          import_mapping_source_criteria(
            as.list(report[i, match_columns, with = FALSE]),
            c("ParamCode", "input_unit")
          ),
          auto_unbox = TRUE,
          null = "null"
        )
      },
      character(1)
    )
  ]
  data.table::setorderv(report, c("missing_reason", "ParamCode", "input_unit"))
  report[, ..output_cols]
}

eqwin_access_datetime <- function(x, tz) {
  if (inherits(x, "Date") || (is.character(x) && nchar(x) == 10L)) {
    return(paste(format(as.Date(x), "%Y-%m-%d"), "00:00:00"))
  }
  if (!is.character(x) && !inherits(x, "POSIXct")) {
    stop("Datetime values must be Date, character, or POSIXct.")
  }
  format(as.POSIXct(x, tz = "UTC"), tz = tz, format = "%Y-%m-%d %H:%M:%S")
}

eqwin_collect_datetime_to_utc <- function(x, tz, unknown_time_local) {
  x_chr <- as.character(x)
  date_only <- !is.na(x_chr) & nchar(x_chr) == 10L
  x_chr[date_only] <- sprintf("%s 00:00:00", x_chr[date_only])
  if (!is.null(unknown_time_local)) {
    x_chr <- sub(" 00:00:00$", paste0(" ", unknown_time_local), x_chr)
  }
  out <- as.POSIXct(x_chr, format = "%Y-%m-%d %H:%M:%S", tz = tz)
  attr(out, "tzone") <- "UTC"
  out
}

eqwin_result_laboratories <- function(con, EQCon, samples, results) {
  clean <- function(x) {
    x <- trimws(as.character(x))
    x[!nzchar(x)] <- NA_character_
    x
  }
  source_id <- results$LabId
  detail_no <- clean(results$LabSampleNo)
  sample_lab <- clean(samples$udf_LabName)
  sample_no <- clean(samples$udf_LabSmplNo)
  report_no <- clean(samples$udf_LabRportNo)
  if (all(is.na(c(source_id, detail_no, sample_lab, sample_no, report_no)))) {
    return(NULL)
  }

  source_labs <- DBI::dbGetQuery(
    EQCon,
    "SELECT LabId, LabCode, LabName FROM eqlabs"
  )
  catalogue <- DBI::dbGetQuery(
    con,
    "SELECT lab_id, lab_name FROM discrete.laboratories"
  )
  types <- DBI::dbGetQuery(
    con,
    "SELECT result_type_id, result_type FROM discrete.result_types"
  )
  sample_index <- match(results$SampleId, samples$SampleId)
  sample_lab <- sample_lab[sample_index]
  source_code <- tolower(clean(source_labs$LabCode))
  source_name <- clean(source_labs$LabName)
  sample_match <- match(tolower(sample_lab), source_code)
  sample_match <- data.table::fcoalesce(
    sample_match,
    match(tolower(sample_lab), tolower(source_name))
  )
  sample_match[is.na(sample_lab)] <- NA_integer_
  detail_match <- match(source_id, source_labs$LabId)
  lab_name <- data.table::fcoalesce(source_name[sample_match], sample_lab)
  # An explicit result lab takes precedence. Only use sample identifiers when
  # the sample lab agrees, or when the sample did not record a lab name.
  has_detail_lab <- !is.na(source_id)
  use_sample <- !has_detail_lab |
    is.na(sample_lab) |
    (!is.na(detail_match) & !is.na(sample_match) & detail_match == sample_match)
  lab_name[has_detail_lab] <- data.table::fcoalesce(
    source_name[detail_match[has_detail_lab]],
    sprintf("LabId %s", source_id[has_detail_lab])
  )
  lab_names <- tolower(clean(catalogue$lab_name))
  unique_name <- !is.na(lab_names) &
    !duplicated(lab_names) &
    !duplicated(lab_names, fromLast = TRUE)
  sample_no <- sample_no[sample_index]
  report_no <- report_no[sample_index]
  sample_no[!use_sample] <- report_no[!use_sample] <- NA_character_
  list(
    id = catalogue$lab_id[unique_name][match(
      tolower(lab_name),
      lab_names[unique_name]
    )],
    name = lab_name,
    sample_no = data.table::fcoalesce(detail_no, sample_no),
    report_no = report_no,
    explicit = has_detail_lab | !is.na(detail_no),
    lab_type_id = types$result_type_id[types$result_type == "lab"],
    field_type_id = types$result_type_id[types$result_type == "field"]
  )
}

eqwin_access_escape <- function(x) {
  gsub("'", "''", as.character(x), fixed = TRUE)
}

eqwin_discrete_defaults <- function(
  con,
  stn_type,
  media_id,
  collection_method_id,
  sample_type_id
) {
  stn_type <- toupper(trimws(as.character(stn_type)))
  media_labels <- if (stn_type %in% c("GW", "GROUNDWATER")) {
    "groundwater"
  } else {
    c("freshwater (surface)", "surface water")
  }

  if (is.null(media_id)) {
    media <- data.frame()
    for (media_label in media_labels) {
      media <- DBI::dbGetQuery(
        con,
        "SELECT media_id FROM public.media_types WHERE media_type = $1;",
        params = list(media_label)
      )
      if (nrow(media) > 0L) {
        break
      }
    }
    if (nrow(media) == 0L) {
      stop(
        "Could not resolve an AquaCache media type for EQWin station type '",
        stn_type,
        "'."
      )
    }
    media_id <- media$media_id[[1]]
  }
  if (is.null(collection_method_id)) {
    method_label <- if (identical(media_labels[[1]], "groundwater")) {
      "Pump"
    } else {
      "Water Bottle (direct fill)"
    }
    collection_method_id <- DBI::dbGetQuery(
      con,
      "SELECT collection_method_id
       FROM discrete.collection_methods
       WHERE collection_method = $1;",
      params = list(method_label)
    )$collection_method_id[[1]]
  }
  if (is.null(sample_type_id)) {
    sample_type_id <- DBI::dbGetQuery(
      con,
      "SELECT sample_type_id
       FROM discrete.sample_types
       WHERE sample_type = 'sample-routine';"
    )$sample_type_id[[1]]
  }
  sample_type_replicate <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'QC-sample-other';"
  )
  if (nrow(sample_type_replicate) == 0) {
    sample_type_replicate <- DBI::dbGetQuery(
      con,
      "SELECT sample_type_id
       FROM discrete.sample_types
       WHERE sample_type = 'QC-sample-field replicate';"
    )
  }
  sample_type_field_blank <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'QC-sample-field blank';"
  )
  sample_type_trip_blank <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'QC-sample-trip blank';"
  )
  sample_type_lab_blank <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'QC-sample-lab blank';"
  )
  sample_type_other <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'sample-other';"
  )
  sample_type_unknown <- DBI::dbGetQuery(
    con,
    "SELECT sample_type_id
     FROM discrete.sample_types
     WHERE sample_type = 'unknown';"
  )
  if (nrow(sample_type_replicate) == 0) {
    sample_type_replicate <- NA_integer_
  } else {
    sample_type_replicate <- sample_type_replicate$sample_type_id[[1]]
  }
  if (nrow(sample_type_field_blank) == 0) {
    sample_type_field_blank <- NA_integer_
  } else {
    sample_type_field_blank <- sample_type_field_blank$sample_type_id[[1]]
  }
  if (nrow(sample_type_trip_blank) == 0) {
    sample_type_trip_blank <- NA_integer_
  } else {
    sample_type_trip_blank <- sample_type_trip_blank$sample_type_id[[1]]
  }
  if (nrow(sample_type_lab_blank) == 0) {
    sample_type_lab_blank <- NA_integer_
  } else {
    sample_type_lab_blank <- sample_type_lab_blank$sample_type_id[[1]]
  }
  if (nrow(sample_type_other) == 0) {
    sample_type_other <- NA_integer_
  } else {
    sample_type_other <- sample_type_other$sample_type_id[[1]]
  }
  if (nrow(sample_type_unknown) == 0) {
    sample_type_unknown <- NA_integer_
  } else {
    sample_type_unknown <- sample_type_unknown$sample_type_id[[1]]
  }

  list(
    media_id = as.integer(media_id),
    collection_method_id = as.integer(collection_method_id),
    sample_type_id = as.integer(sample_type_id),
    sample_type_replicate = as.integer(sample_type_replicate),
    sample_type_field_blank = as.integer(sample_type_field_blank),
    sample_type_trip_blank = as.integer(sample_type_trip_blank),
    sample_type_lab_blank = as.integer(sample_type_lab_blank),
    sample_type_other = as.integer(sample_type_other),
    sample_type_unknown = as.integer(sample_type_unknown)
  )
}

eqwin_sample_type <- function(
  sample_class,
  sample_no,
  sample_comments,
  defaults
) {
  sample_text <- paste(
    tolower(trimws(as.character(sample_no))),
    tolower(trimws(as.character(sample_comments)))
  )
  sample_class <- toupper(trimws(as.character(sample_class)))

  if (grepl("\\btrip\\s+blank\\b", sample_text)) {
    return(eqwin_default_sample_type(defaults$sample_type_trip_blank, defaults))
  }
  if (grepl("\\blab(oratory)?\\s+blank\\b|\\blabblank\\b", sample_text)) {
    return(eqwin_default_sample_type(defaults$sample_type_lab_blank, defaults))
  }
  if (grepl("\\bfield\\s+blank\\b|\\bblank\\b", sample_text)) {
    return(eqwin_default_sample_type(
      defaults$sample_type_field_blank,
      defaults
    ))
  }
  if (identical(sample_class, "D")) {
    return(eqwin_default_sample_type(defaults$sample_type_replicate, defaults))
  }
  if (identical(sample_class, "I")) {
    return(eqwin_default_sample_type(defaults$sample_type_other, defaults))
  }
  if (identical(sample_class, "XX")) {
    return(eqwin_default_sample_type(defaults$sample_type_unknown, defaults))
  }
  defaults$sample_type_id
}

eqwin_default_sample_type <- function(value, defaults) {
  if (!is.na(value)) {
    return(as.integer(value))
  }
  defaults$sample_type_id
}

eqwin_parse_result <- function(
  x,
  conversion,
  result_offset,
  below_detection,
  above_detection
) {
  x <- trimws(as.character(x))
  if (!nzchar(x) || is.na(x)) {
    return(NULL)
  }

  condition <- NA_integer_
  if (startsWith(x, "<")) {
    condition <- below_detection
    x <- sub("^<\\s*", "", x)
  } else if (startsWith(x, ">")) {
    condition <- above_detection
    x <- sub("^>\\s*", "", x)
  }

  value <- suppressWarnings(as.numeric(x))
  if (is.na(value)) {
    return(NULL)
  }
  conversion <- as.numeric(conversion)
  result_offset <- as.numeric(result_offset)
  if (is.na(conversion)) {
    conversion <- 1
  }
  if (is.na(result_offset)) {
    result_offset <- 0
  }
  value <- value * conversion + result_offset

  if (is.na(condition)) {
    return(list(
      result = value,
      result_condition_id = NA_integer_,
      result_condition_value = NA_real_
    ))
  }

  list(
    result = NA_real_,
    result_condition_id = condition,
    result_condition_value = value
  )
}

eqwin_drop_incomplete_required_targets <- function(con, results) {
  messages <- validateResultChemistry(con, results, error = FALSE)
  if (any(nzchar(messages))) {
    warning(
      "EQWin results with incomplete analytical metadata were omitted: ",
      paste(unique(messages[nzchar(messages)]), collapse = "; ")
    )
  }
  results[!nzchar(messages), ]
}

eqwin_collapse_note <- function(x) {
  x <- trimws(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) {
    return(NA_character_)
  }
  paste(unique(x), collapse = "; ")
}
