#' Add new data to the measurements_continuous table
#'
#' This function can be used to append new continuous type data directly to the database without downloading it from a remote source. Differs from [getNewContinuous()] as the latter is used to pull data from a remote before append. New data can only be appended to basic timeseries.
#'
#' @param tsid The timeseries_id to which the data will be appended. This is a required parameter.
#' @param df A data.frame or data.table containing the data. Must have columns named 'datetime' and 'value' at minimum. Other optional columns are 'period' (a PostgreSQL-compatible interval), 'owner', 'contributor', 'approval', 'grade', 'qualifier', 'data_sharing_agreement_id', 'imputed', and 'no_source_update'. Independent interval protection can be supplied through 'grade_no_source_update', 'approval_no_source_update', and 'qualifier_no_source_update'; see the `adjust_` series of functions for details.
#' @param con A connection to the database, created with [DBI::dbConnect()] or using the utility function [AquaConnect()]. If left NULL, a connection will be attempted using AquaConnect() and closed afterwards.
#' @param overwrite Select one of "no", "all", "conflict". Default is "no", which will not overwrite any existing data (and fail if there is a conflict). "all" will wipe and replace all database entries for the target timeseries in the temporal range of `df`, while "conflict" will overwrite only those entries that conflict with the data in `df` (i.e. have the same datetime or date).
#'
#' @return Nothing; data is added to the database silently.
#' @export
#'

addNewContinuous <- function(
  tsid,
  df,
  con = NULL,
  overwrite = "no"
) {
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  # Check that the timeseries_id is valid and can accept data.
  check <- DBI::dbGetQuery(
    con,
    "SELECT timeseries_id, timeseries_type
     FROM continuous.timeseries
     WHERE timeseries_id = $1",
    params = list(tsid)
  )
  if (nrow(check) == 0 || is.na(check$timeseries_id[[1]])) {
    stop("addNewContinuous: The timeseries_id you specified does not exist.")
  }
  if (!identical(check$timeseries_type[[1]], "basic")) {
    stop(
      "addNewContinuous: New measurements can only be added to basic timeseries. ",
      "timeseries_id ",
      tsid,
      " has timeseries_type '",
      check$timeseries_type[[1]],
      "'."
    )
  }

  if (!overwrite %in% c("no", "all", "conflict")) {
    stop(
      "addNewContinuous: Parameter 'overwrite' must be one of 'no', 'all', or 'conflict'."
    )
  }

  # Ensure there's a 'datetime' column
  if (!("datetime" %in% names(df))) {
    stop(
      "addNewContinuous: The data.frame must contain a column named 'datetime'."
    )
  }

  if (!("value" %in% names(df))) {
    stop(
      "addNewContinuous: The data.frame must contain a column named 'value'."
    )
  }

  # Remove all rows where 'value' is NA
  df <- df[!is.na(df$value), ]
  # Normalize this local subset in place; the caller's data.frame stays intact.
  if (!data.table::is.data.table(df)) {
    data.table::setDT(df)
  }

  if (nrow(df) == 0) {
    stop(
      "addNewContinuous: The data.frame contains no rows with non-NA 'value' entries."
    )
  }

  grade_unspecified <- DBI::dbGetQuery(
    con,
    "SELECT grade_type_id FROM public.grade_types WHERE grade_type_code = 'UNS';"
  )[1, 1]
  if (is.na(grade_unspecified)) {
    stop(
      "addNewContinuous: Could not find grade type 'Unspecified' in the database."
    )
  }
  approval_unspecified <- DBI::dbGetQuery(
    con,
    "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = 'UNS';"
  )[1, 1]
  if (is.na(approval_unspecified)) {
    stop(
      "addNewContinuous: Could not find approval type 'Unspecified' in the database."
    )
  }
  qualifier_unspecified <- DBI::dbGetQuery(
    con,
    "SELECT qualifier_type_id FROM public.qualifier_types WHERE qualifier_type_code = 'UNS';"
  )[1, 1]
  if (is.na(qualifier_unspecified)) {
    stop(
      "addNewContinuous: Could not find qualifier type 'Unspecified' in the database."
    )
  }

  info <- DBI::dbGetQuery(
    con,
    "SELECT 
      at.aggregation_type, 
      t.default_owner AS owner, 
      t.default_data_sharing_agreement_id,
      t.timezone_daily_calc
    FROM continuous.timeseries AS t
    JOIN continuous.aggregation_types at ON at.aggregation_type_id = t.aggregation_type_id
    WHERE timeseries_id = $1;",
    params = list(tsid)
  )
  end_datetime_realtime <- DBI::dbGetQuery(
    con,
    "SELECT MAX(datetime) FROM continuous.measurements_continuous WHERE timeseries_id = $1;",
    params = list(tsid)
  )[[1]]
  end_datetime_daily <- DBI::dbGetQuery(
    con,
    "SELECT MAX(date) FROM continuous.measurements_calculated_daily WHERE timeseries_id = $1;",
    params = list(tsid)
  )[[1]]

  if (is.na(end_datetime_realtime) && is.na(end_datetime_daily)) {
    last_data_point <- NA
  } else {
    last_data_point <- max(
      end_datetime_realtime,
      end_datetime_daily,
      na.rm = TRUE
    ) +
      1
  }
  df <- df[!is.na(df$value), ]

  if ("owner" %in% names(df)) {
    if (!is.na(info$owner)) {
      df$owner[is.na(df$owner)] <- info$owner
    }
  } else {
    if (!is.na(info$owner)) {
      df$owner <- info$owner
    }
  }

  if (!("approval" %in% names(df))) {
    df$approval <- approval_unspecified
  }

  if (!("grade" %in% names(df))) {
    df$grade <- grade_unspecified
  }

  if (!("qualifier" %in% names(df))) {
    df$qualifier <- qualifier_unspecified
  }

  if (!("imputed" %in% names(df))) {
    df$imputed <- FALSE
  }

  if (!("no_source_update" %in% names(df))) {
    df$no_source_update <- FALSE
  }
  df$no_source_update[is.na(df$no_source_update)] <- FALSE

  if ("data_sharing_agreement_id" %in% names(df)) {
    if (!is.na(info$default_data_sharing_agreement_id)) {
      df$data_sharing_agreement_id[is.na(df$data_sharing_agreement_id)] <-
        info$default_data_sharing_agreement_id
    }
  } else {
    if (!is.na(info$default_data_sharing_agreement_id)) {
      df$data_sharing_agreement_id <- info$default_data_sharing_agreement_id
    }
  }

  # Append the data ##########################################################
  if (!inherits(df$datetime, "POSIXct")) {
    if (inherits(df$datetime, "character")) {
      df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
    } else if (inherits(df$datetime, "Date")) {
      df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
    } else {
      stop(
        "addNewContinuous: The 'datetime' column must be in POSIXct format or convertible to it (time zone will be assumed as UTC)."
      )
    }
  }

  if (is.na(last_data_point)) {
    last_data_point <- DBI::dbGetQuery(
      con,
      "SELECT MAX(datetime) FROM continuous.measurements_continuous WHERE timeseries_id = $1;",
      params = list(tsid)
    )[1, 1]
  }
  if (is.na(last_data_point)) {
    last_data_point <- min(df$datetime) + 1
  }

  commit_fx <- function(con, df, last_data_point, tsid) {
    select_columns <- function(data, columns) {
      # Evaluate a character vector of column names and keep the data.table.
      data[, columns, with = FALSE]
    }

    attribute_data <- function(value_col) {
      protection_col <- paste0(value_col, "_no_source_update")
      result <- select_columns(df, c("datetime", value_col))
      if (protection_col %in% names(df)) {
        data.table::set(
          result,
          j = "no_source_update",
          value = df[[protection_col]]
        )
      }
      result
    }
    adjust_grade(con, tsid, attribute_data("grade"))
    adjust_approval(con, tsid, attribute_data("approval"))
    adjust_qualifier(con, tsid, attribute_data("qualifier"))
    if ("owner" %in% names(df)) {
      adjust_owner(con, tsid, select_columns(df, c("datetime", "owner")))
    }
    if ("contributor" %in% names(df)) {
      adjust_contributor(
        con,
        tsid,
        select_columns(df, c("datetime", "contributor"))
      )
    }
    if ("data_sharing_agreement_id" %in% names(df)) {
      adjust_data_sharing_agreement(
        con,
        tsid,
        select_columns(df, c("datetime", "data_sharing_agreement_id"))
      )
    }
    period_was_provided <- "period" %in% names(df)
    df$timeseries_id <- tsid
    # Drop columns no longer necessary, but retain a caller-supplied period.
    measurement_columns <- c(
      "datetime",
      "value",
      "timeseries_id",
      "imputed",
      "no_source_update"
    )
    if (period_was_provided) {
      measurement_columns <- c(measurement_columns, "period")
    }
    df <- select_columns(df, measurement_columns)
    if (!period_was_provided) {
      df$period <- NA_character_
    }
    df$period <- as.character(df$period)

    # Use caller values first, then time-ranged aggregation metadata.
    df <- continuous_aggregation_periods(df, tsid, con)

    # Calculate only rows for which neither source provided a period.
    if (info$aggregation_type == "instantaneous") {
      missing_period <- is.na(df$period) | !nzchar(trimws(df$period))
      df$period[missing_period] <- "PT0S"
    } else if (any(is.na(df$period) | !nzchar(trimws(df$period)))) {
      missing_period <- is.na(df$period) | !nzchar(trimws(df$period))
      df_period <- calculate_period(
        data = select_columns(df, c("datetime", "value", "timeseries_id")),
        timeseries_id = tsid,
        con = con
      )
      no_period <- dbGetQueryDT(
        con,
        paste0(
          "SELECT datetime FROM continuous.measurements_continuous WHERE timeseries_id = ",
          tsid,
          " AND datetime >= (SELECT MIN(datetime) FROM continuous.measurements_continuous WHERE period IS NULL AND timeseries_id = ",
          tsid,
          ") AND datetime NOT IN ('",
          paste(df$datetime, collapse = "', '"),
          "');"
        )
      )

      # Update the period column in the database with the calculated periods from 'df_period' where there is a match with datetimes in no_period
      if (nrow(no_period) > 0 && "period" %in% names(df_period)) {
        no_period$period <- df_period$period[match(
          no_period$datetime,
          df_period$datetime
        )]
        no_period <- no_period[!is.na(no_period$period), , drop = FALSE]
        for (i in seq_len(nrow(no_period))) {
          DBI::dbExecute(
            con,
            "UPDATE continuous.measurements_continuous SET period = $1 WHERE datetime = $2 AND timeseries_id = $3",
            params = list(
              no_period$period[i],
              no_period$datetime[i],
              tsid
            )
          )
        }
      }

      # calculate_period can include extra database rows to determine cadence;
      # copy its result only into rows still missing a caller or method period.
      if ("period" %in% names(df_period)) {
        fallback_period <- df_period$period[match(
          df$datetime,
          df_period$datetime
        )]
        df$period[missing_period] <- as.character(
          fallback_period[missing_period]
        )
      }
    }

    if (overwrite == "all") {
      tmp_name <- paste0(
        "ac_tmp_measurement_keys_",
        as.integer(stats::runif(1, 1e7, 9e7))
      )
      tmp_ident <- as.character(DBI::dbQuoteIdentifier(con, tmp_name))
      DBI::dbExecute(
        con,
        paste0(
          "CREATE TEMP TABLE ",
          tmp_ident,
          " (datetime TIMESTAMPTZ PRIMARY KEY) ON COMMIT DROP"
        )
      )
      key_data <- data.table::data.table(datetime = unique(df$datetime))
      DBI::dbAppendTable(
        con,
        DBI::SQL(tmp_ident),
        key_data
      )
      DBI::dbExecute(
        con,
        paste0(
          "DELETE FROM continuous.measurements_continuous m ",
          "WHERE m.datetime BETWEEN $1 AND $2 ",
          "AND m.timeseries_id = $3 ",
          "AND NOT EXISTS (",
          "SELECT 1 FROM ",
          tmp_ident,
          " incoming WHERE incoming.datetime = m.datetime",
          ")"
        ),
        params = list(
          min(df$datetime),
          max(df$datetime),
          tsid
        )
      )
    } else if (overwrite == "no") {
      # If overwrite is "no", we remove any rows in df that conflict with existing data
      existing_datetimes <- DBI::dbGetQuery(
        con,
        paste0(
          "SELECT datetime FROM continuous.measurements_continuous WHERE datetime IN ('",
          paste(df$datetime, collapse = "', '"),
          "') AND timeseries_id = ",
          tsid,
          ";"
        )
      )$datetime
      if (length(existing_datetimes) > 0) {
        df <- df[!df$datetime %in% existing_datetimes, ]
      }
    }
    if (nrow(df) == 0) {
      stop(
        "addNewContinuous: No new data to add after applying overwrite rules. No changes have been made to the database."
      )
    }
    if (overwrite %in% c("all", "conflict")) {
      measurement_update_cols <- intersect(
        c("value", "period", "imputed", "no_source_update"),
        names(df)
      )
      dbAppendTableRLS(
        con,
        "continuous.measurements_continuous",
        df,
        on_conflict = "update",
        conflict_cols = c("timeseries_id", "datetime"),
        update_cols = measurement_update_cols
      )
    } else {
      dbAppendTableRLS(con, "continuous.measurements_continuous", df)
    }

    # Daily calculations and continuous.timeseries metadata are maintained
    # by database triggers on measurements_continuous.
  } # end commit_fx

  activeTrans <- dbTransBegin(con) # returns TRUE if a transaction is not already in progress and was set up, otherwise commit will happen in the original calling function.
  if (!activeTrans) {
    DBI::dbExecute(con, "SAVEPOINT add_new_continuous")
  }
  committed <- tryCatch(
    {
      commit_fx(con, df, last_data_point, tsid)
      utils::getFromNamespace("grade_after_import_if_data", "AquaCache")(
        con,
        tsid,
        df$datetime
      )
      validate_annotation_overlaps(
        con,
        c("grades", "approvals", "qualifiers", "owners", "contributors")
      )
      DBI::dbExecute(
        con,
        if (activeTrans) "COMMIT" else "RELEASE SAVEPOINT add_new_continuous"
      )
      TRUE
    },
    error = function(e) {
      if (!activeTrans) {
        DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT add_new_continuous")
        DBI::dbExecute(con, "RELEASE SAVEPOINT add_new_continuous")
        stop(e)
      }
      DBI::dbExecute(con, "ROLLBACK")
      warning(
        "addNewContinuous: Failed to append new data. ",
        conditionMessage(e),
        call. = FALSE
      )
      FALSE
    }
  )
  if (!committed) {
    return(invisible(NULL))
  }
  message(
    "addNewContinuous: Successfully added new data to timeseries_id ",
    tsid,
    "."
  )
  return(TRUE)
}
