# Functions to adjust the grade, qualifier, approval, owner, and contributor, and data sharing agreement of continuous-type data as it's appended to the database.

# Helper functions; not exported

# PostgreSQL stores timestamps to microsecond precision. Work on that grid
# explicitly when converting closed intervals to and from split boundaries.
annotation_shift <- function(datetime, microseconds) {
  as.POSIXct(
    (round(as.numeric(datetime) * 1e6) + microseconds) / 1e6,
    origin = "1970-01-01",
    tz = "UTC"
  )
}

annotation_covers <- function(datetime, start_dt, end_dt) {
  start_dt <= datetime & datetime <= end_dt
}

# Format exact query bounds without rounding a split endpoint to whole seconds.
annotation_timestamp_utc <- function(datetime) {
  microseconds <- round(as.numeric(datetime) * 1e6)
  finite <- is.finite(microseconds)
  seconds <- floor(microseconds[finite] / 1e6)
  remainder <- microseconds[finite] - seconds * 1e6
  value <- rep(NA_character_, length(datetime))
  value[finite] <- paste0(
    fmt(as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")),
    ifelse(remainder == 0, "", sprintf(".%06d", as.integer(remainder)))
  )
  infinite <- is.infinite(microseconds)
  value[infinite] <- ifelse(microseconds[infinite] > 0, "infinity", "-infinity")
  value
}

# Bind text with an explicit offset to retain PostgreSQL microseconds.
annotation_db_timestamp <- function(datetime) {
  value <- annotation_timestamp_utc(datetime)
  finite <- is.finite(as.numeric(datetime))
  value[finite] <- paste0(value[finite], "+00")
  value
}

# Resolve every token independently. Mixed ID/code inputs and missing values
# must not change how the following values are interpreted.
annotation_type_ids <- function(value, type_ids, codes) {
  text <- trimws(as.character(value))
  ids <- type_ids[match(text, codes)]
  numeric_id <- is.na(ids) & grepl("^[0-9]+$", text)
  ids[numeric_id] <- type_ids[match(
    suppressWarnings(as.integer(text[numeric_id])),
    type_ids
  )]
  ids[is.na(text) | !nzchar(text)] <- type_ids[match("UNS", codes)]
  ids[is.na(ids)] <- type_ids[match("UNK", codes)]
  ids
}

lock_annotation_series <- function(con, timeseries_id) {
  DBI::dbGetQuery(
    con,
    "SELECT pg_advisory_xact_lock(hashtext('continuous.annotation_write'), $1::integer)",
    params = list(timeseries_id)
  )
  invisible(NULL)
}

#' Check deferred annotation constraints inside the write transaction
#'
#' @param con An open AquaCache database connection.
#' @param tables Names of the continuous annotation tables to check.
#' @noRd
#' @keywords internal
validate_annotation_overlaps <- function(con, tables) {
  checks <- paste(paste0("continuous.", tables, "_no_overlap"), collapse = ", ")
  if ("qualifiers" %in% tables) {
    # Earlier patches enforce cross-type qualifier overlaps with a separate trigger.
    DBI::dbExecute(
      con,
      sprintf(
        "SET CONSTRAINTS %1$s IMMEDIATE;
         DO $legacy_qualifier_check$
         BEGIN
           IF EXISTS (
             SELECT FROM pg_catalog.pg_trigger
             WHERE tgrelid = 'continuous.qualifiers'::regclass
               AND tgname = 'check_special_qualifier_overlap'
               AND tgconstraint <> 0
           ) THEN
             SET CONSTRAINTS continuous.check_special_qualifier_overlap IMMEDIATE;
             SET CONSTRAINTS continuous.check_special_qualifier_overlap DEFERRED;
           END IF;
         END;
         $legacy_qualifier_check$;
         SET CONSTRAINTS %1$s DEFERRED",
        checks
      ),
      immediate = TRUE
    )
  } else {
    DBI::dbExecute(con, paste("SET CONSTRAINTS", checks, "IMMEDIATE"))
    DBI::dbExecute(con, paste("SET CONSTRAINTS", checks, "DEFERRED"))
  }
  invisible(NULL)
}

write_annotations <- function(con, timeseries_id, table, write) {
  active <- dbTransBegin(con)
  savepoint <- paste0("write_annotations_", table)
  if (!active) {
    DBI::dbExecute(con, paste("SAVEPOINT", savepoint))
  }
  tryCatch(
    {
      lock_annotation_series(con, timeseries_id)
      if (isTRUE(write())) {
        validate_annotation_overlaps(con, table)
      }
      DBI::dbExecute(
        con,
        if (active) "COMMIT" else paste("RELEASE SAVEPOINT", savepoint)
      )
    },
    error = function(e) {
      if (!active) {
        DBI::dbExecute(con, paste("ROLLBACK TO SAVEPOINT", savepoint))
        DBI::dbExecute(con, paste("RELEASE SAVEPOINT", savepoint))
        stop(e)
      }
      DBI::dbExecute(con, "ROLLBACK")
      warning(
        "Failed to update continuous.",
        table,
        " for series ",
        timeseries_id,
        ". ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}

# Keep one input value per PostgreSQL timestamp for exclusive annotations.
# For qualifiers keep distinct known codes and one placeholder only if the
# instant has no known code. Stable ordering retains the first equal-priority
# input (for qualifiers, the lowest rank).
annotation_prefer_input <- function(
  data,
  value_col,
  placeholder_ids,
  qualifiers = FALSE
) {
  value <- data[[value_col]]
  instant <- round(as.numeric(data$datetime) * 1e6)
  placeholder <- value %in% placeholder_ids
  if (!qualifiers) {
    rows <- order(instant, placeholder)
    return(data[rows[!duplicated(instant[rows])], , drop = FALSE])
  }
  rows <- order(instant, placeholder, data$rank)
  known_at <- unique(instant[!placeholder])
  rows <- rows[!placeholder[rows] | !instant[rows] %in% known_at]
  key <- data.frame(
    instant = instant[rows],
    type = ifelse(placeholder[rows], 0L, value[rows])
  )
  data[rows[!duplicated(key)], , drop = FALSE]
}

changed_annotation_ids <- function(original, proposed, id_col, type_col) {
  original <- original[
    order(original$start_dt, original$end_dt),
    ,
    drop = FALSE
  ]
  original[[id_col]][
    !segment_state_key(original, id_col, type_col) %in%
      segment_state_key(proposed, id_col, type_col)
  ]
}

#' @title Collapse segments with split
#' @description
#'  Collapse existing segments with new segments, splitting at boundaries and optionally bridging the latest existing segment to the next new segment if they have the same value.
#' @param exist A data.frame of existing segments with columns for id, timeseries_id, value, start_dt, and end_dt.
#' @param new_segments A data.frame of new segments with columns for id, timeseries_id, value, start_dt, and end_dt.
#' @param value_col The name of the column containing the value to compare for collapsing.
#' @param id_col The name of the column containing the unique identifier for segments.
#' @param timeseries_id The timeseries_id to assign to the final segments.
#' @param bridge_latest_extension Logical. If TRUE, if the latest existing segment ends before the earliest new segment starts and they have the same value, treat the existing segment as continuing through the start of the new segment instead of creating a brand-new trailing segment.
#' @param protection_col Optional logical column that distinguishes source-protected and source-managed segments. Segments are only collapsed when both their value and protection state match.
#' @param closed_ends Whether stored end timestamps are included. Data sharing
#'   agreements use an exclusive end.
#' @return A data.frame of segments with columns for id, timeseries_id, value, start_dt, and end_dt, where consecutive segments with the same value have been collapsed and the new segments have been integrated with the existing segments.
#' @noRd
#' @keywords internal

collapse_segments_with_split <- function(
  exist,
  new_segments,
  value_col,
  id_col,
  timeseries_id,
  bridge_latest_extension = FALSE,
  protection_col = NULL,
  closed_ends = TRUE
) {
  if (nrow(new_segments) == 0) {
    return(exist)
  }

  # Split using half-open spans internally, including spans one tick wide
  # for singleton observations. Store the last covered instant on return.
  if (closed_ends) {
    exist$end_dt <- annotation_shift(exist$end_dt, 1L)
    new_segments$end_dt <- annotation_shift(new_segments$end_dt, 1L)
  }

  exist <- exist[order(exist$start_dt, exist$end_dt), , drop = FALSE]
  new_segments <- new_segments[
    order(new_segments$start_dt, new_segments$end_dt),
    ,
    drop = FALSE
  ]

  if (!is.null(protection_col)) {
    if (!(protection_col %in% names(exist))) {
      exist[[protection_col]] <- FALSE
    }
    if (!(protection_col %in% names(new_segments))) {
      new_segments[[protection_col]] <- FALSE
    }
    exist[[protection_col]][is.na(exist[[protection_col]])] <- FALSE
    new_segments[[protection_col]][
      is.na(new_segments[[protection_col]])
    ] <- FALSE
  }

  if (bridge_latest_extension && nrow(exist) > 0) {
    latest_existing_idx <- which.max(exist$end_dt)
    first_new_idx <- which.min(new_segments$start_dt)

    if (
      length(latest_existing_idx) == 1 &&
        length(first_new_idx) == 1 &&
        exist$end_dt[latest_existing_idx] <
          new_segments$start_dt[first_new_idx] &&
        identical(
          exist[[value_col]][latest_existing_idx],
          new_segments[[value_col]][first_new_idx]
        ) &&
        (is.null(protection_col) ||
          identical(
            exist[[protection_col]][latest_existing_idx],
            new_segments[[protection_col]][first_new_idx]
          ))
    ) {
      # When appending new data with the same qualifying value, treat the
      # latest existing segment as continuing through the next imported block
      # instead of creating a brand-new trailing row.
      exist$end_dt[latest_existing_idx] <- new_segments$start_dt[first_new_idx]
    }
  }

  boundaries <- sort(unique(c(
    as.POSIXct(exist$start_dt, tz = "UTC"),
    as.POSIXct(exist$end_dt, tz = "UTC"),
    as.POSIXct(new_segments$start_dt, tz = "UTC"),
    as.POSIXct(new_segments$end_dt, tz = "UTC")
  )))

  rebuilt <- data.frame(
    start_dt = as.POSIXct(character()),
    end_dt = as.POSIXct(character()),
    value = numeric(),
    protected = logical(),
    stringsAsFactors = FALSE
  )

  if (length(boundaries) >= 2) {
    for (i in seq_len(length(boundaries) - 1)) {
      start_i <- boundaries[i]
      end_i <- boundaries[i + 1]
      if (start_i >= end_i) {
        next
      }

      new_match <- which(
        new_segments$start_dt <= start_i & new_segments$end_dt >= end_i
      )
      if (length(new_match) > 0) {
        value_i <- new_segments[[value_col]][new_match[1]]
        protected_i <- if (is.null(protection_col)) {
          FALSE
        } else {
          new_segments[[protection_col]][new_match[1]]
        }
      } else {
        old_match <- which(exist$start_dt <= start_i & exist$end_dt >= end_i)
        value_i <- if (length(old_match) > 0) {
          exist[[value_col]][old_match[1]]
        } else {
          NA
        }
        protected_i <- if (is.null(protection_col) || length(old_match) == 0) {
          FALSE
        } else {
          exist[[protection_col]][old_match[1]]
        }
      }

      if (!is.na(value_i)) {
        rebuilt <- rbind(
          rebuilt,
          data.frame(
            start_dt = start_i,
            end_dt = end_i,
            value = value_i,
            protected = protected_i
          )
        )
      }
    }
  }

  if (nrow(rebuilt) == 0) {
    rebuilt <- data.frame(
      start_dt = new_segments$start_dt,
      end_dt = new_segments$end_dt,
      value = new_segments[[value_col]],
      protected = if (is.null(protection_col)) {
        FALSE
      } else {
        new_segments[[protection_col]]
      }
    )
  }

  merged <- rebuilt[1, , drop = FALSE]
  if (nrow(rebuilt) > 1) {
    for (i in 2:nrow(rebuilt)) {
      same_value <- identical(merged$value[nrow(merged)], rebuilt$value[i])
      same_protection <- identical(
        merged$protected[nrow(merged)],
        rebuilt$protected[i]
      )
      contiguous <- identical(merged$end_dt[nrow(merged)], rebuilt$start_dt[i])
      if (same_value && same_protection && contiguous) {
        merged$end_dt[nrow(merged)] <- rebuilt$end_dt[i]
      } else {
        merged <- rbind(merged, rebuilt[i, , drop = FALSE])
      }
    }
  }

  final <- data.frame(
    id = NA,
    timeseries_id = timeseries_id,
    value = merged$value,
    start_dt = merged$start_dt,
    end_dt = merged$end_dt
  )

  names(final) <- c(id_col, "timeseries_id", value_col, "start_dt", "end_dt")
  if (!is.null(protection_col)) {
    final[[protection_col]] <- merged$protected
  }

  state_cols <- c(value_col, "start_dt", "end_dt")
  if (!is.null(protection_col)) {
    state_cols <- c(state_cols, protection_col)
  }
  used_ids <- integer()

  # Exact matches are aligned first so immutable source-protected intervals
  # retain their IDs even when new segments are inserted before them.
  for (i in seq_len(nrow(final))) {
    exact <- !is.na(exist[[id_col]])
    for (state_col in state_cols) {
      exact <- exact & exist[[state_col]] == final[[state_col]][i]
    }
    exact <- which(exact & !(exist[[id_col]] %in% used_ids))
    if (length(exact) > 0) {
      final[[id_col]][i] <- exist[[id_col]][exact[1]]
      used_ids <- c(used_ids, final[[id_col]][i])
    }
  }

  unused_ids <- exist[[id_col]][
    !is.na(exist[[id_col]]) & !(exist[[id_col]] %in% used_ids)
  ]
  for (i in which(is.na(final[[id_col]]))) {
    if (length(unused_ids) == 0) {
      break
    }
    final[[id_col]][i] <- unused_ids[1]
    used_ids <- c(used_ids, unused_ids[1])
    unused_ids <- unused_ids[-1]
  }

  remove_rows <- exist[
    !is.na(exist[[id_col]]) & !(exist[[id_col]] %in% used_ids),
    ,
    drop = FALSE
  ]
  if (nrow(remove_rows) > 0) {
    remove_rows <- remove_rows[,
      c(
        id_col,
        "timeseries_id",
        value_col,
        "start_dt",
        "end_dt",
        protection_col
      ),
      drop = FALSE
    ]
    remove_rows$timeseries_id <- -1
    final <- rbind(final, remove_rows)
  }

  if (closed_ends) {
    final$end_dt <- annotation_shift(final$end_dt, -1L)
  }
  final
}

build_attribute_segments <- function(data, value_col, id_col, timeseries_id) {
  data <- data[order(data$datetime), , drop = FALSE]
  if (!"no_source_update" %in% names(data)) {
    data$no_source_update <- FALSE
  }
  data$no_source_update[is.na(data$no_source_update)] <- FALSE
  starts <- which(c(
    TRUE,
    data[[value_col]][-1L] != utils::head(data[[value_col]], -1L) |
      data$no_source_update[-1L] != utils::head(data$no_source_update, -1L)
  ))
  ends <- c(starts[-1L] - 1L, nrow(data))
  segments <- data.frame(
    id = NA_integer_,
    timeseries_id = timeseries_id,
    value = data[[value_col]][starts],
    start_dt = data$datetime[starts],
    end_dt = data$datetime[ends],
    no_source_update = data$no_source_update[starts]
  )
  names(segments)[c(1L, 3L)] <- c(id_col, value_col)
  segments
}

# Only Patch 68's optional QC backfill runs these queries before Patch 72.
# Translate identifiers in fixed SQL templates, never in bound values.
annotation_range_sql <- function(con, sql) {
  if (!isTRUE(attr(con, "AquaCache.patch68", exact = TRUE))) {
    return(sql)
  }
  sql <- gsub("\\bstart_datetime\\b", "start_dt", sql)
  gsub("\\bend_datetime\\b", "end_dt", sql)
}

# Read all qualifier codes in the window, since a placeholder can conflict
# with any code, including codes the current writer does not manage.
read_qualifier_ranges <- function(con, timeseries_id, from, to) {
  DBI::dbGetQuery(
    con,
    annotation_range_sql(
      con,
      "SELECT qualifier_id, timeseries_id, qualifier_type_id, no_source_update,
              start_datetime AS start_dt, end_datetime AS end_dt
         FROM continuous.qualifiers
        WHERE timeseries_id = $1 AND start_datetime <= $3 AND end_datetime >= $2
        ORDER BY start_datetime, qualifier_id"
    ),
    params = list(
      timeseries_id,
      annotation_db_timestamp(from),
      annotation_db_timestamp(to)
    )
  )
}

reconcile_qualifier_ranges <- function(
  existing,
  incoming,
  placeholder_ids,
  source_update,
  sync_delete_ids = integer(),
  replace_known_ids = integer()
) {
  old_known <- !existing$qualifier_type_id %in% placeholder_ids
  new_known <- !incoming$qualifier_type_id %in% placeholder_ids
  protected <- existing$no_source_update %in% TRUE & source_update
  original_placeholders <- incoming[!new_known, ]
  known <- incoming[new_known, ]
  unknown <- clip_segments_around_protected(
    original_placeholders,
    rbind(existing[old_known | protected, ], known)
  )
  incoming <- rbind(known, unknown)

  discarded <- existing$qualifier_id %in%
    sync_delete_ids &
    !existing$qualifier_type_id %in% incoming$qualifier_type_id
  for (i in which(discarded & old_known)) {
    discarded[i] <- !any(
      original_placeholders$start_dt <= existing$end_dt[i] &
        original_placeholders$end_dt >= existing$start_dt[i]
    )
  }
  existing_parts <- existing[!discarded, ]

  result <- lapply(
    unique(c(existing_parts$qualifier_type_id, incoming$qualifier_type_id)),
    function(type) {
      stored <- existing_parts[existing_parts$qualifier_type_id == type, ]
      proposed <- incoming[incoming$qualifier_type_id == type, ]
      immutable <- stored$no_source_update %in% TRUE & source_update
      if (type %in% placeholder_ids) {
        # A known range can replace even a protected placeholder. Another
        # placeholder can only replace an editable range of a different code.
        protected_parts <- clip_segments_around_protected(
          stored[immutable, ],
          known,
          "qualifier_id"
        )
        editable <- clip_segments_around_protected(
          stored[!immutable, ],
          rbind(known, unknown[unknown$qualifier_type_id != type, ]),
          "qualifier_id"
        )
      } else {
        protected_parts <- stored[immutable, ]
        editable <- stored[!immutable, ]
        if (type %in% replace_known_ids) {
          editable <- clip_segments_around_protected(
            editable,
            known[known$qualifier_type_id != type, ],
            "qualifier_id"
          )
        }
        proposed <- clip_segments_around_protected(proposed, protected_parts)
      }
      rebuilt <- collapse_segments_with_split(
        editable,
        proposed,
        "qualifier_type_id",
        "qualifier_id",
        if (nrow(proposed)) {
          proposed$timeseries_id[1L]
        } else {
          stored$timeseries_id[1L]
        },
        protection_col = "no_source_update"
      )
      rbind(rebuilt[rebuilt$timeseries_id != -1, ], protected_parts)
    }
  )
  proposed <- if (length(result)) do.call(rbind, result) else existing[0, ]
  protected_unknown <- existing[protected & !old_known, ]
  override_ids <- changed_annotation_ids(
    protected_unknown,
    proposed,
    "qualifier_id",
    "qualifier_type_id"
  )
  list(
    segments = proposed,
    delete_ids = union(
      sync_delete_ids,
      setdiff(existing$qualifier_id, proposed$qualifier_id)
    ),
    override_protected_ids = override_ids
  )
}

#' @title Clip source-managed segments around protected intervals
#' @description Subtract immutable source-protected intervals from proposed
#' source-managed segments. Both endpoints are included, including when a
#' protected segment is a single observation.
#' @param segments Proposed segments.
#' @param protected Existing protected segments.
#' @return Proposed segments that do not overlap protected intervals.
#' @noRd
#' @keywords internal
clip_segments_around_protected <- function(segments, protected, id_col = NULL) {
  if (!nrow(segments) || !nrow(protected)) {
    return(segments)
  }

  # Union the blockers once and use binary searches to locate the cuts for
  # each segment. Closed endpoints are represented on the PostgreSQL grid.
  order_cuts <- order(protected$start_dt, protected$end_dt)
  cut_start <- round(as.numeric(protected$start_dt[order_cuts]) * 1e6)
  cut_end <- cummax(round(as.numeric(protected$end_dt[order_cuts]) * 1e6))
  new_cut <- c(TRUE, cut_start[-1L] > utils::head(cut_end, -1L) + 1)
  cut_start <- cut_start[new_cut]
  cut_end <- cut_end[c(new_cut[-1L], TRUE)]

  starts <- round(as.numeric(segments$start_dt) * 1e6)
  ends <- round(as.numeric(segments$end_dt) * 1e6)
  first <- findInterval(starts, cut_end, left.open = TRUE) + 1L
  last <- findInterval(ends, cut_start)
  affected <- which(first <= last)
  if (!length(affected)) {
    return(segments)
  }

  pieces <- lapply(affected, function(i) {
    j <- seq.int(first[i], last[i])
    from <- c(starts[i], cut_end[j] + 1)
    to <- c(cut_start[j] - 1, ends[i])
    # A cut reaching an infinite edge leaves no piece beyond that edge.
    keep <- from <= to &
      c(TRUE, cut_end[j] < ends[i]) &
      c(cut_start[j] > starts[i], TRUE)
    if (
      any(keep & (c(FALSE, cut_end[j] == -Inf) | c(cut_start[j] == Inf, FALSE)))
    ) {
      stop("Cannot split an annotation at an open infinite endpoint.")
    }
    result <- segments[rep(i, sum(keep)), , drop = FALSE]
    result$start_dt <- as.POSIXct(
      from[keep] / 1e6,
      origin = "1970-01-01",
      tz = "UTC"
    )
    result$end_dt <- as.POSIXct(
      to[keep] / 1e6,
      origin = "1970-01-01",
      tz = "UTC"
    )
    if (!is.null(id_col) && nrow(result) > 1L) {
      result[[id_col]][-1L] <- NA_integer_
    }
    result
  })
  result <- do.call(rbind, c(list(segments[-affected, , drop = FALSE]), pieces))
  result <- result[order(result$start_dt, result$end_dt), , drop = FALSE]
  rownames(result) <- NULL
  result
}

#' @title Segment state key
#' @description Create a unique key for a set of segments based on the id, timeseries_id, value, start_dt, and end_dt columns, to facilitate comparison of segment states.
#' @param data A data.frame of segments with columns for id, timeseries_id, value, start_dt, and end_dt.
#' @param id_col The name of the column containing the unique identifier for segments.
#' @param value_col The name of the column containing the value to compare for segment state.
#' @return A character vector where each element is a unique key representing the state of the segments in the input data.frame, constructed by concatenating the id, timeseries_id, value, start_dt, and end_dt for each segment.
#' @noRd
#' @keywords internal
segment_state_key <- function(data, id_col, value_col) {
  if (nrow(data) == 0) {
    return(character())
  }

  state_cols <- c(id_col, "timeseries_id", value_col, "start_dt", "end_dt")
  if ("no_source_update" %in% names(data)) {
    state_cols <- c(state_cols, "no_source_update")
  }
  data <- data[
    order(data$start_dt, data$end_dt),
    state_cols,
    drop = FALSE
  ]

  key <- paste(
    ifelse(is.na(data[[id_col]]), "NA", as.character(data[[id_col]])),
    ifelse(
      is.na(data$timeseries_id),
      "NA",
      as.character(data$timeseries_id)
    ),
    ifelse(
      is.na(data[[value_col]]),
      "NA",
      as.character(data[[value_col]])
    ),
    sprintf("%.0f", round(as.numeric(data$start_dt) * 1e6)),
    sprintf("%.0f", round(as.numeric(data$end_dt) * 1e6)),
    sep = "|"
  )
  if ("no_source_update" %in% names(data)) {
    key <- paste(key, data$no_source_update, sep = "|")
  }
  key
}

#' @title Segment state identical
#' @description Check if the state of two sets of segments is identical.
#' @param current A data.frame of the current segment state.
#' @param proposed A data.frame of the proposed segment state.
#' @param id_col The name of the column containing the unique identifier for segments.
#' @param value_col The name of the column containing the value to compare for segment state.
#' @return TRUE if the segment states are identical, FALSE otherwise.
#' @noRd
#' @keywords internal
segments_identical <- function(current, proposed, id_col, value_col) {
  identical(
    segment_state_key(current, id_col, value_col),
    segment_state_key(proposed, id_col, value_col)
  )
}

#' @title Get IDs for synchronization deletion
#' @description Retrieve the IDs of segments that should be deleted to synchronize with a remote data store, based on the timeseries_id and a minimum datetime threshold.
#' @param con A connection to the database.
#' @param table_name The schema-qualified name of the table to query for segments (e.g., "continuous.grades", "continuous.qualifiers", "continuous.approvals").
#' @param id_col The name of the column containing the unique identifier for segments in the specified table.
#' @param timeseries_id The timeseries_id for which to retrieve segment IDs.
#' @param min_datetime The minimum datetime threshold; segments with a start_dt greater than or equal to this value will be considered for deletion.
#' @param protect_source_updates If TRUE, exclude rows marked
#' `no_source_update` from deletion candidates.
#' @return An integer vector of segment IDs that should be deleted to synchronize with the remote data store. If no segments meet the criteria, an empty integer vector is returned.
#' @noRd
#' @keywords internal
get_sync_delete_ids <- function(
  con,
  table_name,
  id_col,
  timeseries_id,
  min_datetime,
  protect_source_updates = FALSE
) {
  protection_sql <- if (protect_source_updates) {
    " AND no_source_update IS FALSE"
  } else {
    ""
  }
  ids <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT %s FROM %s WHERE timeseries_id = $1 AND start_datetime >= $2%s;",
      id_col,
      table_name,
      protection_sql
    ),
    params = list(timeseries_id, annotation_db_timestamp(min_datetime))
  )

  if (nrow(ids) == 0) {
    return(integer())
  }

  ids[[1]]
}

adjust_exclusive_annotation <- function(
  con,
  timeseries_id,
  data,
  value_col,
  delete,
  source_update
) {
  table <- paste0(value_col, "s")
  relation <- paste0("continuous.", table)
  id_col <- paste0(value_col, "_id")
  type_col <- paste0(value_col, "_type_id")
  code_col <- paste0(value_col, "_type_code")
  write_annotations(con, timeseries_id, table, function() {
    if ("date" %in% names(data) && !"datetime" %in% names(data)) {
      data$datetime <- as.POSIXct(data$date, tz = "UTC")
    }
    if (
      !inherits(data$datetime, "POSIXct") || !nrow(data) || anyNA(data$datetime)
    ) {
      stop("Supply at least one valid POSIXct datetime.")
    }
    if (!value_col %in% names(data)) {
      stop("Missing column '", value_col, "'.")
    }
    if (source_update) {
      data$no_source_update <- FALSE
    }
    types <- DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT %s, %s FROM public.%s_types",
        type_col,
        code_col,
        value_col
      )
    )
    placeholder_ids <- types[[type_col]][types[[code_col]] %in% c("UNK", "UNS")]
    data[[type_col]] <- annotation_type_ids(
      data[[value_col]],
      types[[type_col]],
      types[[code_col]]
    )
    data <- annotation_prefer_input(data, type_col, placeholder_ids)
    min_dt <- min(data$datetime)
    window <- list(
      timeseries_id,
      annotation_db_timestamp(min_dt),
      annotation_db_timestamp(max(data$datetime))
    )
    columns <- paste(
      id_col,
      "timeseries_id",
      type_col,
      "start_datetime AS start_dt, end_datetime AS end_dt, no_source_update",
      sep = ", "
    )
    existing <- DBI::dbGetQuery(
      con,
      annotation_range_sql(
        con,
        sprintf(
          "WITH matched AS (
           SELECT %s FROM %s WHERE timeseries_id = $1 AND start_datetime <= $3 AND end_datetime >= $2
         ), latest AS (
           SELECT %s FROM %s WHERE timeseries_id = $1 AND NOT EXISTS (SELECT FROM matched)
           ORDER BY end_datetime DESC LIMIT 1
         ) SELECT * FROM matched UNION ALL SELECT * FROM latest ORDER BY start_dt",
          columns,
          relation,
          columns,
          relation
        )
      ),
      params = window
    )
    sync_delete_ids <- if (delete) {
      get_sync_delete_ids(
        con,
        relation,
        id_col,
        timeseries_id,
        min_dt,
        protect_source_updates = source_update
      )
    } else {
      integer()
    }

    incoming <- build_attribute_segments(data, type_col, id_col, timeseries_id)
    old_known <- !existing[[type_col]] %in% placeholder_ids
    new_known <- !incoming[[type_col]] %in% placeholder_ids
    older_protected <- existing$no_source_update %in% TRUE & source_update
    new_known_ranges <- clip_segments_around_protected(
      incoming[new_known, ],
      existing[older_protected & old_known, ]
    )
    new_placeholders <- clip_segments_around_protected(
      incoming[!new_known, ],
      existing[old_known | older_protected, ]
    )
    proposed <- collapse_segments_with_split(
      existing[!older_protected, ],
      rbind(new_known_ranges, new_placeholders),
      type_col,
      id_col,
      timeseries_id,
      bridge_latest_extension = !any(older_protected),
      protection_col = "no_source_update"
    )

    protected_unknown <- existing[older_protected & !old_known, ]
    retained_unknown <- clip_segments_around_protected(
      protected_unknown,
      new_known_ranges,
      id_col
    )
    override_ids <- changed_annotation_ids(
      protected_unknown,
      retained_unknown,
      id_col,
      type_col
    )
    proposed <- rbind(
      proposed,
      existing[older_protected & old_known, ],
      retained_unknown
    )

    reconcile_segment_changes(
      con,
      relation,
      id_col,
      type_col,
      type_col,
      existing,
      proposed,
      delete_ids = c(sync_delete_ids, override_ids),
      protection_col = "no_source_update",
      source_update = source_update,
      override_protected_ids = override_ids,
      placeholder_ids = placeholder_ids
    )
  })
}

#' @title Reconcile segment changes
#' @description Reconcile the changes between the existing state and proposed state of segments by performing the necessary deletions, updates, and insertions in the database to align with the proposed state.
#' @param con A connection to the database.
#' @param table_name The schema-qualified name of the table to update segments in (e.g., "continuous.grades", "continuous.qualifiers", "continuous.approvals").
#' @param id_col The name of the column containing the unique identifier for segments in the specified table.
#' @param value_col The name of the column containing the value to compare for segment state in the input data.frames.
#' @param db_value_col The name of the column containing the value to update in the database table.
#' @param existing_state A data.frame representing the existing state of segments, with columns for id, timeseries_id, value, start_dt, and end_dt.
#' @param proposed_state A data.frame representing the proposed state of segments, with columns for id, timeseries_id, value, start_dt, and end_dt.
#' @param delete_ids An integer vector of segment IDs that should be deleted as part of the reconciliation process, in addition to any deletions determined by comparing the existing and proposed states.
#' @param protection_col Optional source-protection column persisted with each
#' segment.
#' @param source_update If TRUE, database-level delete and update safeguards
#' prevent changes to protected rows.
#' @return TRUE if any changes were made to the database, FALSE if the existing state and proposed state are identical and no changes were necessary. The function performs the necessary deletions, updates, and insertions in the database to align with the proposed state.
#' @noRd
#' @keywords internal
reconcile_segment_changes <- function(
  con,
  table_name,
  id_col,
  value_col,
  db_value_col,
  existing_state,
  proposed_state,
  delete_ids = integer(),
  protection_col = NULL,
  source_update = FALSE,
  override_protected_ids = integer(),
  placeholder_ids = integer()
) {
  proposed_delete_ids <- proposed_state[
    proposed_state$timeseries_id == -1,
    id_col
  ]
  proposed_state <- proposed_state[
    proposed_state$timeseries_id != -1,
    ,
    drop = FALSE
  ]

  delete_ids <- unique(c(delete_ids, proposed_delete_ids))
  delete_ids <- delete_ids[!is.na(delete_ids)]

  kept_ids <- proposed_state[[id_col]]
  kept_ids <- unique(kept_ids[!is.na(kept_ids)])
  delete_ids <- setdiff(delete_ids, kept_ids)

  existing_remaining <- existing_state
  if (length(delete_ids) > 0) {
    existing_remaining <- existing_remaining[
      !(existing_remaining[[id_col]] %in% delete_ids),
      ,
      drop = FALSE
    ]
  }

  if (
    length(delete_ids) == 0 &&
      segments_identical(existing_remaining, proposed_state, id_col, value_col)
  ) {
    return(invisible(FALSE))
  }

  protection_sql <- ""
  if (source_update && !is.null(protection_col)) {
    protection_sql <- if (length(override_protected_ids)) {
      sprintf(
        " AND (%s IS FALSE OR (%s IN (%s) AND %s IN (%s)))",
        protection_col,
        id_col,
        paste(as.integer(override_protected_ids), collapse = ", "),
        db_value_col,
        paste(as.integer(placeholder_ids), collapse = ", ")
      )
    } else {
      paste0(" AND ", protection_col, " IS FALSE")
    }
  }
  if (length(delete_ids) > 0) {
    DBI::dbExecute(
      con,
      paste0(
        "DELETE FROM ",
        table_name,
        " WHERE ",
        id_col,
        " IN (",
        paste(delete_ids, collapse = ", "),
        ")",
        protection_sql,
        ";"
      )
    )
  }

  for (i in seq_len(nrow(proposed_state))) {
    proposed_row <- proposed_state[i, , drop = FALSE]
    if (!is.na(proposed_row[[id_col]])) {
      current_row <- existing_state[
        existing_state[[id_col]] == proposed_row[[id_col]],
        ,
        drop = FALSE
      ]
      if (
        nrow(current_row) == 1 &&
          segments_identical(current_row, proposed_row, id_col, value_col)
      ) {
        next
      }

      if (is.null(protection_col)) {
        update_sql <- sprintf(
          "UPDATE %s SET %s = $1, start_datetime = $2, end_datetime = $3 WHERE %s = $4;",
          table_name,
          db_value_col,
          id_col
        )
        update_params <- list(
          proposed_row[[value_col]][1],
          annotation_db_timestamp(proposed_row$start_dt[1]),
          annotation_db_timestamp(proposed_row$end_dt[1]),
          proposed_row[[id_col]][1]
        )
      } else {
        update_sql <- sprintf(
          "UPDATE %s SET %s = $1, start_datetime = $2, end_datetime = $3, %s = $4 WHERE %s = $5%s;",
          table_name,
          db_value_col,
          protection_col,
          id_col,
          protection_sql
        )
        update_params <- list(
          proposed_row[[value_col]][1],
          annotation_db_timestamp(proposed_row$start_dt[1]),
          annotation_db_timestamp(proposed_row$end_dt[1]),
          proposed_row[[protection_col]][1],
          proposed_row[[id_col]][1]
        )
      }
      DBI::dbExecute(
        con,
        annotation_range_sql(con, update_sql),
        params = update_params
      )
    } else {
      if (is.null(protection_col)) {
        insert_sql <- sprintf(
          "INSERT INTO %s (timeseries_id, %s, start_datetime, end_datetime) VALUES ($1, $2, $3, $4);",
          table_name,
          db_value_col
        )
        insert_params <- list(
          proposed_row$timeseries_id[1],
          proposed_row[[value_col]][1],
          annotation_db_timestamp(proposed_row$start_dt[1]),
          annotation_db_timestamp(proposed_row$end_dt[1])
        )
      } else {
        insert_sql <- sprintf(
          "INSERT INTO %s (timeseries_id, %s, start_datetime, end_datetime, %s) VALUES ($1, $2, $3, $4, $5);",
          table_name,
          db_value_col,
          protection_col
        )
        insert_params <- list(
          proposed_row$timeseries_id[1],
          proposed_row[[value_col]][1],
          annotation_db_timestamp(proposed_row$start_dt[1]),
          annotation_db_timestamp(proposed_row$end_dt[1]),
          proposed_row[[protection_col]][1]
        )
      }
      DBI::dbExecute(
        con,
        annotation_range_sql(con, insert_sql),
        params = insert_params
      )
    }
  }

  invisible(TRUE)
}

#' Adjust the grade of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'grades' and 'measurements_continuous' tables.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with columns for 'datetime' and 'grade'. 'datetime' should be POSIXct and 'grade' should either character (in which case it must refer to entries in column 'grade_type_code' of table 'grade_types' or integer/numeric, in which case it must refer to column 'grade_type_id' of the same table.
#' @param delete Logical. If TRUE, the function will delete grades which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#' @param source_update Logical. Set TRUE when `data` came from a source
#' adapter or synchronization workflow. Source protection is preserved where
#' a known grade does not replace an `UNK` or `UNS` placeholder. Manual calls
#' may set `data$no_source_update` explicitly.
#' @details Known grades take precedence over `UNK` and `UNS` on shared
#' timestamps. Covered portions of placeholders are removed, including when
#' the placeholder is source-protected.
#'
#' @return Modifies the 'grades' table in the database.
#' @export
#'

adjust_grade <- function(
  con,
  timeseries_id,
  data,
  delete = FALSE,
  source_update = FALSE
) {
  adjust_exclusive_annotation(
    con,
    timeseries_id,
    data,
    "grade",
    delete,
    source_update
  )
}


#' Adjust the qualifier of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'qualifiers' and 'measurements_continuous' tables.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with POSIXct `datetime` and `qualifier` codes or
#'   IDs. Multiple qualifiers at one timestamp can be comma-separated.
#' @param delete Logical. If TRUE, the function will delete qualifiers which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#' @param source_update Logical. Set TRUE when `data` came from a source
#' adapter or synchronization workflow. Source protection is preserved where
#' a known qualifier does not replace an `UNK` or `UNS` placeholder. Manual
#' calls may set `data$no_source_update` explicitly.
#'
#' @details
#' `UNK` and `UNS` are placeholders and cannot overlap another qualifier.
#' Known qualifiers take precedence over placeholders, including protected
#' placeholders. Uncovered portions retain the placeholder's protection flag.
#' Different known qualifier types can overlap.
#'
#' @return Modifies the 'qualifiers' table in the database.
#' @export

adjust_qualifier <- function(
  con,
  timeseries_id,
  data,
  delete = FALSE,
  source_update = FALSE
) {
  write_annotations(con, timeseries_id, "qualifiers", function() {
    if ("date" %in% names(data) && !"datetime" %in% names(data)) {
      data$datetime <- as.POSIXct(data$date, tz = "UTC")
    }
    if (
      !inherits(data$datetime, "POSIXct") || !nrow(data) || anyNA(data$datetime)
    ) {
      stop("Supply at least one valid POSIXct datetime.")
    }
    if (!"qualifier" %in% names(data)) {
      stop("Missing column 'qualifier'.")
    }
    if (source_update || !"no_source_update" %in% names(data)) {
      data$no_source_update <- FALSE
    }
    types <- DBI::dbGetQuery(
      con,
      "SELECT qualifier_type_id, qualifier_type_code FROM public.qualifier_types"
    )
    placeholder_ids <- types$qualifier_type_id[
      types$qualifier_type_code %in% c("UNK", "UNS")
    ]
    tokens <- strsplit(as.character(data$qualifier), "\\s*,\\s*")
    tokens[lengths(tokens) == 0L] <- list(NA_character_)
    data <- data.frame(
      datetime = rep(data$datetime, lengths(tokens)),
      qualifier_type_id = annotation_type_ids(
        unlist(tokens),
        types$qualifier_type_id,
        types$qualifier_type_code
      ),
      rank = sequence(lengths(tokens)),
      no_source_update = rep(data$no_source_update, lengths(tokens))
    )
    data <- annotation_prefer_input(
      data,
      "qualifier_type_id",
      placeholder_ids,
      qualifiers = TRUE
    )
    min_dt <- min(data$datetime)
    max_dt <- max(data$datetime)
    existing <- read_qualifier_ranges(con, timeseries_id, min_dt, max_dt)
    by_rank <- split(data, data$rank)
    incoming <- do.call(
      rbind,
      lapply(
        by_rank,
        build_attribute_segments,
        value_col = "qualifier_type_id",
        id_col = "qualifier_id",
        timeseries_id = timeseries_id
      )
    )

    # Extend the previous run of the same type only when the seam has no
    # incompatible coverage. Include its row in reconciliation to retain its ID.
    bridge_types <- setdiff(
      vapply(by_rank, function(rows) rows$qualifier_type_id[1L], integer(1)),
      existing$qualifier_type_id
    )
    if (length(bridge_types)) {
      previous <- DBI::dbGetQuery(
        con,
        "SELECT DISTINCT ON (qualifier_type_id)
                qualifier_id, timeseries_id, qualifier_type_id, no_source_update,
                start_datetime AS start_dt, end_datetime AS end_dt
           FROM continuous.qualifiers
          WHERE timeseries_id = $1 AND qualifier_type_id = ANY($2::int[]) AND end_datetime < $3
          ORDER BY qualifier_type_id, end_datetime DESC, qualifier_id",
        params = list(
          timeseries_id,
          qc_pg_int_array(bridge_types),
          annotation_db_timestamp(min_dt)
        )
      )
      for (i in seq_len(nrow(previous))) {
        prior <- previous[i, ]
        same <- which(incoming$qualifier_type_id == prior$qualifier_type_id)
        j <- same[which.min(incoming$start_dt[same])]
        if (incoming$no_source_update[j] != prior$no_source_update) {
          next
        }
        from <- annotation_shift(prior$end_dt, 1L)
        to <- annotation_shift(incoming$start_dt[j], -1L)
        if (from <= to) {
          seam <- rbind(
            read_qualifier_ranges(con, timeseries_id, from, to),
            incoming
          )
          different <- seam$qualifier_type_id != prior$qualifier_type_id
          incompatible <- different &
            (seam$qualifier_type_id %in%
              placeholder_ids |
              prior$qualifier_type_id %in% placeholder_ids)
          if (any(incompatible & seam$start_dt <= to & seam$end_dt >= from)) {
            next
          }
        }
        incoming$start_dt[j] <- from
        existing <- rbind(existing, prior)
      }
    }

    sync_delete_ids <- if (delete) {
      get_sync_delete_ids(
        con,
        "continuous.qualifiers",
        "qualifier_id",
        timeseries_id,
        min_dt,
        protect_source_updates = source_update
      )
    } else {
      integer()
    }
    plan <- reconcile_qualifier_ranges(
      existing,
      incoming,
      placeholder_ids,
      source_update,
      sync_delete_ids
    )
    reconcile_segment_changes(
      con,
      "continuous.qualifiers",
      "qualifier_id",
      "qualifier_type_id",
      "qualifier_type_id",
      existing,
      plan$segments,
      delete_ids = plan$delete_ids,
      protection_col = "no_source_update",
      source_update = source_update,
      override_protected_ids = plan$override_protected_ids,
      placeholder_ids = placeholder_ids
    )
  })
}


#' Adjust the approval of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'approvals' and 'measurements_continuous' tables.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with columns for 'datetime' and 'approval'. 'datetime' should be POSIXct and 'approval' should either character (in which case it must refer to entries in column 'approval_type_code' of table 'approval_types' or integer/numeric, in which case it must refer to column 'approval_type_id' of the same table.
#' @param delete Logical. If TRUE, the function will delete approvals which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#' @param source_update Logical. Set TRUE when `data` came from a source
#' adapter or synchronization workflow. Source protection is preserved where
#' a known approval does not replace an `UNK` or `UNS` placeholder. Manual
#' calls may set `data$no_source_update` explicitly.
#' @details Known approvals take precedence over `UNK` and `UNS` on shared
#' timestamps. Covered portions of placeholders are removed, including when
#' the placeholder is source-protected.
#'
#' @return Modifies the 'approvals' table in the database.
#' @export

adjust_approval <- function(
  con,
  timeseries_id,
  data,
  delete = FALSE,
  source_update = FALSE
) {
  adjust_exclusive_annotation(
    con,
    timeseries_id,
    data,
    "approval",
    delete,
    source_update
  )
}


#' Adjust time-ranged notes for a timeseries
#'
#' Inserts or updates free-text notes that apply to explicit datetime ranges.
#' Different notes may overlap. Rows with a `note_id` update that note. Rows
#' without one reuse an exact existing note or are inserted. When
#' `delete = TRUE`, stored notes beginning at or after the earliest supplied
#' `start_datetime` are removed unless they are included in `data`, matching the
#' synchronization boundary used by the other `adjust_*()` helpers.
#'
#' @param con A connection to the AquaCache database with write privileges on
#'   `continuous.notes`.
#' @param timeseries_id A single integer timeseries identifier.
#' @param data A data frame with `note`, `start_datetime`, and `end_datetime` columns.
#'   An optional
#'   `note_id` updates an existing row, and optional `no_source_update` values
#'   control protection from source synchronization.
#' @param delete Logical. If `TRUE`, remove stored notes beginning at or after
#'   the earliest supplied start datetime when they are not represented in
#'   `data`.
#' @param source_update Logical. Set `TRUE` for source-adapter or
#'   synchronization input. Protected stored rows are then left unchanged, and
#'   incoming rows cannot set `no_source_update`.
#'
#' @return Invisibly returns the integer `note_id` values of the adjusted rows.
#' @export
#'
adjust_note <- function(
  con,
  timeseries_id,
  data,
  delete = FALSE,
  source_update = FALSE
) {
  if (
    length(timeseries_id) != 1L ||
      is.na(timeseries_id) ||
      as.integer(timeseries_id) != timeseries_id
  ) {
    stop("`timeseries_id` must be one non-missing integer.")
  }
  timeseries_id <- as.integer(timeseries_id)

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.")
  }
  if (nrow(data) == 0L) {
    return(invisible(integer()))
  }

  data <- data.table::as.data.table(data.table::copy(data))
  required_columns <- c("note", "start_datetime", "end_datetime")
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      "`data` is missing required column(s): ",
      paste(missing_columns, collapse = ", "),
      "."
    )
  }

  if (!("note_id" %in% names(data))) {
    data[, note_id := NA_integer_]
  }
  if (!("no_source_update" %in% names(data))) {
    data[, no_source_update := FALSE]
  }

  data[, note := as.character(note)]
  if (any(is.na(data$note) | !nzchar(trimws(data$note)))) {
    stop("Every `note` must contain non-blank text.")
  }
  if (!inherits(data$start_datetime, "POSIXt")) {
    data[, start_datetime := as.POSIXct(start_datetime, tz = "UTC")]
  }
  if (!inherits(data$end_datetime, "POSIXt")) {
    data[, end_datetime := as.POSIXct(end_datetime, tz = "UTC")]
  }
  if (anyNA(data$start_datetime) || anyNA(data$end_datetime)) {
    stop("`start_datetime` and `end_datetime` must contain valid datetimes.")
  }
  if (any(data$start_datetime > data$end_datetime)) {
    stop("Every note must have `start_datetime <= end_datetime`.")
  }

  note_id_numeric <- suppressWarnings(as.numeric(as.character(data$note_id)))
  invalid_note_id <- !is.na(data$note_id) &
    (is.na(note_id_numeric) |
      note_id_numeric != floor(note_id_numeric) |
      note_id_numeric < 1 |
      note_id_numeric > .Machine$integer.max)
  if (any(invalid_note_id)) {
    stop("Every non-missing `note_id` must be a positive integer.")
  }
  data[, note_id := as.integer(note_id_numeric)]
  supplied_ids <- data$note_id[!is.na(data$note_id)]
  if (anyDuplicated(supplied_ids)) {
    stop("Each non-missing `note_id` may appear only once in `data`.")
  }
  data[, no_source_update := as.logical(no_source_update)]
  data[is.na(no_source_update), no_source_update := FALSE]
  if (isTRUE(source_update)) {
    data[, no_source_update := FALSE]
  }
  data.table::setorder(data, start_datetime, end_datetime, note_id)

  active <- dbTransBegin(con)
  tryCatch(
    {
      supplied_id_filter <- if (length(supplied_ids) > 0L) {
        paste0(
          " OR note_id IN (",
          paste(as.integer(supplied_ids), collapse = ", "),
          ")"
        )
      } else {
        ""
      }
      existing <- DBI::dbGetQuery(
        con,
        paste0(
          "SELECT note_id, note, start_datetime, end_datetime, no_source_update
             FROM continuous.notes
            WHERE timeseries_id = $1
              AND (start_datetime >= $2",
          supplied_id_filter,
          ")
            ORDER BY start_datetime, end_datetime, note_id"
        ),
        params = list(timeseries_id, min(data$start_datetime))
      )
      existing <- data.table::as.data.table(existing)

      missing_ids <- setdiff(supplied_ids, existing$note_id)
      if (length(missing_ids) > 0L) {
        stop(
          "The following `note_id` values do not belong to timeseries_id ",
          timeseries_id,
          ": ",
          paste(missing_ids, collapse = ", "),
          "."
        )
      }

      # Reuse exact existing rows when a synchronization source does not know
      # database IDs. This keeps repeated imports idempotent while still
      # allowing different notes to overlap.
      unassigned <- which(is.na(data$note_id))
      used_ids <- supplied_ids
      for (i in unassigned) {
        exact <- existing[
          !(note_id %in% used_ids) &
            note == data$note[[i]] &
            start_datetime == data$start_datetime[[i]] &
            end_datetime == data$end_datetime[[i]] &
            (no_source_update == data$no_source_update[[i]] |
              isTRUE(source_update)),
          note_id
        ]
        if (length(exact) > 0L) {
          data$note_id[[i]] <- exact[[1L]]
          used_ids <- c(used_ids, exact[[1L]])
        }
      }

      kept_ids <- data$note_id[!is.na(data$note_id)]
      if (isTRUE(delete)) {
        delete_ids <- existing$note_id[
          existing$start_datetime >= min(data$start_datetime) &
            !(existing$note_id %in% kept_ids) &
            (!isTRUE(source_update) | !existing$no_source_update)
        ]
        if (length(delete_ids) > 0L) {
          DBI::dbExecute(
            con,
            paste0(
              "DELETE FROM continuous.notes WHERE timeseries_id = $1 ",
              "AND note_id IN (",
              paste(as.integer(delete_ids), collapse = ", "),
              ")"
            ),
            params = list(timeseries_id)
          )
        }
      }

      for (i in seq_len(nrow(data))) {
        note_id <- data$note_id[[i]]
        if (!is.na(note_id)) {
          previous <- existing[existing$note_id == note_id]
          unchanged <- nrow(previous) == 1L &&
            identical(previous$note[[1L]], data$note[[i]]) &&
            identical(
              previous$start_datetime[[1L]],
              data$start_datetime[[i]]
            ) &&
            identical(previous$end_datetime[[1L]], data$end_datetime[[i]]) &&
            identical(
              previous$no_source_update[[1L]],
              data$no_source_update[[i]]
            )
          if (
            unchanged ||
              (isTRUE(source_update) &&
                nrow(previous) == 1L &&
                isTRUE(previous$no_source_update[[1L]]))
          ) {
            next
          }

          updated <- DBI::dbExecute(
            con,
            paste0(
              "UPDATE continuous.notes SET note = $1, start_datetime = $2, ",
              "end_datetime = $3, no_source_update = $4 ",
              "WHERE timeseries_id = $5 AND note_id = $6",
              if (isTRUE(source_update)) {
                " AND no_source_update IS FALSE"
              } else {
                ""
              }
            ),
            params = list(
              data$note[[i]],
              data$start_datetime[[i]],
              data$end_datetime[[i]],
              data$no_source_update[[i]],
              timeseries_id,
              note_id
            )
          )
          if (updated != 1L) {
            stop("Failed to update note_id ", note_id, ".")
          }
        } else {
          inserted <- DBI::dbGetQuery(
            con,
            "INSERT INTO continuous.notes (
               timeseries_id,
               note,
               start_datetime,
               end_datetime,
               no_source_update
             ) VALUES ($1, $2, $3, $4, $5)
             RETURNING note_id",
            params = list(
              timeseries_id,
              data$note[[i]],
              data$start_datetime[[i]],
              data$end_datetime[[i]],
              data$no_source_update[[i]]
            )
          )
          data$note_id[[i]] <- inserted$note_id[[1L]]
        }
      }

      if (active) {
        DBI::dbExecute(con, "COMMIT;")
      }
      invisible(data$note_id)
    },
    error = function(e) {
      if (active) {
        DBI::dbExecute(con, "ROLLBACK;")
      }
      warning(
        "adjust_note: Failed to commit changes to the database with error ",
        e$message
      )
      invisible(integer())
    }
  )
}


#' Adjust the owner of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'owners' and 'measurements_continuous' tables.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with columns for 'datetime' and 'owner'. 'datetime' should be POSIXct and 'owner' should be either character (in which case it must refer to entries in column 'name' of table 'organizations' or integer/numeric, in which case it must refer to column 'organization_id' of the same table.
#' @param delete Logical. If TRUE, the function will delete owners which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#'
#' @return Modifies the 'owners' table in the database.
#' @export

adjust_owner <- function(con, timeseries_id, data, delete = FALSE) {
  # Make sure that column 'owner' is not all NA
  if (all(is.na(data$owner))) {
    message(
      "adjust_owner: column 'owner' was all NA, skipped. Applies to timeseries_id ",
      timeseries_id,
      "."
    )
  }

  active <- dbTransBegin(con) # returns TRUE if a transaction is not already in progress and was set up, otherwise commit will happen in the original calling function.

  tryCatch(
    {
      # If a column 'date' and no column 'datetime' is present, rename 'date' to 'datetime' and convert to POSIXct
      if ("date" %in% names(data) & !"datetime" %in% names(data)) {
        data$datetime <- as.POSIXct(data$date, tz = "UTC")
        data <- data[, !names(data) == "date"]
      }
      # Ensure that 'datetime' is POSIXct
      if (!inherits(data$datetime[1], "POSIXct")) {
        stop("Column 'datetime' must be of class POSIXct.")
      }

      # Check if 'owner' is character, if so match those characters to 'name' in the 'organizations' table
      if (inherits(data$owner[1], "character")) {
        owner_table <- DBI::dbGetQuery(
          con,
          "SELECT organization_id, name FROM public.organizations;"
        )
        data$owner <- owner_table$organization_id[match(
          data$owner,
          owner_table$name
        )]
      }

      min_datetime <- annotation_db_timestamp(min(data$datetime))
      max_datetime <- annotation_db_timestamp(max(data$datetime))
      sync_delete_ids <- integer()

      if (delete) {
        sync_delete_ids <- get_sync_delete_ids(
          con,
          "continuous.owners",
          "owner_id",
          timeseries_id,
          min(data$datetime)
        )
      }

      # Get the data where at least one of the following is true:
      # has an end datetime within the range of the data
      # has a start datetime within the range of the data
      # has a start datetime before the range of the data and an end datetime after the range of the data
      # This leaves out entries that are entirely before or after the range of the data.
      exist <- DBI::dbGetQuery(
        con,
        sprintf(
          "WITH matched AS (
    SELECT owner_id, timeseries_id, organization_id, start_datetime AS start_dt, end_datetime AS end_dt
      FROM continuous.owners
     WHERE timeseries_id = %s
       AND (
         (end_datetime   BETWEEN '%s' AND '%s')
      OR (start_datetime BETWEEN '%s' AND '%s')
      OR (start_datetime <= '%s' AND end_datetime >= '%s')
       )
    ), fallback AS (
        SELECT owner_id, timeseries_id, organization_id, start_datetime AS start_dt, end_datetime AS end_dt
          FROM continuous.owners
         WHERE timeseries_id = %s
         ORDER BY end_datetime DESC
         LIMIT 1
    )
    SELECT * FROM matched
    UNION ALL
    SELECT * FROM fallback
     WHERE NOT EXISTS (SELECT 1 FROM matched)
    ORDER BY start_dt ASC;",
          timeseries_id,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          timeseries_id
        )
      )
      existing_state <- exist

      if (nrow(exist) == 0) {
        exist <- data.frame(
          owner_id = NA,
          timeseries_id = timeseries_id,
          organization_id = data$owner[1],
          start_dt = data$datetime[1],
          end_dt = data$datetime[1]
        )
      }
      # Collapse consecutive rows with the same owner using run-length encoding
      data <- data[order(data$datetime), ]
      runs <- rle(data$owner)
      ends <- cumsum(runs$lengths)
      starts <- c(1, utils::head(ends, -1) + 1)
      new_segments <- data.frame(
        owner_id = NA,
        timeseries_id = timeseries_id,
        organization_id = runs$values,
        start_dt = data$datetime[starts],
        end_dt = data$datetime[ends],
        stringsAsFactors = FALSE
      )

      exist <- collapse_segments_with_split(
        exist = exist,
        new_segments = new_segments,
        value_col = "organization_id",
        id_col = "owner_id",
        timeseries_id = timeseries_id,
        bridge_latest_extension = TRUE
      )

      # Now commit the changes to the database
      commit_fx <- function(con, exist, existing_state, sync_delete_ids) {
        reconcile_segment_changes(
          con = con,
          table_name = "continuous.owners",
          id_col = "owner_id",
          value_col = "organization_id",
          db_value_col = "organization_id",
          existing_state = existing_state,
          proposed_state = exist,
          delete_ids = sync_delete_ids
        )
      }

      commit_fx(con, exist, existing_state, sync_delete_ids)

      if (active) {
        DBI::dbExecute(con, "COMMIT;")
      }
    },
    error = function(e) {
      if (active) {
        DBI::dbExecute(con, "ROLLBACK;")
      }
      warning(
        "adjust_owner: Failed to commit changes to the database with error ",
        e$message
      )
    }
  )
} # End of adjust_owner function


#' Adjust the contributor of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'contributors' and 'measurements_continuous' tables.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with columns for 'datetime' and 'contributor'. 'datetime' should be POSIXct and 'contributor' should be either character (in which case it must refer to entries in column 'name' of table 'organizations' or integer/numeric, in which case it must refer to column 'organization_id' of the same table.
#' @param delete Logical. If TRUE, the function will delete contributors which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#'
#' @return Modifies the 'contributors' table in the database.
#' @export

adjust_contributor <- function(con, timeseries_id, data, delete = FALSE) {
  # Make sure that column 'contributor' is not all NA
  if (all(is.na(data$contributor))) {
    message(
      "adjust_contributor: column 'contributor' was all NA, skipped. Applies to timeseries_id ",
      timeseries_id,
      "."
    )
  }

  active <- dbTransBegin(con) # returns TRUE if a transaction is not already in progress and was set up, otherwise commit will happen in the original calling function.

  tryCatch(
    {
      # If a column 'date' and no column 'datetime' is present, rename 'date' to 'datetime' and convert to POSIXct
      if ("date" %in% names(data) & !"datetime" %in% names(data)) {
        data$datetime <- as.POSIXct(data$date, tz = "UTC")
        data <- data[, !names(data) == "date"]
      }
      # Ensure that 'datetime' is POSIXct
      if (!inherits(data$datetime[1], "POSIXct")) {
        stop("Column 'datetime' must be of class POSIXct.")
      }

      # Check if 'contributor' is character, if so match those characters to 'name' in the 'organizations' table
      if (inherits(data$contributor[1], "character")) {
        contributor_table <- DBI::dbGetQuery(
          con,
          "SELECT organization_id, name FROM public.organizations;"
        )
        data$contributor <- contributor_table$organization_id[match(
          data$contributor,
          contributor_table$name
        )]
      }

      min_datetime <- annotation_db_timestamp(min(data$datetime))
      max_datetime <- annotation_db_timestamp(max(data$datetime))
      sync_delete_ids <- integer()

      if (delete) {
        sync_delete_ids <- get_sync_delete_ids(
          con,
          "continuous.contributors",
          "contributor_id",
          timeseries_id,
          min(data$datetime)
        )
      }

      # Get the data where at least one of the following is true:
      # has an end datetime within the range of the data
      # has a start datetime within the range of the data
      # has a start datetime before the range of the data and an end datetime after the range of the data
      # This leaves out entries that are entirely before or after the range of the data.
      exist <- DBI::dbGetQuery(
        con,
        sprintf(
          "WITH matched AS (
    SELECT contributor_id, timeseries_id, organization_id, start_datetime AS start_dt, end_datetime AS end_dt
      FROM continuous.contributors
     WHERE timeseries_id = %s
       AND (
         (end_datetime   BETWEEN '%s' AND '%s')
      OR (start_datetime BETWEEN '%s' AND '%s')
      OR (start_datetime <= '%s' AND end_datetime >= '%s')
       )
    ), fallback AS (
        SELECT contributor_id, timeseries_id, organization_id, start_datetime AS start_dt, end_datetime AS end_dt
          FROM continuous.contributors
         WHERE timeseries_id = %s
         ORDER BY end_datetime DESC
         LIMIT 1
    )
    SELECT * FROM matched
    UNION ALL
    SELECT * FROM fallback
     WHERE NOT EXISTS (SELECT 1 FROM matched)
    ORDER BY start_dt ASC;",
          timeseries_id,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          timeseries_id
        )
      )
      existing_state <- exist

      if (nrow(exist) == 0) {
        exist <- data.frame(
          contributor_id = NA,
          timeseries_id = timeseries_id,
          organization_id = data$contributor[1],
          start_dt = data$datetime[1],
          end_dt = data$datetime[1]
        )
      }
      # Collapse consecutive rows with the same contributor using run-length encoding
      data <- data[order(data$datetime), ]
      runs <- rle(data$contributor)
      ends <- cumsum(runs$lengths)
      starts <- c(1, utils::head(ends, -1) + 1)
      new_segments <- data.frame(
        contributor_id = NA,
        timeseries_id = timeseries_id,
        organization_id = runs$values,
        start_dt = data$datetime[starts],
        end_dt = data$datetime[ends],
        stringsAsFactors = FALSE
      )

      exist <- collapse_segments_with_split(
        exist = exist,
        new_segments = new_segments,
        value_col = "organization_id",
        id_col = "contributor_id",
        timeseries_id = timeseries_id,
        bridge_latest_extension = TRUE
      )

      # Now commit the changes to the database
      commit_fx <- function(con, exist, existing_state, sync_delete_ids) {
        reconcile_segment_changes(
          con = con,
          table_name = "continuous.contributors",
          id_col = "contributor_id",
          value_col = "organization_id",
          db_value_col = "organization_id",
          existing_state = existing_state,
          proposed_state = exist,
          delete_ids = sync_delete_ids
        )
      }

      commit_fx(con, exist, existing_state, sync_delete_ids)

      if (active) {
        DBI::dbExecute(con, "COMMIT;")
      }
    },
    error = function(e) {
      if (active) {
        DBI::dbExecute(con, "ROLLBACK;")
      }
      warning(
        "adjust_contributor: Failed to commit changes to the database with error ",
        e$message
      )
    }
  )
} # End of adjust_contributor function


#' Adjust the data sharing agreement of a timeseries in the database
#'
#' @param con A connection to the database with write privileges to the 'timeseries_data_sharing_agreements' table.
#' @param timeseries_id The target timeseries_id
#' @param data A data.frame with columns for 'datetime' and 'data_sharing_agreement_id'. 'datetime' should be POSIXct and 'data_sharing_agreement_id' should refer to column 'document_id' of table 'files.documents'.
#' @param delete Logical. If TRUE, the function will delete data sharing agreements which come entirely after the start of 'data'. This ensures synchronization with remote data stores and is called as TRUE from the 'synchronize' functions.
#'
#' @return Modifies the 'timeseries_data_sharing_agreements' table in the database.
#' @export

adjust_data_sharing_agreement <- function(
  con,
  timeseries_id,
  data,
  delete = FALSE
) {
  if (
    "data_sharing_agreement" %in%
      names(data) &&
      !("data_sharing_agreement_id" %in% names(data))
  ) {
    data$data_sharing_agreement_id <- data$data_sharing_agreement
    data$data_sharing_agreement <- NULL
  }

  if (all(is.na(data$data_sharing_agreement_id))) {
    message(
      "adjust_data_sharing_agreement: column 'data_sharing_agreement_id' was all NA, skipped. Applies to timeseries_id ",
      timeseries_id,
      "."
    )
    return(invisible(NULL))
  }

  active <- dbTransBegin(con) # returns TRUE if a transaction is not already in progress and was set up, otherwise commit will happen in the original calling function.

  tryCatch(
    {
      # If a column 'date' and no column 'datetime' is present, rename 'date' to 'datetime' and convert to POSIXct
      if ("date" %in% names(data) & !"datetime" %in% names(data)) {
        data$datetime <- as.POSIXct(data$date, tz = "UTC")
        data <- data[, !names(data) == "date"]
      }
      # Ensure that 'datetime' is POSIXct
      if (!inherits(data$datetime[1], "POSIXct")) {
        stop("Column 'datetime' must be of class POSIXct.")
      }

      if (inherits(data$data_sharing_agreement_id[1], "character")) {
        data$data_sharing_agreement_id <- as.integer(
          data$data_sharing_agreement_id
        )
      }

      # Format the datetime to UTC. 'fmt' is a utility function in file utils.R
      min_datetime <- fmt(min(data$datetime))
      max_datetime <- fmt(max(data$datetime))
      sync_delete_ids <- integer()

      if (delete) {
        sync_delete_ids <- get_sync_delete_ids(
          con,
          "continuous.timeseries_data_sharing_agreements",
          "timeseries_data_sharing_agreement_id",
          timeseries_id,
          min(data$datetime)
        )
      }

      # Get the data where at least one of the following is true:
      # has an end datetime within the range of the data
      # has a start datetime within the range of the data
      # has a start datetime before the range of the data and an end datetime after the range of the data
      # This leaves out entries that are entirely before or after the range of the data.
      exist <- DBI::dbGetQuery(
        con,
        sprintf(
          "WITH matched AS (
    SELECT timeseries_data_sharing_agreement_id,
           timeseries_id,
           data_sharing_agreement_id,
           start_datetime AS start_dt,
           end_datetime AS end_dt
      FROM continuous.timeseries_data_sharing_agreements
     WHERE timeseries_id = %s
       AND (
         (end_datetime   BETWEEN '%s' AND '%s')
      OR (start_datetime BETWEEN '%s' AND '%s')
      OR (start_datetime <= '%s' AND end_datetime >= '%s')
       )
    ), fallback AS (
        SELECT timeseries_data_sharing_agreement_id,
               timeseries_id,
               data_sharing_agreement_id,
               start_datetime AS start_dt,
               end_datetime AS end_dt
          FROM continuous.timeseries_data_sharing_agreements
         WHERE timeseries_id = %s
         ORDER BY end_datetime DESC
         LIMIT 1
    )
    SELECT * FROM matched
    UNION ALL
    SELECT * FROM fallback
     WHERE NOT EXISTS (SELECT 1 FROM matched)
    ORDER BY start_dt ASC;",
          timeseries_id,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          min_datetime,
          max_datetime,
          timeseries_id
        )
      )
      existing_state <- exist

      if (nrow(exist) == 0) {
        exist <- data.frame(
          timeseries_data_sharing_agreement_id = NA,
          timeseries_id = timeseries_id,
          data_sharing_agreement_id = data$data_sharing_agreement_id[1],
          start_dt = data$datetime[1],
          end_dt = data$datetime[1]
        )
      }
      # Collapse consecutive rows with the same agreement using run-length encoding
      data <- data[order(data$datetime), ]
      runs <- rle(data$data_sharing_agreement_id)
      ends <- cumsum(runs$lengths)
      starts <- c(1, utils::head(ends, -1) + 1)
      new_segments <- data.frame(
        timeseries_data_sharing_agreement_id = NA,
        timeseries_id = timeseries_id,
        data_sharing_agreement_id = runs$values,
        start_dt = data$datetime[starts],
        end_dt = data$datetime[ends],
        stringsAsFactors = FALSE
      )

      exist <- collapse_segments_with_split(
        exist = exist,
        new_segments = new_segments,
        value_col = "data_sharing_agreement_id",
        id_col = "timeseries_data_sharing_agreement_id",
        timeseries_id = timeseries_id,
        closed_ends = FALSE
      )

      # Now commit the changes to the database
      commit_fx <- function(con, exist, existing_state, sync_delete_ids) {
        reconcile_segment_changes(
          con = con,
          table_name = "continuous.timeseries_data_sharing_agreements",
          id_col = "timeseries_data_sharing_agreement_id",
          value_col = "data_sharing_agreement_id",
          db_value_col = "data_sharing_agreement_id",
          existing_state = existing_state,
          proposed_state = exist,
          delete_ids = sync_delete_ids
        )
      }

      commit_fx(con, exist, existing_state, sync_delete_ids)

      if (active) {
        DBI::dbExecute(con, "COMMIT;")
      }
    },
    error = function(e) {
      if (active) {
        DBI::dbExecute(con, "ROLLBACK;")
      }
      warning(
        "adjust_data_sharing_agreement: Failed to commit changes to the database with error ",
        e$message
      )
    }
  )
} # End of adjust_data_sharing_agreement function
