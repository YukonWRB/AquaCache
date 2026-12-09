#' Refresh continuous forecasts
#'
#' Selects the active forecast assignment with the lowest fetch priority for
#' each eligible timeseries. Each registered updater is called once with its
#' selected series and assignment IDs. See [getNewContinuous()] for observations.
#'
#' @param con An AquaCache database connection. When `NULL`, opens and closes
#'   a connection using [AquaConnect()].
#' @param timeseries_id `"all"` or a vector of positive integer timeseries IDs.
#' @param active Use `"default"` to refresh active timeseries only, or `"all"`
#'   to include inactive timeseries. The source assignment must be active and
#'   its registry entry enabled in either mode.
#'
#' @return A data frame with the selected timeseries, assignment, source and
#'   updater, plus `state`, `rows_downloaded`, `rows_written` and `message`.
#'   The state is `updated` if rows were written, `no_new_data` if the updater
#'   wrote zero rows, `skipped` if it returned no result for the series, or
#'   `failed` if the updater failed. Failures are recorded per batch and other
#'   updaters continue. An empty selection returns a zero-row data frame.
#' @export
getNewContinuousForecasts <- function(
  con = NULL,
  timeseries_id = "all",
  active = c("default", "all")
) {
  active <- match.arg(active)
  ids <- if (identical(timeseries_id, "all")) {
    NA_character_
  } else {
    forecast_id_array(timeseries_id, "timeseries_id")
  }
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }

  status <- DBI::dbGetQuery(
    con,
    "SELECT DISTINCT ON (tsa.timeseries_id)
       tsa.timeseries_id, tsa.timeseries_source_adapter_id, tsa.source_fx,
       capability.forecast_update_fx
     FROM continuous.timeseries_source_adapters tsa
     JOIN continuous.timeseries t USING (timeseries_id)
     JOIN public.source_adapter_capabilities capability
       ON capability.source_fx = tsa.source_fx
      AND capability.data_domain = tsa.data_domain
     WHERE tsa.active AND tsa.fetch_priority IS NOT NULL
       AND capability.enabled AND capability.forecast_update_fx IS NOT NULL
       AND ($1 OR t.active)
       AND ($2::integer[] IS NULL OR tsa.timeseries_id = ANY($2::integer[]))
     ORDER BY tsa.timeseries_id, tsa.fetch_priority, tsa.timeseries_source_adapter_id",
    params = list(active == "all", ids)
  )
  status$state <- rep("skipped", nrow(status))
  status$rows_downloaded <- rep(NA_integer_, nrow(status))
  status$rows_written <- rep(NA_integer_, nrow(status))
  status$message <- rep(
    "Updater returned no result for the selected assignment.",
    nrow(status)
  )

  batches <- split(seq_len(nrow(status)), status$forecast_update_fx)
  for (updater_name in names(batches)) {
    batch <- batches[[updater_name]]
    series <- status$timeseries_id[batch]
    result <- tryCatch(
      {
        updater <- get0(
          updater_name,
          envir = asNamespace("AquaCache"),
          mode = "function",
          inherits = FALSE
        )
        if (is.null(updater)) {
          stop("Forecast updater ", updater_name, " is unavailable.")
        }
        summary <- updater(
          con = con,
          timeseries_ids = series,
          assignment_ids = status$timeseries_source_adapter_id[batch]
        )
        if (
          !is.data.frame(summary) ||
            !all(
              c("timeseries_id", "rows_downloaded", "rows_written") %in%
                names(summary)
            ) ||
            anyDuplicated(summary$timeseries_id) ||
            any(!summary$timeseries_id %in% series) ||
            !is.numeric(summary$rows_downloaded) ||
            !is.numeric(summary$rows_written) ||
            any(
              !is.finite(summary$rows_downloaded) | summary$rows_downloaded < 0
            ) ||
            any(!is.finite(summary$rows_written) | summary$rows_written < 0)
        ) {
          stop(
            "Forecast updater ",
            updater_name,
            " returned an invalid summary."
          )
        }
        summary
      },
      error = identity
    )

    if (inherits(result, "error")) {
      status$state[batch] <- "failed"
      status$message[batch] <- conditionMessage(result)
    } else {
      matched <- batch[match(result$timeseries_id, series)]
      status$rows_downloaded[matched] <- as.integer(result$rows_downloaded)
      status$rows_written[matched] <- as.integer(result$rows_written)
      status$state[matched] <- ifelse(
        result$rows_written > 0L,
        "updated",
        "no_new_data"
      )
      status$message[matched] <- NA_character_
    }
  }
  status
}

forecast_id_array <- function(ids, argument) {
  ids <- suppressWarnings(as.numeric(as.character(ids)))
  if (
    anyNA(ids) || any(ids < 1 | ids > .Machine$integer.max | ids != floor(ids))
  ) {
    stop(argument, " must contain positive integer IDs.", call. = FALSE)
  }
  paste0("{", paste(unique(as.integer(ids)), collapse = ","), "}")
}
