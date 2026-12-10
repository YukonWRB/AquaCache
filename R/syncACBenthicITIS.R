#' Check for and synchronize ITIS releases for benthic imports
#'
#' A recent check is served from the database. A due check retrieves only
#' the published archive checksum. With `refresh = TRUE`, a changed archive
#' is downloaded, verified and installed atomically. The active reference
#' remains available while a new release is prepared.
#'
#' @param con PostgreSQL connection. A cached check requires read access.
#'   Network checks and refreshes use a maintenance connection outside an
#'   open transaction.
#' @param refresh Install a newly detected release. Use `FALSE` for a quick
#'   module-load check and schedule the refresh in a separate worker if needed.
#' @param check_interval_days Days between successful checks, default seven.
#' @param force_check Check the upstream checksum even if the cache is fresh.
#'
#' @return A list with a status, installed release, checksum and lookup scope, available
#'   checksum, check timestamps, and a message on failure when available.
#' @export
syncACBenthicITIS <- function(
  con,
  refresh = TRUE,
  check_interval_days = 7,
  force_check = FALSE
) {
  stopifnot(
    is.logical(refresh),
    length(refresh) == 1L,
    !is.na(refresh),
    is.logical(force_check),
    length(force_check) == 1L,
    !is.na(force_check),
    is.numeric(check_interval_days),
    length(check_interval_days) == 1L,
    is.finite(check_interval_days),
    check_interval_days >= 0
  )
  recent <- function(when, max_age_days) {
    !is.na(when) && difftime(state$now, when, units = "days") < max_age_days
  }
  needs_check <- function() {
    if (force_check) {
      return(TRUE)
    }
    if (
      !is.na(state$last_attempt) &&
        (is.na(state$last_check) || state$last_attempt > state$last_check)
    ) {
      return(!recent(state$last_attempt, 1))
    }
    !recent(state$last_check, check_interval_days)
  }
  pending <- function() {
    !is.na(state$available_checksum) &&
      (!identical(state$available_checksum, state$installed_checksum) ||
        !identical(state$installed_scope, benthic_itis_scope))
  }
  result <- function(status, message = NULL) {
    c(
      list(status = status),
      as.list(state[c(
        "installed_release",
        "installed_checksum",
        "installed_scope",
        "available_checksum",
        "last_check",
        "last_attempt"
      )]),
      list(message = message)
    )
  }
  state <- read_benthic_itis_status(con)
  if (is.na(state$installed_checksum)) {
    stop(
      "Install the patch 76 benthic ITIS lookup before synchronizing it.",
      call. = FALSE
    )
  }
  if (!needs_check() && (!refresh || !pending())) {
    if (pending()) {
      return(result("update_available"))
    }
    if (
      !is.na(state$last_attempt) &&
        (is.na(state$last_check) || state$last_attempt > state$last_check)
    ) {
      return(result("check_deferred"))
    }
    return(result("current"))
  }
  if (!isTRUE(state$can_check) || (refresh && !isTRUE(state$can_refresh))) {
    return(result("maintenance_connection_required"))
  }
  if (dbTransCheck(con)) {
    stop(
      "Use a connection outside a transaction for an ITIS check or refresh.",
      call. = FALSE
    )
  }
  if (!advisory_lock_acquire(con, "benthic_itis_sync", 1L, wait = FALSE)) {
    return(result("sync_in_progress"))
  }
  on.exit(advisory_lock_release(con, "benthic_itis_sync", 1L), add = TRUE)
  state <- read_benthic_itis_status(con)
  if (needs_check()) {
    log_benthic_itis_event(con, "last_benthic_itis_check_attempt")
    checked <- tryCatch(itis_published_checksum(), error = identity)
    if (inherits(checked, "error")) {
      state <- read_benthic_itis_status(con)
      return(result("check_failed", conditionMessage(checked)))
    }
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(
        con,
        "UPDATE information.version_info SET version = $1 WHERE item = 'Benthic ITIS available checksum'",
        params = list(checked)
      )
      # Use the attempt timestamp so a successful check clears its failure backoff.
      DBI::dbExecute(
        con,
        "INSERT INTO information.internal_status (event, value)
         SELECT 'last_benthic_itis_check', value
         FROM information.internal_status WHERE event = 'last_benthic_itis_check_attempt'
         ON CONFLICT (event) DO UPDATE SET value = EXCLUDED.value"
      )
    })
    state <- read_benthic_itis_status(con)
  }
  if (!pending()) {
    return(result("current"))
  }
  if (!refresh) {
    return(result("update_available"))
  }
  if (!force_check && recent(state$last_refresh_attempt, 1 / 24)) {
    return(result("refresh_deferred"))
  }

  log_benthic_itis_event(con, "last_benthic_itis_refresh_attempt")
  downloaded <- tryCatch(
    {
      release <- download_benthic_itis_release(state$available_checksum)
      if (release$date < as.Date(state$installed_release)) {
        stop(
          "The published ITIS archive predates the installed release.",
          call. = FALSE
        )
      }
      DBI::dbWithTransaction(con, {
        replace_benthic_itis_reference(con, release, state$available_checksum)
        log_benthic_itis_event(con, "last_benthic_itis_sync")
      })
      TRUE
    },
    error = identity
  )
  state <- read_benthic_itis_status(con)
  if (inherits(downloaded, "error")) {
    return(result("refresh_failed", conditionMessage(downloaded)))
  }
  result("updated")
}

benthic_itis_scope <- "worldwide invertebrates"

read_benthic_itis_status <- function(con) {
  DBI::dbGetQuery(
    con,
    "SELECT clock_timestamp() AS now,
       (SELECT version FROM information.version_info WHERE item = 'Benthic ITIS release') AS installed_release,
       (SELECT version FROM information.version_info WHERE item = 'Benthic ITIS checksum') AS installed_checksum,
       (SELECT version FROM information.version_info WHERE item = 'Benthic ITIS lookup scope') AS installed_scope,
       (SELECT version FROM information.version_info WHERE item = 'Benthic ITIS available checksum') AS available_checksum,
       (SELECT value FROM information.internal_status WHERE event = 'last_benthic_itis_check') AS last_check,
       (SELECT value FROM information.internal_status WHERE event = 'last_benthic_itis_check_attempt') AS last_attempt,
       (SELECT value FROM information.internal_status WHERE event = 'last_benthic_itis_refresh_attempt') AS last_refresh_attempt,
       has_table_privilege('information.internal_status', 'INSERT')
         AND has_table_privilege('information.internal_status', 'UPDATE')
         AND has_table_privilege('information.version_info', 'UPDATE') AS can_check,
       has_table_privilege('discrete.benthic_itis_reference', 'INSERT')
         AND has_table_privilege('discrete.benthic_itis_reference', 'DELETE')
         AND has_table_privilege('discrete.benthic_itis_synonyms', 'INSERT')
         AND has_table_privilege('discrete.benthic_itis_synonyms', 'DELETE') AS can_refresh"
  )
}

log_benthic_itis_event <- function(con, event) {
  DBI::dbExecute(
    con,
    "INSERT INTO information.internal_status (event, value)
     VALUES ($1, clock_timestamp()) ON CONFLICT (event) DO UPDATE SET value = EXCLUDED.value",
    params = list(event)
  )
}

itis_published_checksum <- function() {
  response <- httr2::request("https://www.itis.gov/downloads/MD5SUMS") |>
    httr2::req_timeout(5) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  checksums <- trimws(strsplit(response, "\n", fixed = TRUE)[[1L]])
  pattern <- "^([[:xdigit:]]{32})[[:space:]]+\\*?itisSqlite\\.zip$"
  match <- checksums[grepl(pattern, checksums, ignore.case = TRUE)]
  if (length(match) != 1L) {
    stop(
      "ITIS did not publish a unique checksum for itisSqlite.zip.",
      call. = FALSE
    )
  }
  tolower(sub(pattern, "\\1", match, ignore.case = TRUE))
}

install_benthic_itis_reference <- function(con) {
  # Serialize patch installs with the release synchronizer.
  DBI::dbExecute(con, "SELECT pg_advisory_xact_lock(hashtext('benthic_itis_sync'), 1)")
  directory <- system.file(
    "patches",
    "patch_76",
    package = "AquaCache",
    mustWork = TRUE
  )
  path <- file.path(directory, "benthic_itis_reference.sql")
  DBI::dbExecute(
    con,
    paste(readLines(path, warn = FALSE), collapse = "\n"),
    immediate = TRUE
  )
  state <- read_benthic_itis_status(con)
  bundled_date <- as.Date("2026-11-23")
  bundled_checksum <- "9b79d765c093d7f877aa1bbe1160f63b"
  if (identical(state$installed_scope, benthic_itis_scope)) {
    return(invisible(FALSE))
  }
  if (!is.na(state$installed_release) &&
      as.Date(state$installed_release) >= bundled_date &&
      !identical(state$installed_checksum, bundled_checksum)) {
    # The synchronizer can expand a newer installation without rolling it back.
    return(invisible(FALSE))
  }
  release <- list(
    names = utils::read.csv(
      file.path(directory, "benthic_itis_names.csv.gz"),
      na.strings = "",
      encoding = "UTF-8"
    ),
    synonyms = utils::read.csv(file.path(
      directory,
      "benthic_itis_synonyms.csv.gz"
    )),
    date = bundled_date
  )
  replace_benthic_itis_reference(con, release, bundled_checksum)
  log_benthic_itis_event(con, "last_benthic_itis_sync")
  invisible(TRUE)
}

# Caller holds a transaction. Readers see one complete release via MVCC.
replace_benthic_itis_reference <- function(con, release, checksum) {
  records <- release$names
  links <- release$synonyms
  source <- match(links$synonym_tsn, records$itis_tsn)
  target <- match(links$accepted_tsn, records$itis_tsn)
  if (
    !nrow(records) ||
      !nrow(links) ||
      anyDuplicated(records$itis_tsn) ||
      !all(
        records$parent_tsn[!is.na(records$parent_tsn)] %in% records$itis_tsn
      ) ||
      anyNA(source) ||
      anyNA(target) ||
      !all(records$name_usage[source] %in% c("invalid", "not accepted")) ||
      !all(records$name_usage[target] %in% c("valid", "accepted"))
  ) {
    stop(
      "ITIS release has incomplete names, parents, or synonym links.",
      call. = FALSE
    )
  }
  records$invertebrate <- as.logical(records$invertebrate)
  if (is.null(records$source_release)) {
    records$source_release <- release$date
  }
  records$source_release[is.na(records$source_release)] <- release$date
  names(records)[names(records) == "taxon_name"] <- "scientific_name"
  DBI::dbExecute(
    con,
    "DELETE FROM discrete.benthic_itis_synonyms;
     DELETE FROM discrete.benthic_itis_reference;",
    immediate = TRUE
  )
  DBI::dbAppendTable(
    con,
    DBI::Id(schema = "discrete", table = "benthic_itis_reference"),
    records,
    copy = TRUE
  )
  DBI::dbAppendTable(
    con,
    DBI::Id(schema = "discrete", table = "benthic_itis_synonyms"),
    links,
    copy = TRUE
  )
  DBI::dbExecute(
    con,
    "UPDATE information.version_info
     SET version = CASE item WHEN 'Benthic ITIS release' THEN $1
       WHEN 'Benthic ITIS checksum' THEN $2 ELSE $3 END
     WHERE item IN ('Benthic ITIS release', 'Benthic ITIS checksum', 'Benthic ITIS lookup scope')",
    params = list(as.character(release$date), checksum, benthic_itis_scope)
  )
}

download_benthic_itis_release <- function(checksum) {
  archive <- tempfile("benthic-itis-", fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  httr2::request("https://www.itis.gov/downloads/itisSqlite.zip") |>
    httr2::req_timeout(900) |>
    httr2::req_perform(path = archive)

  read_benthic_itis_archive(archive, checksum)
}

read_benthic_itis_archive <- function(archive, checksum) {
  if (!identical(unname(tools::md5sum(archive)), checksum)) {
    stop(
      "The ITIS archive does not match its published checksum.",
      call. = FALSE
    )
  }
  archive_members <- utils::unzip(archive, list = TRUE)$Name
  pattern <- "^itisSqlite([0-9]{6})/ITIS\\.sqlite$"
  member <- grep(pattern, archive_members, value = TRUE)
  if (length(member) != 1L) {
    stop(
      "The ITIS archive does not contain a unique dated SQLite file.",
      call. = FALSE
    )
  }
  date <- as.Date(sub(pattern, "\\1", member), format = "%m%d%y")
  if (is.na(date)) {
    stop("The ITIS archive has an invalid release date.", call. = FALSE)
  }
  directory <- tempfile("benthic-itis-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE, after = FALSE)
  utils::unzip(archive, files = member, junkpaths = TRUE, exdir = directory)
  sqlite <- DBI::dbConnect(
    RSQLite::SQLite(),
    file.path(directory, basename(member)),
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE, after = FALSE)
  extract_benthic_itis_lookup(sqlite, date)
}

extract_benthic_itis_lookup <- function(sqlite, date) {
  animals <- DBI::dbGetQuery(
    sqlite,
    "SELECT t.tsn, nullif(t.parent_tsn, 0) AS parent_tsn,
       t.name_usage = 'valid' AS valid_name,
       t.complete_name = 'Animalia' AND t.parent_tsn = 0 AS animal_root,
       t.complete_name = 'Vertebrata' AND t.name_usage = 'valid' AS vertebrate_root
     FROM kingdoms k JOIN taxonomic_units t USING (kingdom_id)
     WHERE k.kingdom_name = 'Animalia'"
  )
  root <- which(animals$animal_root == 1L & animals$valid_name == 1L)
  if (length(root) != 1L || sum(animals$vertebrate_root == 1L) != 1L) {
    stop("ITIS must identify one Animalia root and one Vertebrata branch.", call. = FALSE)
  }

  # Traverse the official parent tree, keeping invertebrate names at any
  # standing. Only complete, valid lineages qualify as import candidates.
  eligible <- which(animals$vertebrate_root == 0L)
  parents <- match(animals$parent_tsn[eligible], animals$tsn)
  included <- valid <- rep(FALSE, nrow(animals))
  level <- root
  valid[root] <- TRUE
  while (length(level)) {
    included[level] <- TRUE
    children <- which(!included[eligible] & parents %in% level)
    level <- eligible[children]
    valid[level] <- animals$valid_name[level] == 1L & valid[parents[children]]
  }
  DBI::dbWriteTable(
    sqlite,
    "invertebrate_names",
    data.frame(tsn = animals$tsn[included], valid_lineage = as.integer(valid[included])),
    temporary = TRUE
  )
  DBI::dbExecute(sqlite, "CREATE UNIQUE INDEX invertebrate_names_tsn ON invertebrate_names (tsn)")

  # Find synonyms through their target even when they have no parent. Keep
  # every target of a selected synonym so split names stay ambiguous.
  DBI::dbExecute(
    sqlite,
    "CREATE TEMP TABLE selected_itis AS
     WITH RECURSIVE included(tsn) AS (
       SELECT tsn FROM invertebrate_names
       UNION SELECT s.tsn FROM synonym_links s JOIN invertebrate_names i ON i.tsn = s.tsn_accepted
       UNION SELECT t.parent_tsn FROM included JOIN taxonomic_units t USING (tsn) WHERE t.parent_tsn > 0
       UNION SELECT s.tsn_accepted FROM included JOIN synonym_links s USING (tsn)
     )
     SELECT tsn FROM included"
  )
  DBI::dbExecute(
    sqlite,
    "CREATE UNIQUE INDEX selected_itis_tsn ON selected_itis (tsn)"
  )
  records <- DBI::dbGetQuery(
    sqlite,
    "SELECT t.tsn AS itis_tsn, nullif(t.parent_tsn, 0) AS parent_tsn,
       trim(t.complete_name) AS taxon_name,
       trim(coalesce(t.unit_name1, '') || ' ' || coalesce(t.unit_name2, '') || ' ' ||
            coalesce(t.unit_name3, '') || ' ' || coalesce(t.unit_name4, '')) AS name_without_rank,
       trim(k.kingdom_name) AS kingdom, trim(r.rank_name) AS taxon_rank, t.name_usage,
       coalesce(n.valid_lineage, 0) AS invertebrate
     FROM selected_itis i CROSS JOIN taxonomic_units t USING (tsn)
     JOIN kingdoms k ON k.kingdom_id = t.kingdom_id
     JOIN taxon_unit_types r ON r.kingdom_id = t.kingdom_id AND r.rank_id = t.rank_id
     LEFT JOIN invertebrate_names n ON n.tsn = t.tsn
     ORDER BY t.tsn"
  )
  if (
    nrow(records) !=
      DBI::dbGetQuery(sqlite, "SELECT count(*) AS n FROM selected_itis")$n
  ) {
    stop(
      "The ITIS archive has incomplete taxonomy or rank records.",
      call. = FALSE
    )
  }
  records$name_without_rank <- gsub(
    "[[:space:]]+",
    " ",
    records$name_without_rank
  )
  links <- DBI::dbGetQuery(
    sqlite,
    "SELECT DISTINCT s.tsn AS synonym_tsn, s.tsn_accepted AS accepted_tsn
     FROM selected_itis i JOIN synonym_links s USING (tsn)
     ORDER BY s.tsn, s.tsn_accepted"
  )
  list(names = records, synonyms = links, date = date)
}
