#' Import benthic taxa with optional ITIS verification
#'
#' Supplied ITIS Taxonomic Serial Numbers (TSNs) are checked against the
#' database ITIS reference. TSNs outside the reference are checked with the public
#' ITIS service before the catalogue is written. A synonym with one valid
#' target uses that target's TSN. The import adds missing ancestors and
#' reuses existing catalogue IDs. A taxon with no TSN can be added using a
#' local name, a rank from `discrete.benthic_taxon_ranks`, and an optional
#' local parent ID.
#'
#' @param con A PostgreSQL connection with permission to edit the benthic
#'   catalogue. Importing a new formal rank also requires permission to add it
#'   to the rank catalogue.
#' @param taxa A data frame with columns `itis_tsn`, `taxon_name`,
#'   `taxon_rank`, and `parent_taxon_id` as applicable. For a supplied TSN,
#'   name and rank can be provided to check the identification. ITIS supplies
#'   its parent lineage. For a local entry, supply name and rank and optionally
#'   the ID of an existing parent.
#'
#' @return A data frame in input order with the local `taxon_id`, the
#'   `submitted_itis_tsn`, and the stored `itis_tsn`.
#' @export
addACBenthicTaxa <- function(con, taxa) {
  taxa <- benthic_taxa_input(taxa)
  local <- is.na(taxa$itis_tsn)
  if (any(local & (is.na(taxa$taxon_name) | is.na(taxa$taxon_rank)))) {
    stop(
      "Entries without an ITIS TSN need a taxon name and rank.",
      call. = FALSE
    )
  }
  if (any(!local & !is.na(taxa$parent_taxon_id))) {
    stop(
      "Use parent_taxon_id for local entries. ITIS-linked entries use the verified lineage.",
      call. = FALSE
    )
  }
  if (nrow(taxa) == 0L) {
    return(data.frame(
      taxon_id = integer(),
      submitted_itis_tsn = integer(),
      itis_tsn = integer()
    ))
  }

  submitted <- taxa$itis_tsn
  if (any(!local)) {
    verified <- verify_benthic_itis_taxa(taxa[!local, ], con)
    taxa$itis_tsn[!local] <- verified$accepted_tsn
  }
  taxa$input_row <- seq_len(nrow(taxa))
  import <- function() {
    DBI::dbExecute(
      con,
      "CREATE TEMP TABLE benthic_taxa_import (
         input_row integer PRIMARY KEY, itis_tsn integer, taxon_name text,
         taxon_rank text, parent_taxon_id integer
       ) ON COMMIT DROP"
    )
    DBI::dbAppendTable(
      con,
      DBI::Id(schema = "pg_temp", table = "benthic_taxa_import"),
      taxa,
      copy = TRUE
    )
    if (any(!local)) {
      seed_benthic_taxa(con, verified$lineage)
    }
    if (any(local)) {
      DBI::dbExecute(
        con,
        "LOCK TABLE discrete.benthic_taxa IN SHARE ROW EXCLUSIVE MODE"
      )
      missing_rank <- DBI::dbGetQuery(
        con,
        "SELECT DISTINCT input.taxon_rank FROM pg_temp.benthic_taxa_import input
         WHERE input.itis_tsn IS NULL AND NOT EXISTS (
           SELECT FROM discrete.benthic_taxon_ranks rank WHERE rank.taxon_rank = input.taxon_rank
         ) ORDER BY input.taxon_rank"
      )$taxon_rank
      if (length(missing_rank)) {
        stop(
          "Unknown benthic rank: ",
          paste(missing_rank, collapse = ", "),
          call. = FALSE
        )
      }
      DBI::dbExecute(
        con,
        "INSERT INTO discrete.benthic_taxa (parent_taxon_id, taxon_name, taxon_rank_id)
         SELECT DISTINCT input.parent_taxon_id, input.taxon_name, rank.taxon_rank_id
         FROM pg_temp.benthic_taxa_import input
         JOIN discrete.benthic_taxon_ranks rank USING (taxon_rank)
         WHERE input.itis_tsn IS NULL
         ON CONFLICT (parent_taxon_id, taxon_rank_id, taxon_name) DO NOTHING"
      )
    }
    result <- DBI::dbGetQuery(
      con,
      "SELECT taxon_id, itis_tsn FROM (
         SELECT input.input_row, t.taxon_id, t.itis_tsn
         FROM pg_temp.benthic_taxa_import input JOIN discrete.benthic_taxa t USING (itis_tsn)
         UNION ALL
         SELECT input.input_row, t.taxon_id, t.itis_tsn
         FROM pg_temp.benthic_taxa_import input
         JOIN discrete.benthic_taxon_ranks rank USING (taxon_rank)
         JOIN discrete.benthic_taxa t ON t.taxon_rank_id = rank.taxon_rank_id
           AND t.taxon_name = input.taxon_name
           AND t.parent_taxon_id IS NOT DISTINCT FROM input.parent_taxon_id
         WHERE input.itis_tsn IS NULL
       ) matched ORDER BY input_row"
    )
    stopifnot(nrow(result) == nrow(taxa))
    DBI::dbExecute(con, "DROP TABLE pg_temp.benthic_taxa_import")
    data.frame(
      taxon_id = result$taxon_id,
      submitted_itis_tsn = submitted,
      itis_tsn = result$itis_tsn
    )
  }

  if (!dbTransCheck(con)) {
    return(DBI::dbWithTransaction(con, import()))
  }
  DBI::dbExecute(con, "SAVEPOINT benthic_taxa_import")
  result <- tryCatch(import(), error = function(error) {
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT benthic_taxa_import")
    DBI::dbExecute(con, "RELEASE SAVEPOINT benthic_taxa_import")
    stop(error)
  })
  DBI::dbExecute(con, "RELEASE SAVEPOINT benthic_taxa_import")
  result
}

benthic_taxa_input <- function(taxa) {
  fields <- c("itis_tsn", "taxon_name", "taxon_rank", "parent_taxon_id")
  if (
    !is.data.frame(taxa) ||
      !all(names(taxa) %in% fields) ||
      anyDuplicated(names(taxa))
  ) {
    stop(
      "Supply a data frame with benthic taxon names, ranks, parent IDs, or ITIS TSNs.",
      call. = FALSE
    )
  }
  for (field in setdiff(fields, names(taxa))) {
    taxa[[field]] <- rep(NA_character_, nrow(taxa))
  }
  for (field in fields) {
    taxa[[field]] <- trimws(as.character(taxa[[field]]))
    taxa[[field]][taxa[[field]] %in% ""] <- NA_character_
  }
  for (field in c("itis_tsn", "parent_taxon_id")) {
    value <- suppressWarnings(as.numeric(taxa[[field]]))
    if (
      any(
        !is.na(taxa[[field]]) &
          (!is.finite(value) |
            value <= 0 |
            value > .Machine$integer.max |
            value != trunc(value))
      )
    ) {
      stop(field, " must be a positive integer or blank.", call. = FALSE)
    }
    taxa[[field]] <- as.integer(value)
  }
  taxa$taxon_rank <- tolower(taxa$taxon_rank)
  taxa
}

seed_benthic_taxa <- function(con, lineage) {
  sql <- system.file(
    "patches",
    "patch_76",
    "benthic_taxa_seed.sql",
    package = "AquaCache",
    mustWork = TRUE
  )
  DBI::dbExecute(
    con,
    "CREATE TEMP TABLE benthic_taxa_seed_input (
       itis_tsn integer PRIMARY KEY, parent_tsn integer,
       taxon_name text NOT NULL, taxon_rank text NOT NULL
     ) ON COMMIT DROP"
  )
  DBI::dbAppendTable(
    con,
    DBI::Id(schema = "pg_temp", table = "benthic_taxa_seed_input"),
    lineage,
    copy = TRUE
  )
  # Keep the existing IDs stable throughout the seed check and merge.
  DBI::dbExecute(
    con,
    "LOCK TABLE discrete.benthic_taxa IN SHARE ROW EXCLUSIVE MODE"
  )
  pending <- DBI::dbGetQuery(
    con,
    "SELECT EXISTS (
       SELECT FROM pg_temp.benthic_taxa_seed_input seed
       WHERE NOT EXISTS (SELECT FROM discrete.benthic_taxa local WHERE local.itis_tsn = seed.itis_tsn)
     ) AS pending"
  )$pending
  if (!pending) {
    DBI::dbExecute(con, "DROP TABLE pg_temp.benthic_taxa_seed_input")
    return(invisible(0L))
  }
  if (nrow(lineage) >= 1000L) {
    DBI::dbExecute(
      con,
      "CREATE INDEX ON pg_temp.benthic_taxa_seed_input (parent_tsn);
       ANALYZE pg_temp.benthic_taxa_seed_input;",
      immediate = TRUE
    )
  }
  DBI::dbExecute(
    con,
    paste(readLines(sql, warn = FALSE), collapse = "\n"),
    immediate = TRUE
  )
}

fetch_benthic_itis_terms <- function(tsns) {
  result <- list()
  tsns <- unique(as.character(tsns))
  if (length(tsns) == 0L) {
    return(result)
  }
  for (start in seq.int(1L, length(tsns), by = 100L)) {
    batch <- tsns[start:min(start + 99L, length(tsns))]
    request <- httr2::request("https://services.itis.gov/") |>
      httr2::req_url_query(
        q = paste0("tsn:(", paste(batch, collapse = " OR "), ")"),
        fl = "tsn,nameWInd,nameWOInd,kingdom,rank,usage,parentTSN,acceptedTSN,hierarchyTSN",
        rows = length(batch),
        wt = "json"
      ) |>
      httr2::req_timeout(15) |>
      httr2::req_retry(max_tries = 3)
    records <- tryCatch(
      {
        response <- httr2::resp_body_json(httr2::req_perform(request))$response
        if (is.null(response$docs)) {
          stop("ITIS returned no search results field.")
        }
        response$docs
      },
      error = function(error) {
        stop(
          "Could not verify TSNs with ITIS. ",
          conditionMessage(error),
          call. = FALSE
        )
      }
    )
    keys <- vapply(records, `[[`, character(1), "tsn")
    stopifnot(all(keys %in% batch), !anyDuplicated(keys))
    result[keys] <- records
  }
  missing <- setdiff(tsns, names(result))
  if (length(missing)) {
    stop(
      "ITIS returned no record for TSN ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  result
}

verify_benthic_itis_taxa <- function(taxa, con = NULL) {
  snapshot <- if (is.null(con)) {
    benthic_itis_snapshot()
  } else {
    benthic_itis_lookup(con, taxa$itis_tsn)
  }
  available <- taxa$itis_tsn %in% snapshot$names$itis_tsn
  accepted <- integer(nrow(taxa))
  evidence <- list()
  for (offline in intersect(c(TRUE, FALSE), available)) {
    selected <- available == offline
    fetch <- if (offline) {
      function(tsns) snapshot_benthic_itis_terms(tsns, snapshot)
    } else {
      fetch_benthic_itis_terms
    }
    checked <- verify_benthic_itis_terms(taxa[selected, ], fetch)
    accepted[selected] <- checked$accepted_tsn
    evidence[[length(evidence) + 1L]] <- checked$lineage
  }
  lineage <- do.call(rbind, evidence)
  lineage <- lineage[!duplicated(lineage$itis_tsn), ]
  list(accepted_tsn = accepted, lineage = lineage)
}

verify_benthic_itis_terms <- function(taxa, fetch) {
  keys <- as.character(taxa$itis_tsn)
  terms <- fetch(keys)
  accepted <- vapply(
    terms[keys],
    function(term) {
      if (!identical(term$kingdom, "Animalia")) {
        stop(
          "ITIS TSN ",
          term$tsn,
          " is outside the animal kingdom.",
          call. = FALSE
        )
      }
      if (identical(term$usage, "valid")) {
        return(term$tsn)
      }
      target <- unlist(term$acceptedTSN, use.names = FALSE)
      if (length(target) != 1L || !grepl("^[1-9][0-9]*$", target)) {
        stop(
          "ITIS TSN ",
          term$tsn,
          " has no single valid target. Supply the verified valid-name TSN.",
          call. = FALSE
        )
      }
      target
    },
    character(1),
    USE.NAMES = FALSE
  )
  terms <- c(terms, fetch(setdiff(accepted, names(terms))))

  lineages <- lapply(terms[unique(accepted)], function(term) {
    path <- unlist(
      strsplit(as.character(unlist(term$hierarchyTSN)), "$", fixed = TRUE),
      use.names = FALSE
    )
    path <- path[nzchar(path)]
    if (!term$tsn %in% path || !all(grepl("^[1-9][0-9]*$", path))) {
      stop(
        "ITIS returned no complete hierarchy for TSN ",
        term$tsn,
        ".",
        call. = FALSE
      )
    }
    path
  })
  lineage_keys <- unique(unlist(lineages, use.names = FALSE))
  terms <- c(terms, fetch(setdiff(lineage_keys, names(terms))))
  lineage <- do.call(
    rbind,
    lapply(terms[lineage_keys], function(term) {
      if (
        !identical(term$usage, "valid") ||
          !identical(term$kingdom, "Animalia") ||
          identical(term$nameWInd, "Vertebrata")
      ) {
        stop(
          "ITIS TSN ",
          term$tsn,
          " is outside a valid invertebrate lineage.",
          call. = FALSE
        )
      }
      parent_tsn <- term$parentTSN
      if (is.null(parent_tsn) && identical(term$rank, "Kingdom")) {
        parent_tsn <- NA_character_
      }
      if (
        length(parent_tsn) != 1L ||
          (!is.na(parent_tsn) && !parent_tsn %in% lineage_keys)
      ) {
        stop(
          "ITIS returned an incomplete parent lineage for TSN ",
          term$tsn,
          ".",
          call. = FALSE
        )
      }
      data.frame(
        itis_tsn = as.integer(term$tsn),
        parent_tsn = as.integer(parent_tsn),
        taxon_name = trimws(term$nameWInd),
        taxon_rank = tolower(term$rank)
      )
    })
  )
  for (i in seq_along(keys)) {
    source <- terms[[keys[[i]]]]
    target <- terms[[accepted[[i]]]]
    labels <- normalize_benthic_itis_name(c(
      source$nameWInd,
      source$nameWOInd,
      target$nameWInd,
      target$nameWOInd
    ))
    if (
      !is.na(taxa$taxon_name[[i]]) &&
        !normalize_benthic_itis_name(taxa$taxon_name[[i]]) %in% labels
    ) {
      stop(
        "The supplied taxon name does not match ITIS TSN ",
        source$tsn,
        ".",
        call. = FALSE
      )
    }
    if (
      !is.na(taxa$taxon_rank[[i]]) &&
        taxa$taxon_rank[[i]] != tolower(target$rank)
    ) {
      stop(
        "The supplied rank does not match the valid rank for ITIS TSN ",
        source$tsn,
        ".",
        call. = FALSE
      )
    }
  }
  list(accepted_tsn = as.integer(accepted), lineage = lineage)
}
