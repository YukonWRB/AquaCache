normalize_benthic_itis_name <- function(name) {
  tolower(gsub("[[:space:]]+", " ", trimws(name)))
}

benthic_itis_snapshot <- local({
  snapshot <- NULL
  function() {
    if (is.null(snapshot)) {
      directory <- system.file(
        "patches",
        "patch_76",
        package = "AquaCache",
        mustWork = TRUE
      )
      names <- utils::read.csv(
        file.path(directory, "benthic_itis_names.csv.gz"),
        na.strings = "",
        encoding = "UTF-8"
      )
      links <- utils::read.csv(file.path(
        directory,
        "benthic_itis_synonyms.csv.gz"
      ))
      snapshot <<- index_benthic_itis_names(
        names,
        split(links$accepted_tsn, links$synonym_tsn)
      )
    }
    snapshot
  }
})

index_benthic_itis_names <- function(records, targets) {
  list(
    names = records,
    name_key = normalize_benthic_itis_name(records$taxon_name),
    plain_key = normalize_benthic_itis_name(records$name_without_rank),
    parent_row = match(records$parent_tsn, records$itis_tsn),
    targets = targets
  )
}

benthic_itis_lookup <- function(con, tsns, scientific_names = character()) {
  tsns <- unique(tsns[!is.na(tsns)])
  records <- DBI::dbGetQuery(
    con,
    "WITH RECURSIVE search_names AS (
       SELECT ARRAY(SELECT jsonb_array_elements_text($2::jsonb)) AS keys
     ), requested AS (
       SELECT itis_tsn FROM discrete.benthic_itis_reference WHERE itis_tsn = ANY($1::integer[])
       UNION
       SELECT itis_tsn FROM discrete.benthic_itis_reference
       WHERE lower(regexp_replace(btrim(scientific_name), '[[:space:]]+', ' ', 'g')) = ANY((SELECT keys FROM search_names)::text[])
       UNION
       SELECT itis_tsn FROM discrete.benthic_itis_reference
       WHERE lower(regexp_replace(btrim(name_without_rank), '[[:space:]]+', ' ', 'g')) = ANY((SELECT keys FROM search_names)::text[])
     ), needed(itis_tsn) AS (
       SELECT itis_tsn FROM requested
       UNION
       SELECT related.itis_tsn FROM needed n
       JOIN LATERAL (
         SELECT parent_tsn AS itis_tsn FROM discrete.benthic_itis_reference r
         WHERE r.itis_tsn = n.itis_tsn AND parent_tsn IS NOT NULL
         UNION ALL
         SELECT accepted_tsn FROM discrete.benthic_itis_synonyms s WHERE s.synonym_tsn = n.itis_tsn
       ) related ON true
     )
     SELECT r.itis_tsn, r.parent_tsn, r.scientific_name AS taxon_name, r.name_without_rank,
       r.kingdom, r.taxon_rank, r.name_usage, r.invertebrate,
       coalesce((SELECT string_agg(s.accepted_tsn::text, ',' ORDER BY s.accepted_tsn)
                 FROM discrete.benthic_itis_synonyms s WHERE s.synonym_tsn = r.itis_tsn), '') AS accepted
     FROM needed n JOIN discrete.benthic_itis_reference r USING (itis_tsn)
     ORDER BY r.itis_tsn",
    params = list(
      paste0("{", paste(tsns, collapse = ","), "}"),
      as.character(jsonlite::toJSON(scientific_names))
    )
  )
  targets <- stats::setNames(
    lapply(strsplit(records$accepted, ",", fixed = TRUE), as.integer),
    as.character(records$itis_tsn)
  )
  records$accepted <- NULL
  index_benthic_itis_names(records, targets)
}

snapshot_benthic_itis_terms <- function(
  tsns,
  snapshot = benthic_itis_snapshot()
) {
  tsns <- unique(as.character(tsns))
  if (!length(tsns)) {
    return(list())
  }
  names <- snapshot$names
  rows <- match(as.integer(tsns), names$itis_tsn)
  if (anyNA(rows)) {
    stop(
      "The ITIS reference lacks a required lineage or synonym target.",
      call. = FALSE
    )
  }
  terms <- lapply(rows, function(row) {
    tsn <- as.character(names$itis_tsn[[row]])
    path <- integer()
    ancestor <- row
    if (names$name_usage[[row]] %in% c("valid", "accepted")) {
      while (!is.na(ancestor)) {
        if (ancestor %in% path) {
          stop(
            "The ITIS reference has a cyclic lineage for TSN ",
            tsn,
            ".",
            call. = FALSE
          )
        }
        path <- c(ancestor, path)
        ancestor <- snapshot$parent_row[[ancestor]]
      }
    }
    list(
      tsn = tsn,
      nameWInd = names$taxon_name[[row]],
      nameWOInd = names$name_without_rank[[row]],
      rank = names$taxon_rank[[row]],
      kingdom = names$kingdom[[row]],
      usage = names$name_usage[[row]],
      parentTSN = if (!is.na(names$parent_tsn[[row]])) {
        as.character(names$parent_tsn[[row]])
      },
      hierarchyTSN = if (length(path)) {
        paste0("$", paste(names$itis_tsn[path], collapse = "$"), "$")
      },
      acceptedTSN = as.character(snapshot$targets[[tsn]])
    )
  })
  stats::setNames(terms, tsns)
}

#' Preview ITIS identifications in benthic import rows
#'
#' Search the database ITIS reference by TSN or by exact scientific name,
#' including synonyms. Multiple candidates remain visible for review. The
#' preview retains the input row number and returns existing local taxon IDs
#' when available. A TSN outside the snapshot needs live verification on
#' import. A row without a verified TSN can also be entered as a local taxon
#' using `addACBenthicTaxa()`.
#'
#' @param con A PostgreSQL connection with read access to the benthic catalogue.
#' @param taxa A data frame accepted by `addACBenthicTaxa()`. Names and ranks
#'   are optional for TSN lookup and rank narrows the name results when supplied.
#'
#' @return A data frame with one row for each candidate and an explicit status
#'   for each input. SQL writes are deferred to `addACBenthicTaxa()`.
#' @export
previewACBenthicTaxa <- function(con, taxa) {
  taxa <- benthic_taxa_input(taxa)
  results <- data.frame(
    input_row = integer(),
    submitted_itis_tsn = integer(),
    itis_tsn = integer(),
    taxon_name = character(),
    taxon_rank = character(),
    parent_name = character(),
    status = character(),
    taxon_id = integer()
  )
  if (nrow(taxa) == 0L) {
    return(results)
  }
  normalized <- normalize_benthic_itis_name(taxa$taxon_name)
  search <- unique(normalized[is.na(taxa$itis_tsn) & !is.na(normalized)])
  snapshot <- benthic_itis_lookup(con, taxa$itis_tsn, search)
  names <- snapshot$names
  tsn_rows <- match(taxa$itis_tsn, names$itis_tsn)
  candidates_by_name <- list()
  if (length(search)) {
    first <- which(snapshot$name_key %in% search)
    second <- which(snapshot$plain_key %in% search)
    candidates_by_name <- split(
      c(first, second),
      c(snapshot$name_key[first], snapshot$plain_key[second])
    )
  }

  results <- do.call(
    rbind,
    lapply(seq_len(nrow(taxa)), function(i) {
      submitted <- taxa$itis_tsn[[i]]
      has_tsn <- !is.na(submitted)
      name <- normalized[[i]]
      rank <- taxa$taxon_rank[[i]]
      source <- if (has_tsn) {
        tsn_rows[[i]]
      } else if (!is.na(name)) {
        candidates_by_name[[name]]
      }
      source <- unique(source[!is.na(source)])
      candidate <- integer()
      status <- if (has_tsn) "requires_live_verification" else "unmatched_name"
      if (length(source)) {
        targets <- unique(c(
          names$itis_tsn[source],
          unlist(
            snapshot$targets[as.character(names$itis_tsn[source])],
            use.names = FALSE
          )
        ))
        candidate <- match(targets, names$itis_tsn)
        candidate <- candidate[
          !is.na(candidate) & names$invertebrate[candidate] == 1L
        ]
        status <- "no_valid_invertebrate_match"
        if (length(candidate)) {
          if (!is.na(rank)) {
            candidate <- candidate[tolower(names$taxon_rank[candidate]) == rank]
          }
          if (
            has_tsn &&
              !is.na(name) &&
              !name %in%
                c(snapshot$name_key[source], snapshot$plain_key[source])
          ) {
            candidate <- candidate[which(
              name == snapshot$name_key[candidate] |
                name == snapshot$plain_key[candidate]
            )]
          }
          status <- if (length(candidate) > 1L) {
            "ambiguous"
          } else if (length(candidate)) {
            "matched"
          } else {
            "name_or_rank_conflict"
          }
        }
      }
      if (!length(candidate)) {
        candidate <- NA_integer_
      }
      data.frame(
        input_row = i,
        submitted_itis_tsn = submitted,
        itis_tsn = names$itis_tsn[candidate],
        taxon_name = names$taxon_name[candidate],
        taxon_rank = tolower(names$taxon_rank[candidate]),
        parent_name = names$taxon_name[snapshot$parent_row[candidate]],
        status = status
      )
    })
  )
  ids <- unique(stats::na.omit(results$itis_tsn))
  results$taxon_id <- NA_integer_
  if (length(ids)) {
    local <- DBI::dbGetQuery(
      con,
      "SELECT taxon_id, itis_tsn FROM discrete.benthic_taxa WHERE itis_tsn = ANY($1::integer[])",
      params = list(paste0("{", paste(ids, collapse = ","), "}"))
    )
    results$taxon_id <- local$taxon_id[match(results$itis_tsn, local$itis_tsn)]
  }
  results
}
