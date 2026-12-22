test_that("benthic field effort, processing portions and revisions preserve count scope", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true",
    "Opt in to the benthic testdb fixture"
  )
  con <- AquaConnect(
    name = "testdb",
    host = Sys.getenv("aquacacheTestHost", "127.0.0.1"),
    check = FALSE,
    silent = TRUE
  )
  on.exit(DBI::dbDisconnect(con))
  query <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
  execute <- function(sql, ...) invisible(DBI::dbExecute(con, sql, ...))
  stopifnot(
    query(
      "SELECT current_database() = 'testdb' AND current_user = 'postgres' AS ok"
    )$ok
  )
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
  expect_database_error <- function(sql, params, pattern) {
    execute("SAVEPOINT benthic_invalid_input")
    on.exit({
      execute("ROLLBACK TO SAVEPOINT benthic_invalid_input")
      execute("RELEASE SAVEPOINT benthic_invalid_input")
    })
    statement <- DBI::dbSendStatement(con, sql)
    expect_error(
      tryCatch(
        {
          DBI::dbBind(statement, params)
          DBI::dbGetRowsAffected(statement)
        },
        finally = DBI::dbClearResult(statement)
      ),
      pattern
    )
  }

  sample_ids <- query(
    "WITH template AS (
       SELECT location_id, media_id, collection_method_id, sample_type_id, owner
       FROM discrete.samples
       WHERE location_id IS NOT NULL AND share_with @> ARRAY['public_reader']::text[]
       ORDER BY sample_id LIMIT 1
     )
     INSERT INTO discrete.samples (location_id, media_id, collection_method_id,
       sample_type_id, owner, datetime, share_with, note)
     SELECT t.location_id, t.media_id, t.collection_method_id,
       CASE WHEN f.label = 'composite' THEN (
         SELECT sample_type_id FROM discrete.sample_types
         WHERE sample_type = 'sample-composite without parents'
       ) ELSE t.sample_type_id END,
       t.owner, '2001-01-01'::timestamptz + f.n * interval '1 hour',
       ARRAY['public_reader']::text[], f.label
     FROM template t CROSS JOIN (VALUES (1,'mass split'),(2,'fixed count'),(3,'composite')) f(n,label)
     RETURNING sample_id, note"
  )
  expect_equal(nrow(sample_ids), 3L)
  samples <- setNames(sample_ids$sample_id, sample_ids$note)

  execute(
    "INSERT INTO discrete.benthic_sample_effort (sample_id, protocol_version, sampled_habitat,
      sampling_duration_s, field_mesh_um, sampled_area_m2, grab_count)
     VALUES ($1, 'test version', 'riffle', 180, 400, NULL, NULL),
            ($2, 'test version', 'sediment', NULL, NULL, 0.30, 3)",
    params = list(samples[["mass split"]], samples[["composite"]])
  )
  analyses <- query(
    "INSERT INTO discrete.benthic_analyses (sample_id, release_status)
     VALUES ($1,'released'),($2,'released'),($3,'released') RETURNING sample_id, analysis_id",
    params = unname(as.list(samples))
  )
  by_sample <- setNames(analyses$analysis_id, analyses$sample_id)
  mass <- by_sample[[as.character(samples[["mass split"]])]]
  fixed <- by_sample[[as.character(samples[["fixed count"]])]]
  composite <- by_sample[[as.character(samples[["composite"]])]]
  taxon <- query(
    "INSERT INTO discrete.benthic_taxa (taxon_name,taxon_rank_id)
     SELECT $1,taxon_rank_id FROM discrete.benthic_taxon_ranks WHERE taxon_rank='order'
     RETURNING taxon_id",
    params = list(sprintf("Ephemeroptera test %s", Sys.getpid()))
  )$taxon_id

  execute(
    "UPDATE discrete.benthic_count_portions SET portion_kind='subsample', fraction_basis='mass',
       amount_processed=25, amount_available=100,
       amount_unit_id=(SELECT unit_id FROM public.units WHERE unit_name='g')
     WHERE analysis_id=$1 AND portion_no=1",
    params = list(mass)
  )
  mass_context <- query(
    "SELECT (p.amount_processed/p.amount_available)::float8 AS fraction, u.unit_name,
       e.sampling_duration_s::int AS duration, e.field_mesh_um
     FROM discrete.benthic_count_portions p JOIN discrete.benthic_analyses a USING (analysis_id)
     JOIN discrete.benthic_sample_effort e USING (sample_id) JOIN public.units u ON u.unit_id=p.amount_unit_id
     WHERE a.analysis_id=$1",
    params = list(mass)
  )
  expect_identical(mass_context$fraction, 0.25)
  expect_identical(mass_context$unit_name, "g")
  expect_identical(mass_context$duration, 180L)
  expect_identical(mass_context$field_mesh_um, 400L)
  expect_database_error(
    "UPDATE discrete.benthic_count_portions SET amount_processed=101 WHERE analysis_id=$1",
    list(mass),
    "violates check constraint"
  )

  execute(
    "UPDATE discrete.benthic_count_portions SET portion_kind='subsample', fraction_basis='tray_cells',
       amount_processed=5, amount_available=30, target_count=500
     WHERE analysis_id=$1 AND portion_no=1",
    params = list(fixed)
  )
  execute(
    "INSERT INTO discrete.benthic_count_portions (analysis_id,portion_no,portion_kind,portion_label)
     VALUES ($1,2,'supplemental','Large/rare search')",
    params = list(fixed)
  )
  execute(
    "INSERT INTO discrete.benthic_taxon_counts (analysis_id,portion_no,taxon_id,reported_taxon_name,observed_count)
     VALUES ($1,1,$4,'Ephemeroptera',25),($2,1,$4,'Ephemeroptera',500),
            ($2,2,$4,'Ephemeroptera',6),($3,1,$4,'Ephemeroptera',30)",
    params = list(mass, fixed, composite, taxon)
  )
  rollup <- query(
    "SELECT t.portion_no, p.portion_kind, p.target_count,t.total_observed_count::int AS total
     FROM discrete.benthic_taxon_totals t JOIN discrete.benthic_count_portions p USING (analysis_id,portion_no)
     WHERE t.analysis_id=$1 ORDER BY t.portion_no",
    params = list(fixed)
  )
  expect_identical(rollup$portion_kind, c("subsample", "supplemental"))
  expect_identical(rollup$total, c(500L, 6L))
  expect_identical(rollup$target_count, c(500L, NA_integer_))
  review <- query(
    "SELECT portion_count::int, observed_row_count::int, single_portion_fraction_processed::float8
     FROM discrete.benthic_analysis_review WHERE analysis_id=$1",
    params = list(fixed)
  )
  expect_identical(review$portion_count, 2L)
  expect_identical(review$observed_row_count, 2L)
  expect_identical(review$single_portion_fraction_processed, NA_real_)

  children <- query(
    "INSERT INTO discrete.benthic_taxa (parent_taxon_id,taxon_name,taxon_rank_id)
     SELECT $1, name, taxon_rank_id
     FROM discrete.benthic_taxon_ranks CROSS JOIN (VALUES ('Counted'),('Zero'),('Unused')) labels(name)
     WHERE taxon_rank='family' ORDER BY name RETURNING taxon_id,taxon_name",
    params = list(taxon)
  )
  child <- setNames(children$taxon_id, children$taxon_name)
  execute(
    "INSERT INTO discrete.benthic_taxon_counts (analysis_id,taxon_id,reported_taxon_name,observed_count)
     VALUES ($1,$2,'Counted',2),($1,$2,'Counted',3),($1,$3,'Zero',0),($1,NULL,'Unmatched',4)",
    params = list(mass, child[["Counted"]], child[["Zero"]])
  )
  mixed <- query(
    "SELECT taxon_id, direct_observed_count::int AS direct, total_observed_count::int AS total
     FROM discrete.benthic_taxon_totals WHERE analysis_id=$1 ORDER BY taxon_id",
    params = list(mass)
  )
  expect_identical(
    mixed,
    data.frame(
      taxon_id = c(taxon, child[["Counted"]], child[["Zero"]]),
      direct = c(25L, 5L, 0L),
      total = c(30L, 5L, 0L)
    )
  )

  resolution <- query(
    "INSERT INTO discrete.benthic_reporting_resolutions (reporting_resolution)
     VALUES ($1) RETURNING reporting_resolution_id",
    params = list(sprintf("Reporting resolution test %s", Sys.getpid()))
  )$reporting_resolution_id
  execute(
    "INSERT INTO discrete.benthic_reported_counts (analysis_id,reported_label,reported_count,reporting_resolution_id)
     VALUES ($1,'Lab estimate',30,$2)",
    params = list(composite, resolution)
  )
  resolution_name <- sprintf("Revised resolution test %s", Sys.getpid())
  execute(
    "UPDATE discrete.benthic_reporting_resolutions SET reporting_resolution=$1 WHERE reporting_resolution_id=$2",
    params = list(resolution_name, resolution)
  )
  expect_identical(
    query(
      "SELECT r.reporting_resolution FROM discrete.benthic_reported_counts c
     JOIN discrete.benthic_reporting_resolutions r USING (reporting_resolution_id) WHERE c.analysis_id=$1",
      params = list(composite)
    )$reporting_resolution,
    resolution_name
  )

  execute("SET LOCAL ROLE admin")
  expect_database_error(
    "INSERT INTO discrete.benthic_analyses (sample_id,supersedes_analysis_id,review_of_analysis_id,analysis_kind)
     VALUES ($1,$2,$2,'qc_recount')",
    list(samples[["fixed count"]], fixed),
    "benthic_analyses_supersedes_kind_fkey"
  )
  related <- query(
    "INSERT INTO discrete.benthic_analyses (sample_id,supersedes_analysis_id,review_of_analysis_id,analysis_kind,release_status)
     VALUES ($1,$2,NULL,'routine','draft'),($1,NULL,$2,'qc_recount','released')
     RETURNING analysis_id, analysis_kind",
    params = list(samples[["composite"]], composite)
  )
  revision <- related$analysis_id[related$analysis_kind == "routine"]
  qc <- related$analysis_id[related$analysis_kind == "qc_recount"]
  expect_database_error(
    "INSERT INTO discrete.benthic_analyses (sample_id,review_of_analysis_id,analysis_kind)
     VALUES ($1,$2,'qc_recount')",
    list(samples[["fixed count"]], composite),
    "violates foreign key"
  )
  expect_database_error(
    "INSERT INTO discrete.benthic_analyses (sample_id,supersedes_analysis_id,release_status)
     VALUES ($1,$2,'released')",
    list(samples[["composite"]], revision),
    "violates foreign key"
  )
  execute(
    "INSERT INTO discrete.benthic_taxon_counts (analysis_id,taxon_id,reported_taxon_name,observed_count)
     VALUES ($1,$3,'Ephemeroptera',31),($2,$3,'Ephemeroptera',29)",
    params = list(revision, qc, taxon)
  )
  execute("SET LOCAL ROLE public_reader")
  expect_identical(
    query(
      "SELECT analysis_id FROM discrete.benthic_analyses WHERE sample_id=$1 ORDER BY analysis_id",
      params = list(samples[["composite"]])
    )$analysis_id,
    c(composite, qc)
  )
  expect_identical(
    query(
      "SELECT analysis_id FROM discrete.benthic_analysis_review WHERE sample_id=$1 AND is_current",
      params = list(samples[["composite"]])
    )$analysis_id,
    composite
  )
  expect_identical(
    query(
      "SELECT e.grab_count, (t.total_observed_count/e.sampled_area_m2)::float8 AS density
     FROM discrete.benthic_taxon_totals t JOIN discrete.benthic_analyses a USING (analysis_id)
     JOIN discrete.benthic_sample_effort e USING (sample_id) WHERE e.sample_id=$1",
      params = list(samples[["composite"]])
    ),
    data.frame(grab_count = 3L, density = 100)
  )

  execute("SET LOCAL ROLE admin")
  execute(
    "UPDATE discrete.benthic_analyses SET release_status='released' WHERE analysis_id=$1",
    params = list(revision)
  )
  execute("SET LOCAL ROLE public_reader")
  expect_identical(
    query(
      "SELECT t.analysis_id,t.total_observed_count::int AS total
     FROM discrete.benthic_taxon_totals t JOIN discrete.benthic_analyses a USING (analysis_id)
     WHERE a.sample_id=$1",
      params = list(samples[["composite"]])
    ),
    data.frame(analysis_id = revision, total = 31L)
  )
  expect_identical(
    query(
      "SELECT c.observed_count FROM discrete.benthic_taxon_counts c JOIN discrete.benthic_analyses a USING (analysis_id)
     WHERE a.sample_id=$1 ORDER BY a.analysis_id",
      params = list(samples[["composite"]])
    )$observed_count,
    c(30L, 31L, 29L)
  )
  execute("RESET ROLE")
  execute("SET CONSTRAINTS ALL IMMEDIATE")
})

test_that("the freshwater seed installs the working catalogue and preserves local IDs", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true",
    "Opt in to the benthic testdb fixture"
  )
  con <- AquaConnect(
    name = "testdb",
    host = Sys.getenv("aquacacheTestHost", "127.0.0.1"),
    check = FALSE,
    silent = TRUE
  )
  on.exit(DBI::dbDisconnect(con))
  query <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
  execute <- function(sql, ...) invisible(DBI::dbExecute(con, sql, ...))
  stopifnot(
    query(
      "SELECT current_database() = 'testdb' AND current_user = 'postgres' AS ok"
    )$ok
  )
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)

  expect_true(
    query(
      "SELECT to_regclass('discrete.benthic_itis_reference') IS NOT NULL
       AND to_regclass('discrete.benthic_itis_synonyms') IS NOT NULL
       AND NOT EXISTS (
         SELECT 1 FROM pg_constraint
         WHERE conrelid = 'discrete.benthic_taxa'::regclass
           AND confrelid = 'discrete.benthic_itis_reference'::regclass
       ) AS independent_lookup"
    )$independent_lookup
  )
  directory <- system.file(
    "patches",
    "patch_76",
    package = "AquaCache",
    mustWork = TRUE
  )
  seed <- utils::read.csv(
    file.path(directory, "benthic_taxa_seed.csv.gz"),
    na.strings = ""
  )
  regional <- utils::read.csv(
    file.path(directory, "benthic_regional_taxa_seed.csv.gz"),
    na.strings = ""
  )
  matches <- utils::read.csv(
    file.path(directory, "benthic_freshwater_seed_matches.csv.gz"),
    na.strings = "",
    fileEncoding = "UTF-8"
  )
  verified <- matches[!is.na(matches$itis_tsn), ]
  expect_setequal(
    verified$source,
    c("CABIN", "EPA NRSA 2013-14", "EPA NLA 2022")
  )
  expect_length(unique(verified$itis_tsn), 2339L)
  catalogue <- query("SELECT itis_tsn FROM discrete.benthic_taxa")$itis_tsn
  expect_length(seed$itis_tsn, 3660L)
  expect_length(regional$itis_tsn, 75736L)
  expect_true(all(seed$itis_tsn %in% catalogue))
  expect_true(all(regional$itis_tsn %in% catalogue))
  expect_true(all(verified$itis_tsn %in% catalogue))

  midge <- query(
    "SELECT child.taxon_id, parent.taxon_name AS parent_name
     FROM discrete.benthic_taxa child
     JOIN discrete.benthic_taxa parent ON parent.taxon_id = child.parent_taxon_id
     WHERE child.itis_tsn = 129978"
  )
  expect_identical(midge$parent_name, "Tanytarsini")
  analysis_id <- query(
    "INSERT INTO discrete.benthic_analyses (sample_id, release_status)
     SELECT sample_id, 'released' FROM discrete.samples ORDER BY sample_id LIMIT 1
     RETURNING analysis_id"
  )$analysis_id
  execute(
    "INSERT INTO discrete.benthic_taxon_counts
       (analysis_id, taxon_id, reported_taxon_name, observed_count) VALUES ($1, $2, 'Tanytarsus', 6)",
    params = list(analysis_id, midge$taxon_id)
  )
  execute(
    "UPDATE discrete.benthic_taxa SET itis_tsn = NULL WHERE taxon_id = $1",
    params = list(midge$taxon_id)
  )
  AquaCache:::seed_benthic_taxa(con, seed)
  expect_identical(
    query(
      "SELECT taxon_id FROM discrete.benthic_taxa WHERE itis_tsn = 129978"
    )$taxon_id,
    midge$taxon_id
  )
  expect_identical(
    query(
      "SELECT total_observed_count::int AS count
     FROM discrete.benthic_taxon_totals JOIN discrete.benthic_taxa USING (taxon_id)
     WHERE analysis_id = $1 AND itis_tsn = 127917",
      params = list(analysis_id)
    )$count,
    6L
  )
})

mock_benthic_itis_terms <- function(tsns) {
  terms <- list(
    "202423" = list(
      tsn = "202423",
      nameWInd = "Animalia",
      kingdom = "Animalia",
      rank = "Kingdom",
      usage = "valid",
      hierarchyTSN = "$202423$"
    ),
    "2000000001" = list(
      tsn = "2000000001",
      nameWInd = "Fixturegenus",
      kingdom = "Animalia",
      rank = "Genus",
      usage = "valid",
      parentTSN = "202423",
      hierarchyTSN = "$202423$2000000001$"
    ),
    "2000000002" = list(
      tsn = "2000000002",
      nameWInd = "Fixturegenus validus",
      kingdom = "Animalia",
      rank = "Species",
      usage = "valid",
      parentTSN = "2000000001",
      hierarchyTSN = "$202423$2000000001$2000000002$"
    ),
    "2000000003" = list(
      tsn = "2000000003",
      nameWInd = "Fixturegenus prior",
      kingdom = "Animalia",
      rank = "Species",
      usage = "invalid",
      acceptedTSN = "2000000002"
    ),
    "2000000004" = list(
      tsn = "2000000004",
      nameWInd = "Fixturegenus ambiguus",
      kingdom = "Animalia",
      rank = "Species",
      usage = "invalid",
      acceptedTSN = c("2000000001", "2000000002")
    )
  )
  absent <- setdiff(tsns, names(terms))
  if (length(absent)) {
    stop("ITIS returned no record for TSN ", paste(absent, collapse = ", "))
  }
  terms[tsns]
}

test_that("ITIS verification checks identifiers, reported names and synonyms before write", {
  local_mocked_bindings(
    fetch_benthic_itis_terms = mock_benthic_itis_terms,
    .package = "AquaCache"
  )
  accepted <- AquaCache:::verify_benthic_itis_taxa(data.frame(
    itis_tsn = 2000000003L,
    taxon_name = "Fixturegenus prior",
    taxon_rank = "species"
  ))
  expect_identical(accepted$accepted_tsn, 2000000002L)
  expect_setequal(
    accepted$lineage$itis_tsn,
    c(202423L, 2000000001L, 2000000002L)
  )
  expect_error(
    addACBenthicTaxa(NULL, data.frame(itis_tsn = 2000000004L)),
    "no single valid target"
  )
  expect_error(
    addACBenthicTaxa(NULL, data.frame(itis_tsn = 2000000005L)),
    "no record"
  )
  expect_error(
    addACBenthicTaxa(NULL, data.frame(itis_tsn = 100.5)),
    "positive integer"
  )
  expect_error(
    addACBenthicTaxa(
      NULL,
      data.frame(
        itis_tsn = 2000000002L,
        taxon_name = "Different species"
      )
    ),
    "name does not match"
  )
  expect_error(
    addACBenthicTaxa(
      NULL,
      data.frame(
        itis_tsn = 2000000002L,
        taxon_rank = "genus"
      )
    ),
    "rank does not match"
  )
  expect_error(
    addACBenthicTaxa(NULL, data.frame(taxon_name = "Missing rank")),
    "name and rank"
  )
})

test_that("the bundled worldwide lookup preserves offline TSNs and synonyms", {
  snapshot <- AquaCache:::benthic_itis_snapshot()
  expect_length(snapshot$names$itis_tsn, 610401L)
  expect_length(unlist(snapshot$targets, use.names = FALSE), 145829L)
  expect_true(all(snapshot$names$parent_tsn[!is.na(snapshot$names$parent_tsn)] %in%
    snapshot$names$itis_tsn))
  local_mocked_bindings(
    fetch_benthic_itis_terms = function(...) stop("Unexpected ITIS request"),
    .package = "AquaCache"
  )
  checked <- AquaCache:::verify_benthic_itis_taxa(data.frame(
    itis_tsn = c(50847L, 54504L),
    taxon_name = c("Hydra canadensis", " Dugesia   tigrina "),
    taxon_rank = "species"
  ))
  expect_identical(checked$accepted_tsn, c(50847L, 1038742L))
  expect_true(all(c(50845L, 202423L) %in% checked$lineage$itis_tsn))
  worldwide <- AquaCache:::verify_benthic_itis_taxa(data.frame(
    itis_tsn = c(206451L, 46973L),
    taxon_name = c("Gammarus pulex", "Sycon compactum"),
    taxon_rank = "species"
  ))
  expect_identical(worldwide$accepted_tsn, c(206451L, 46972L))
  expect_true(all(c(93773L, 46969L, 202423L) %in% worldwide$lineage$itis_tsn))
  expect_error(
    addACBenthicTaxa(NULL, data.frame(itis_tsn = 609873L)),
    "no single valid target"
  )
})

test_that("a fresh ITIS check uses one database read and skips the network", {
  checked <- as.POSIXct("2026-12-08 12:00:00", tz = "UTC")
  state <- data.frame(
    now = checked + 60,
    installed_release = "2026-11-23",
    installed_checksum = "installed",
    installed_scope = "worldwide invertebrates",
    available_checksum = "installed",
    last_check = checked,
    last_attempt = checked,
    last_refresh_attempt = as.POSIXct(NA),
    can_check = FALSE,
    can_refresh = FALSE
  )
  reads <- 0L
  local_mocked_bindings(
    read_benthic_itis_status = function(con) {
      reads <<- reads + 1L
      state
    },
    itis_published_checksum = function() stop("Unexpected checksum request"),
    download_benthic_itis_release = function(...) {
      stop("Unexpected archive download")
    },
    .package = "AquaCache"
  )
  expect_identical(syncACBenthicITIS(NULL, refresh = FALSE)$status, "current")
  expect_identical(reads, 1L)
  state$installed_scope <- NA_character_
  expect_identical(syncACBenthicITIS(NULL, refresh = FALSE)$status, "update_available")
  expect_identical(reads, 2L)
  state$installed_scope <- "worldwide invertebrates"
  state$available_checksum <- "newer"
  expect_identical(
    syncACBenthicITIS(NULL, refresh = FALSE)$status,
    "update_available"
  )
  expect_identical(reads, 3L)
  state$now <- checked + 8 * 86400
  expect_identical(
    syncACBenthicITIS(NULL, refresh = FALSE)$status,
    "maintenance_connection_required"
  )
})

test_that("a failed upstream ITIS check preserves the installed release and defers retries", {
  checked <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")
  state <- data.frame(
    now = checked + 8 * 86400,
    installed_release = "2026-11-23",
    installed_checksum = "installed",
    installed_scope = "worldwide invertebrates",
    available_checksum = "installed",
    last_check = checked,
    last_attempt = checked,
    last_refresh_attempt = as.POSIXct(NA),
    can_check = TRUE,
    can_refresh = TRUE
  )
  local_mocked_bindings(
    read_benthic_itis_status = function(con) state,
    dbTransCheck = function(con) FALSE,
    advisory_lock_acquire = function(...) TRUE,
    advisory_lock_release = function(...) TRUE,
    log_benthic_itis_event = function(con, event) {
      expect_identical(event, "last_benthic_itis_check_attempt")
      state$last_attempt <<- state$now
    },
    itis_published_checksum = function() stop("ITIS unavailable"),
    download_benthic_itis_release = function(...) {
      stop("Unexpected archive download")
    },
    .package = "AquaCache"
  )
  failed <- syncACBenthicITIS(NULL)
  expect_identical(failed$status, "check_failed")
  expect_identical(failed$installed_checksum, "installed")
  expect_identical(failed$last_check, checked)
  expect_identical(failed$message, "ITIS unavailable")
  expect_identical(syncACBenthicITIS(NULL)$status, "check_deferred")
})

test_that("the benthic import preview is read-only and reports candidate local IDs", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true",
    "Opt in to the benthic testdb fixture"
  )
  con <- AquaConnect(
    name = "testdb",
    host = Sys.getenv("aquacacheTestHost", "127.0.0.1"),
    check = FALSE,
    silent = TRUE
  )
  on.exit(DBI::dbDisconnect(con))
  stopifnot(
    DBI::dbGetQuery(con, "SELECT current_database() = 'testdb' AS ok")$ok
  )
  DBI::dbExecute(con, "SET default_transaction_read_only = on")
  DBI::dbExecute(con, "SET ROLE public_reader")
  preview <- previewACBenthicTaxa(
    con,
    data.frame(
      itis_tsn = c(50847L, NA_integer_, 609873L, 2147483647L, 50847L),
      taxon_name = c(
        "Hydra canadensis",
        " dugesia   TIGRINA ",
        NA,
        NA,
        "Wrong name"
      ),
      taxon_rank = "species"
    )
  )
  expect_identical(preview$input_row, c(1L, 2L, 3L, 3L, 4L, 5L))
  expect_identical(preview$itis_tsn[1:2], c(50847L, 1038742L))
  expect_true(all(!is.na(preview$taxon_id[1:2])))
  expect_setequal(
    preview$itis_tsn[preview$input_row == 3L],
    c(102712L, 1093797L)
  )
  expect_identical(
    preview$status,
    c(
      "matched",
      "matched",
      "ambiguous",
      "ambiguous",
      "requires_live_verification",
      "name_or_rank_conflict"
    )
  )

  worldwide <- previewACBenthicTaxa(
    con,
    data.frame(
      taxon_name = c("Gammarus pulex", "Sycon compactum", "Homo sapiens"),
      taxon_rank = "species"
    )
  )
  expect_identical(worldwide$status, c("matched", "matched", "unmatched_name"))
  expect_identical(worldwide$itis_tsn, c(206451L, 46972L, NA_integer_))
  expect_identical(worldwide$parent_name[1:2], c("Gammarus", "Scypha"))
})

test_that("the benthic importer adds verified and local entries atomically", {
  skip_if(
    Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true",
    "Opt in to the benthic testdb fixture"
  )
  con <- AquaConnect(
    name = "testdb",
    host = Sys.getenv("aquacacheTestHost", "127.0.0.1"),
    check = FALSE,
    silent = TRUE
  )
  on.exit(DBI::dbDisconnect(con))
  query <- function(sql) DBI::dbGetQuery(con, sql)
  stopifnot(
    query(
      "SELECT current_database() = 'testdb' AND current_user = 'postgres' AS ok"
    )$ok
  )
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
  DBI::dbExecute(con, "SET LOCAL ROLE admin")

  local_mocked_bindings(
    fetch_benthic_itis_terms = function(...) stop("Unexpected ITIS request"),
    .package = "AquaCache"
  )
  local <- data.frame(
    taxon_name = "Lab morphotype test group",
    taxon_rank = "informal group",
    parent_taxon_id = query(
      "SELECT taxon_id FROM discrete.benthic_taxa WHERE itis_tsn = 129978"
    )$taxon_id
  )
  group <- addACBenthicTaxa(con, local)
  expect_identical(group$itis_tsn, NA_integer_)
  expect_identical(addACBenthicTaxa(con, local), group)
  cached <- addACBenthicTaxa(con, data.frame(itis_tsn = c(50847L, 54504L)))
  expect_identical(cached$itis_tsn, c(50847L, 1038742L))
  expect_identical(
    addACBenthicTaxa(con, data.frame(itis_tsn = cached$itis_tsn))$taxon_id,
    cached$taxon_id
  )
  local_mocked_bindings(
    fetch_benthic_itis_terms = mock_benthic_itis_terms,
    .package = "AquaCache"
  )
  input <- data.frame(
    itis_tsn = c(2000000003L, NA_integer_),
    taxon_name = c("Fixturegenus prior", "Lab morphotype test group"),
    taxon_rank = c("species", "unknown test rank"),
    parent_taxon_id = c(NA_integer_, local$parent_taxon_id)
  )
  expect_error(addACBenthicTaxa(con, input), "Unknown benthic rank")
  expect_equal(
    nrow(query(
      "SELECT taxon_id FROM discrete.benthic_taxa WHERE itis_tsn = 2000000002"
    )),
    0L
  )

  input$taxon_rank[[2L]] <- "informal group"
  result <- addACBenthicTaxa(con, input)
  expect_identical(result$submitted_itis_tsn, c(2000000003L, NA_integer_))
  expect_identical(result$itis_tsn, c(2000000002L, NA_integer_))
  expect_identical(result$taxon_id[[2L]], group$taxon_id)
  expect_identical(addACBenthicTaxa(con, input), result)
  expect_identical(
    query(
      "SELECT child.taxon_name, parent.itis_tsn AS parent_tsn
     FROM discrete.benthic_taxa child
     JOIN discrete.benthic_taxa parent ON parent.taxon_id = child.parent_taxon_id
     WHERE child.itis_tsn = 2000000002"
    ),
    data.frame(taxon_name = "Fixturegenus validus", parent_tsn = 2000000001L)
  )
})
