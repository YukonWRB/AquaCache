test_that("benthic field effort, processing portions and revisions preserve count scope", {
  skip_if(Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true", "Opt in to the benthic testdb fixture")
  con <- AquaConnect(name = "testdb", host = "10.250.12.154", check = FALSE, silent = TRUE)
  on.exit(DBI::dbDisconnect(con))
  query <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
  execute <- function(sql, ...) invisible(DBI::dbExecute(con, sql, ...))
  stopifnot(query("SELECT current_database() = 'testdb' AND current_user = 'postgres' AS ok")$ok)
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
  expect_database_error <- function(sql, params, pattern) {
    execute("SAVEPOINT benthic_invalid_input")
    on.exit({
      execute("ROLLBACK TO SAVEPOINT benthic_invalid_input")
      execute("RELEASE SAVEPOINT benthic_invalid_input")
    })
    statement <- DBI::dbSendStatement(con, sql)
    expect_error(tryCatch({
      DBI::dbBind(statement, params)
      DBI::dbGetRowsAffected(statement)
    }, finally = DBI::dbClearResult(statement)), pattern)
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
     WHERE a.analysis_id=$1", params = list(mass)
  )
  expect_identical(mass_context$fraction, 0.25)
  expect_identical(mass_context$unit_name, "g")
  expect_identical(mass_context$duration, 180L)
  expect_identical(mass_context$field_mesh_um, 400L)
  expect_database_error(
    "UPDATE discrete.benthic_count_portions SET amount_processed=101 WHERE analysis_id=$1",
    list(mass), "violates check constraint"
  )

  execute(
    "UPDATE discrete.benthic_count_portions SET portion_kind='subsample', fraction_basis='tray_cells',
       amount_processed=5, amount_available=30, target_count=500
     WHERE analysis_id=$1 AND portion_no=1", params = list(fixed)
  )
  execute(
    "INSERT INTO discrete.benthic_count_portions (analysis_id,portion_no,portion_kind,portion_label)
     VALUES ($1,2,'supplemental','Large/rare search')", params = list(fixed)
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
     WHERE t.analysis_id=$1 ORDER BY t.portion_no", params = list(fixed)
  )
  expect_identical(rollup$portion_kind, c("subsample", "supplemental"))
  expect_identical(rollup$total, c(500L, 6L))
  expect_identical(rollup$target_count, c(500L, NA_integer_))
  review <- query(
    "SELECT portion_count::int, observed_row_count::int, single_portion_fraction_processed::float8
     FROM discrete.benthic_analysis_review WHERE analysis_id=$1", params = list(fixed)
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
  expect_identical(mixed, data.frame(
    taxon_id = c(taxon, child[["Counted"]], child[["Zero"]]),
    direct = c(25L, 5L, 0L), total = c(30L, 5L, 0L)
  ))

  resolution <- query(
    "INSERT INTO discrete.benthic_reporting_resolutions (reporting_resolution)
     VALUES ($1) RETURNING reporting_resolution_id",
    params = list(sprintf("Reporting resolution test %s", Sys.getpid()))
  )$reporting_resolution_id
  execute(
    "INSERT INTO discrete.benthic_reported_counts (analysis_id,reported_label,reported_count,reporting_resolution_id)
     VALUES ($1,'Lab estimate',30,$2)", params = list(composite, resolution)
  )
  resolution_name <- sprintf("Revised resolution test %s", Sys.getpid())
  execute("UPDATE discrete.benthic_reporting_resolutions SET reporting_resolution=$1 WHERE reporting_resolution_id=$2",
    params = list(resolution_name, resolution))
  expect_identical(query(
    "SELECT r.reporting_resolution FROM discrete.benthic_reported_counts c
     JOIN discrete.benthic_reporting_resolutions r USING (reporting_resolution_id) WHERE c.analysis_id=$1",
    params = list(composite)
  )$reporting_resolution, resolution_name)

  execute("SET LOCAL ROLE admin")
  expect_database_error(
    "INSERT INTO discrete.benthic_analyses (sample_id,supersedes_analysis_id,review_of_analysis_id,analysis_kind)
     VALUES ($1,$2,$2,'qc_recount')", list(samples[["fixed count"]], fixed), "benthic_analyses_supersedes_kind_fkey"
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
     VALUES ($1,$2,'qc_recount')", list(samples[["fixed count"]], composite), "violates foreign key"
  )
  expect_database_error(
    "INSERT INTO discrete.benthic_analyses (sample_id,supersedes_analysis_id,release_status)
     VALUES ($1,$2,'released')", list(samples[["composite"]], revision), "violates foreign key"
  )
  execute(
    "INSERT INTO discrete.benthic_taxon_counts (analysis_id,taxon_id,reported_taxon_name,observed_count)
     VALUES ($1,$3,'Ephemeroptera',31),($2,$3,'Ephemeroptera',29)",
    params = list(revision, qc, taxon)
  )
  execute("SET LOCAL ROLE public_reader")
  expect_identical(query(
    "SELECT analysis_id FROM discrete.benthic_analyses WHERE sample_id=$1 ORDER BY analysis_id",
    params = list(samples[["composite"]])
  )$analysis_id, c(composite, qc))
  expect_identical(query(
    "SELECT analysis_id FROM discrete.benthic_analysis_review WHERE sample_id=$1 AND is_current",
    params = list(samples[["composite"]])
  )$analysis_id, composite)
  expect_identical(query(
    "SELECT e.grab_count, (t.total_observed_count/e.sampled_area_m2)::float8 AS density
     FROM discrete.benthic_taxon_totals t JOIN discrete.benthic_analyses a USING (analysis_id)
     JOIN discrete.benthic_sample_effort e USING (sample_id) WHERE e.sample_id=$1",
    params = list(samples[["composite"]])
  ), data.frame(grab_count = 3L, density = 100))

  execute("SET LOCAL ROLE admin")
  execute("UPDATE discrete.benthic_analyses SET release_status='released' WHERE analysis_id=$1", params = list(revision))
  execute("SET LOCAL ROLE public_reader")
  expect_identical(query(
    "SELECT t.analysis_id,t.total_observed_count::int AS total
     FROM discrete.benthic_taxon_totals t JOIN discrete.benthic_analyses a USING (analysis_id)
     WHERE a.sample_id=$1", params = list(samples[["composite"]])
  ), data.frame(analysis_id = revision, total = 31L))
  expect_identical(query(
    "SELECT c.observed_count FROM discrete.benthic_taxon_counts c JOIN discrete.benthic_analyses a USING (analysis_id)
     WHERE a.sample_id=$1 ORDER BY a.analysis_id", params = list(samples[["composite"]])
  )$observed_count, c(30L, 31L, 29L))
  execute("RESET ROLE")
  execute("SET CONSTRAINTS ALL IMMEDIATE")
})

test_that("the patch 76 ITIS reference includes regional names, untagged parents and synonym targets", {
  skip_if(Sys.getenv("AQUACACHE_TEST_BENTHIC") != "true", "Opt in to the benthic testdb fixture")
  con <- AquaConnect(name = "testdb", host = "10.250.12.154", check = FALSE, silent = TRUE)
  on.exit(DBI::dbDisconnect(con))
  query <- function(sql) DBI::dbGetQuery(con, sql)
  stopifnot(query("SELECT current_database() = 'testdb' AND current_user = 'postgres' AS ok")$ok)
  DBI::dbExecute(con, "SET default_transaction_read_only = on")
  DBI::dbExecute(con, "SET ROLE public_reader")

  expect_identical(query(
    "SELECT count(*)::int AS total,
            count(*) FILTER (WHERE north_america OR canada OR alaska)::int AS regional,
            count(*) FILTER (WHERE NOT north_america AND canada)::int AS canada_without_division,
            count(*) FILTER (WHERE NOT north_america AND NOT canada AND alaska)::int AS only_alaska
     FROM discrete.benthic_itis_reference"
  ), data.frame(total = 132063L, regional = 110209L, canada_without_division = 239L, only_alaska = 44L))
  expect_identical(query(
    "SELECT parent.scientific_name, parent.north_america OR parent.canada OR parent.alaska AS tagged
     FROM discrete.benthic_itis_reference child
     JOIN discrete.benthic_itis_reference parent ON parent.itis_tsn = child.parent_tsn
     WHERE child.scientific_name LIKE 'Ameletus %'
       AND (child.north_america OR child.canada OR child.alaska)
     GROUP BY parent.itis_tsn"
  ), data.frame(scientific_name = "Ameletus", tagged = FALSE))
  expect_identical(query(
    "SELECT name.scientific_name FROM discrete.benthic_itis_synonyms syn
     JOIN discrete.benthic_itis_reference name ON name.itis_tsn = syn.accepted_tsn
     WHERE syn.synonym_tsn = 22148 ORDER BY syn.accepted_tsn"
  )$scientific_name, c("Viola purpurea var. venosa", "Viola purpurea var. purpurea"))
  expect_identical(query(
    "SELECT count(*)::int AS total FROM discrete.benthic_itis_synonyms"
  )$total, 11170L)
})
