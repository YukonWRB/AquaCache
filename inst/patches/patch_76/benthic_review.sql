-- The benthic medium describes the organisms collected for identification.
INSERT INTO public.media_types (media_type, media_type_fr, description, description_fr, default_matrix_state_id)
SELECT 'benthic macroinvertebrates', U&'macroinvert\00E9br\00E9s benthiques',
  'Benthic organisms collected for taxonomic identification and enumeration.',
  U&'Organismes benthiques pr\00E9lev\00E9s pour identification taxonomique et d\00E9nombrement.',
  matrix_state_id
FROM public.matrix_states
WHERE matrix_state_code = 'not_applicable'
ON CONFLICT (media_type) DO NOTHING;

-- Historical lab worksheets may identify the original sample without a
-- mapped monitoring location. The sample group preserves its context.
INSERT INTO discrete.sample_types (sample_type, sample_type_fr, requires_location, requires_sample_group)
VALUES ('sample-benthic (unmapped location)', U&'\00E9chantillon benthique (lieu non appari\00E9)', false, true)
ON CONFLICT (sample_type) DO NOTHING;

CREATE OR REPLACE VIEW discrete.benthic_current_analyses WITH (security_invoker = true) AS
SELECT a.analysis_id, a.sample_id, a.lab_id, a.lab_sample_no, a.lab_report_no, a.taxonomist,
  a.analysis_datetime, a.reported_sample_label, a.reported_collection_date, a.import_run_id,
  a.source_sample_key, a.supersedes_analysis_id, a.analysis_kind, a.review_of_analysis_id,
  a.release_status, a.note
FROM discrete.benthic_analyses a
WHERE a.analysis_kind = 'routine' AND a.is_released
AND NOT EXISTS (
  SELECT FROM discrete.benthic_analyses replacement
  WHERE replacement.supersedes_analysis_id = a.analysis_id AND replacement.is_released
);

CREATE OR REPLACE VIEW discrete.benthic_taxon_totals WITH (security_invoker = true) AS
WITH RECURSIVE lineage (taxon_id, ancestor_id) AS (
  -- Start once per identified taxon in a current count, including explicit zeros.
  SELECT DISTINCT counts.taxon_id, counts.taxon_id
  FROM discrete.benthic_taxon_counts counts
  JOIN discrete.benthic_current_analyses analysis USING (analysis_id)
  WHERE counts.taxon_id IS NOT NULL
  UNION ALL
  SELECT lineage.taxon_id, parent.parent_taxon_id
  FROM lineage
  JOIN discrete.benthic_taxa AS parent ON parent.taxon_id = lineage.ancestor_id
  WHERE parent.parent_taxon_id IS NOT NULL
)
SELECT counts.analysis_id, counts.portion_no, lineage.ancestor_id AS taxon_id,
  coalesce(sum(counts.observed_count) FILTER (WHERE counts.taxon_id = lineage.ancestor_id), 0) AS direct_observed_count,
  sum(counts.observed_count) AS total_observed_count
FROM discrete.benthic_taxon_counts counts
JOIN discrete.benthic_current_analyses analysis USING (analysis_id)
JOIN lineage USING (taxon_id)
GROUP BY counts.analysis_id, counts.portion_no, lineage.ancestor_id;

CREATE OR REPLACE VIEW discrete.benthic_analysis_review WITH (security_invoker = true) AS
SELECT a.analysis_id, a.sample_id, a.reported_sample_label, a.reported_collection_date,
  s.location_id, a.lab_sample_no, a.analysis_kind, a.release_status,
  current_analysis.analysis_id IS NOT NULL AS is_current,
  a.supersedes_analysis_id, a.review_of_analysis_id, a.import_run_id,
  d.document_id AS source_document_id, d.name AS source_document_name,
  portions.portion_count, portions.single_portion_fraction_processed,
  portions.single_portion_sieve_size_um, observed.observed_row_count, reported.reported_row_count
FROM discrete.benthic_analyses a
JOIN discrete.samples s USING (sample_id)
LEFT JOIN discrete.benthic_current_analyses current_analysis USING (analysis_id)
LEFT JOIN discrete.import_runs ir ON ir.import_run_id = a.import_run_id
LEFT JOIN discrete.sample_documents sd
  ON sd.sample_id = a.sample_id AND sd.document_id = ir.source_document_id
LEFT JOIN files.documents d ON d.document_id = sd.document_id
CROSS JOIN LATERAL (
  SELECT count(*) AS portion_count,
    CASE WHEN count(*) = 1 THEN max(fraction_processed) END AS single_portion_fraction_processed,
    CASE WHEN count(*) = 1 THEN max(sieve_size_um) END AS single_portion_sieve_size_um
  FROM discrete.benthic_count_portions p WHERE p.analysis_id = a.analysis_id
) portions
CROSS JOIN LATERAL (
  SELECT count(*) AS observed_row_count
  FROM discrete.benthic_taxon_counts c WHERE c.analysis_id = a.analysis_id
) observed
CROSS JOIN LATERAL (
  SELECT count(*) AS reported_row_count
  FROM discrete.benthic_reported_counts r WHERE r.analysis_id = a.analysis_id
) reported;

DO $benthic_review_grants$
DECLARE
  reader_role name;
BEGIN
  -- The view retains permissions on the analyses, samples, and documents.
  FOR reader_role IN
    SELECT DISTINCT roles.rolname
    FROM pg_catalog.pg_class analyses
    CROSS JOIN LATERAL pg_catalog.aclexplode(analyses.relacl) acl
    JOIN pg_catalog.pg_roles roles ON roles.oid = acl.grantee
    WHERE analyses.oid = 'discrete.benthic_analyses'::regclass AND acl.privilege_type = 'SELECT'
  LOOP
    EXECUTE format('GRANT SELECT ON discrete.benthic_current_analyses, discrete.benthic_taxon_totals TO %I', reader_role);
    IF has_table_privilege(reader_role, 'discrete.import_runs', 'SELECT')
       AND has_table_privilege(reader_role, 'discrete.sample_documents', 'SELECT')
       AND has_column_privilege(reader_role, 'files.documents', 'document_id', 'SELECT')
       AND has_column_privilege(reader_role, 'files.documents', 'name', 'SELECT') THEN
      EXECUTE format('GRANT SELECT ON discrete.benthic_analysis_review TO %I', reader_role);
    END IF;
  END LOOP;
END;
$benthic_review_grants$;
