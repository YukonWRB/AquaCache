-- Samples, field visits, documents, and upload provenance use the existing
-- discrete and files workflows. None of the benthic metadata is required
-- to enter a count against a sample.
INSERT INTO public.units (unit_name) VALUES ('g') ON CONFLICT (unit_name) DO NOTHING;

CREATE TABLE discrete.benthic_sample_effort (
  sample_id integer PRIMARY KEY REFERENCES discrete.samples (sample_id) ON DELETE CASCADE,
  protocol_method_id integer REFERENCES discrete.protocols_methods (protocol_method_id),
  protocol_version text CHECK (protocol_version ~ '[^[:space:]]'),
  sampled_habitat text CHECK (sampled_habitat ~ '[^[:space:]]'),
  sampled_area_m2 numeric CHECK (sampled_area_m2 > 0 AND sampled_area_m2 < 'Infinity'::numeric),
  sampling_duration_s numeric CHECK (sampling_duration_s > 0 AND sampling_duration_s < 'Infinity'::numeric),
  field_mesh_um integer CHECK (field_mesh_um > 0),
  grab_count integer CHECK (grab_count > 0)
);

CREATE TABLE discrete.benthic_taxon_ranks (
  taxon_rank_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  taxon_rank text NOT NULL UNIQUE CHECK (taxon_rank ~ '^[a-z]+( [a-z]+)*$')
);
INSERT INTO discrete.benthic_taxon_ranks (taxon_rank) VALUES
  ('kingdom'), ('phylum'), ('subphylum'), ('class'), ('subclass'),
  ('order'), ('suborder'), ('infraorder'), ('superfamily'), ('family'),
  ('subfamily'), ('tribe'), ('subtribe'), ('genus'), ('subgenus'),
  ('species'), ('subspecies'), ('species group'), ('complex'), ('informal group'), ('unranked');

CREATE TABLE discrete.benthic_taxa (
  taxon_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  parent_taxon_id integer REFERENCES discrete.benthic_taxa (taxon_id),
  taxon_name text NOT NULL CHECK (taxon_name = btrim(taxon_name) AND taxon_name ~ '[^[:space:]]'),
  taxon_rank_id integer NOT NULL REFERENCES discrete.benthic_taxon_ranks (taxon_rank_id),
  itis_tsn integer UNIQUE CHECK (itis_tsn > 0),
  UNIQUE NULLS NOT DISTINCT (parent_taxon_id, taxon_rank_id, taxon_name)
);

CREATE FUNCTION discrete.check_benthic_taxon_parent()
RETURNS trigger
LANGUAGE plpgsql
SET search_path TO pg_catalog
AS $function$
DECLARE
  ancestor_id integer := NEW.parent_taxon_id;
BEGIN
  WHILE ancestor_id IS NOT NULL LOOP
    IF ancestor_id = NEW.taxon_id THEN
      RAISE EXCEPTION 'Taxon % cannot be its own ancestor.', NEW.taxon_id
        USING ERRCODE = 'check_violation';
    END IF;

    -- Lock each link until commit so concurrent edits cannot introduce a cycle.
    SELECT parent_taxon_id INTO ancestor_id
    FROM discrete.benthic_taxa
    WHERE taxon_id = ancestor_id
    FOR SHARE;
  END LOOP;
  RETURN NEW;
END;
$function$;

CREATE TRIGGER check_taxon_parent
  BEFORE INSERT OR UPDATE OF parent_taxon_id, taxon_id ON discrete.benthic_taxa
  FOR EACH ROW EXECUTE FUNCTION discrete.check_benthic_taxon_parent();

CREATE TABLE discrete.benthic_analyses (
  analysis_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  sample_id integer NOT NULL REFERENCES discrete.samples (sample_id) ON DELETE RESTRICT,
  lab_id integer REFERENCES discrete.laboratories (lab_id),
  lab_sample_no text CHECK (lab_sample_no ~ '[^[:space:]]'),
  lab_report_no text CHECK (lab_report_no ~ '[^[:space:]]'),
  taxonomist text CHECK (taxonomist ~ '[^[:space:]]'),
  analysis_datetime timestamptz,
  reported_sample_label text CHECK (reported_sample_label ~ '[^[:space:]]'),
  reported_collection_date date,
  import_run_id integer REFERENCES discrete.import_runs (import_run_id) ON DELETE RESTRICT,
  source_sample_key text CHECK (source_sample_key IS NULL OR
    (import_run_id IS NOT NULL AND source_sample_key ~ '[^[:space:]]')),
  supersedes_analysis_id integer UNIQUE CHECK (supersedes_analysis_id < analysis_id),
  analysis_kind text NOT NULL DEFAULT 'routine'
    CHECK (analysis_kind IN ('routine', 'qc_recount', 'qc_resort', 'qc_identification')),
  review_of_analysis_id integer CHECK (review_of_analysis_id < analysis_id),
  release_status text NOT NULL DEFAULT 'draft' CHECK (release_status IN ('draft', 'released')),
  note text,
  analysis_kind_key smallint GENERATED ALWAYS AS (
    CASE analysis_kind
      WHEN 'routine' THEN 1
      WHEN 'qc_recount' THEN 2
      WHEN 'qc_resort' THEN 3
      WHEN 'qc_identification' THEN 4
    END::smallint
  ) STORED NOT NULL,
  is_released boolean GENERATED ALWAYS AS (release_status = 'released') STORED,
  requires_released_predecessor boolean GENERATED ALWAYS AS (
    CASE WHEN release_status = 'released' AND supersedes_analysis_id IS NOT NULL THEN true END
  ) STORED,
  CHECK ((analysis_kind = 'routine') = (review_of_analysis_id IS NULL)),
  UNIQUE (sample_id, analysis_id),
  UNIQUE (sample_id, analysis_id, analysis_kind_key),
  UNIQUE (analysis_id, is_released),
  CONSTRAINT benthic_analyses_supersedes_kind_fkey FOREIGN KEY (sample_id, supersedes_analysis_id, analysis_kind_key)
    REFERENCES discrete.benthic_analyses (sample_id, analysis_id, analysis_kind_key) ON DELETE RESTRICT,
  CONSTRAINT benthic_analyses_supersedes_release_fkey FOREIGN KEY (supersedes_analysis_id, requires_released_predecessor)
    REFERENCES discrete.benthic_analyses (analysis_id, is_released),
  FOREIGN KEY (sample_id, review_of_analysis_id)
    REFERENCES discrete.benthic_analyses (sample_id, analysis_id) ON DELETE RESTRICT
);
CREATE INDEX benthic_analyses_review_of_idx ON discrete.benthic_analyses (review_of_analysis_id)
  WHERE review_of_analysis_id IS NOT NULL;
CREATE UNIQUE INDEX benthic_analyses_import_sample_idx
  ON discrete.benthic_analyses (import_run_id, sample_id, source_sample_key) NULLS NOT DISTINCT
  WHERE import_run_id IS NOT NULL;

CREATE TABLE discrete.benthic_count_portions (
  analysis_id integer NOT NULL REFERENCES discrete.benthic_analyses (analysis_id) ON DELETE CASCADE,
  portion_no integer NOT NULL DEFAULT 1 CHECK (portion_no > 0),
  parent_portion_no integer CHECK (parent_portion_no < portion_no),
  portion_kind text NOT NULL DEFAULT 'unknown'
    CHECK (portion_kind IN ('whole_sample', 'sieve_fraction', 'subsample', 'supplemental', 'unknown')),
  portion_label text CHECK (portion_label ~ '[^[:space:]]'),
  fraction_processed numeric CHECK (fraction_processed > 0 AND fraction_processed <= 1),
  fraction_basis text CHECK (fraction_basis IN ('mass', 'volume', 'tray_cells', 'tray_area', 'organisms', 'other')),
  amount_processed numeric CHECK (amount_processed > 0 AND amount_processed < 'Infinity'::numeric),
  amount_available numeric CHECK (amount_available > 0 AND amount_available < 'Infinity'::numeric),
  amount_unit_id integer REFERENCES public.units (unit_id),
  target_count integer CHECK (target_count > 0),
  subsampling_method text CHECK (subsampling_method ~ '[^[:space:]]'),
  sieve_size_um integer CHECK (sieve_size_um > 0),
  PRIMARY KEY (analysis_id, portion_no),
  FOREIGN KEY (analysis_id, parent_portion_no)
    REFERENCES discrete.benthic_count_portions (analysis_id, portion_no) ON DELETE CASCADE,
  CHECK ((amount_processed IS NULL) = (amount_available IS NULL)),
  CHECK (amount_processed IS NULL OR (fraction_basis IS NOT NULL AND amount_processed <= amount_available)),
  CHECK (amount_processed IS NULL OR fraction_basis NOT IN ('mass', 'volume', 'tray_area') OR amount_unit_id IS NOT NULL),
  CHECK (amount_unit_id IS NULL OR amount_processed IS NOT NULL),
  CHECK (portion_kind <> 'whole_sample' OR (
    parent_portion_no IS NULL AND (fraction_processed IS NULL OR fraction_processed = 1)
    AND (amount_processed IS NULL OR amount_processed = amount_available)
  ))
);

-- The ordinary entry path requires only a sample link and the taxon/count
-- rows. The application can later edit the default portion or add others.
CREATE FUNCTION discrete.add_benthic_default_portion()
RETURNS trigger
LANGUAGE plpgsql
SET search_path TO pg_catalog
AS $function$
BEGIN
  INSERT INTO discrete.benthic_count_portions (analysis_id) VALUES (NEW.analysis_id);
  RETURN NULL;
END;
$function$;

CREATE TRIGGER add_benthic_default_portion
  AFTER INSERT ON discrete.benthic_analyses
  FOR EACH ROW EXECUTE FUNCTION discrete.add_benthic_default_portion();

CREATE TABLE discrete.benthic_taxon_counts (
  taxon_count_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  analysis_id integer NOT NULL,
  portion_no integer NOT NULL DEFAULT 1,
  taxon_id integer REFERENCES discrete.benthic_taxa (taxon_id),
  reported_taxon_name text NOT NULL CHECK (reported_taxon_name ~ '[^[:space:]]'),
  reported_taxon_code text CHECK (reported_taxon_code ~ '[^[:space:]]'),
  observed_count integer NOT NULL CHECK (observed_count >= 0),
  life_stage text CHECK (life_stage ~ '[^[:space:]]'),
  lab_flag text CHECK (lab_flag ~ '[^[:space:]]'),
  source_sheet text CHECK (source_sheet ~ '[^[:space:]]'),
  source_row_number integer CHECK (source_row_number > 0),
  source_column_number integer CHECK (source_column_number > 0),
  FOREIGN KEY (analysis_id, portion_no)
    REFERENCES discrete.benthic_count_portions (analysis_id, portion_no) ON DELETE CASCADE
);
CREATE INDEX benthic_taxon_counts_portion_idx ON discrete.benthic_taxon_counts (analysis_id, portion_no);
CREATE INDEX benthic_taxon_counts_taxon_idx ON discrete.benthic_taxon_counts (taxon_id) WHERE taxon_id IS NOT NULL;
CREATE UNIQUE INDEX benthic_taxon_counts_source_idx ON discrete.benthic_taxon_counts
  (analysis_id, portion_no, source_sheet, source_row_number, source_column_number) NULLS NOT DISTINCT
  WHERE source_row_number IS NOT NULL;

CREATE TABLE discrete.benthic_reporting_resolutions (
  reporting_resolution_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  reporting_resolution text NOT NULL UNIQUE CHECK (reporting_resolution ~ '[^[:space:]]'),
  target_taxon_rank_id integer REFERENCES discrete.benthic_taxon_ranks (taxon_rank_id)
);
INSERT INTO discrete.benthic_reporting_resolutions (reporting_resolution, target_taxon_rank_id)
SELECT taxon_rank, taxon_rank_id
FROM discrete.benthic_taxon_ranks
WHERE taxon_rank IN ('phylum','subphylum','class','order','family','subfamily','tribe','genus','species')
UNION ALL SELECT 'as identified', NULL;

CREATE TABLE discrete.benthic_reported_counts (
  reported_count_id integer GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  analysis_id integer NOT NULL REFERENCES discrete.benthic_analyses (analysis_id) ON DELETE CASCADE,
  taxon_id integer REFERENCES discrete.benthic_taxa (taxon_id),
  reported_label text NOT NULL CHECK (reported_label ~ '[^[:space:]]'),
  reported_count numeric NOT NULL CHECK (reported_count >= 0 AND reported_count < 'Infinity'::numeric),
  reporting_resolution_id integer REFERENCES discrete.benthic_reporting_resolutions (reporting_resolution_id),
  included_in_report_total boolean,
  is_subtotal boolean NOT NULL DEFAULT false CHECK (NOT is_subtotal OR taxon_id IS NULL),
  source_sheet text CHECK (source_sheet ~ '[^[:space:]]'),
  source_row_number integer CHECK (source_row_number > 0),
  source_column_number integer CHECK (source_column_number > 0)
);
CREATE INDEX benthic_reported_counts_analysis_idx ON discrete.benthic_reported_counts (analysis_id);
CREATE INDEX benthic_reported_counts_taxon_idx ON discrete.benthic_reported_counts (taxon_id) WHERE taxon_id IS NOT NULL;
CREATE INDEX benthic_reported_counts_resolution_idx ON discrete.benthic_reported_counts (reporting_resolution_id)
  WHERE reporting_resolution_id IS NOT NULL;
CREATE UNIQUE INDEX benthic_reported_counts_source_idx ON discrete.benthic_reported_counts
  (analysis_id, source_sheet, source_row_number, source_column_number) NULLS NOT DISTINCT
  WHERE source_row_number IS NOT NULL;

ALTER TABLE discrete.benthic_sample_effort ENABLE ROW LEVEL SECURITY;
ALTER TABLE discrete.benthic_analyses ENABLE ROW LEVEL SECURITY;
ALTER TABLE discrete.benthic_count_portions ENABLE ROW LEVEL SECURITY;
ALTER TABLE discrete.benthic_taxon_counts ENABLE ROW LEVEL SECURITY;
ALTER TABLE discrete.benthic_reported_counts ENABLE ROW LEVEL SECURITY;

CREATE POLICY parent_sample_access ON discrete.benthic_sample_effort
  USING (EXISTS (SELECT FROM discrete.samples s WHERE s.sample_id = benthic_sample_effort.sample_id));
CREATE POLICY parent_sample_access ON discrete.benthic_analyses
  USING (EXISTS (SELECT FROM discrete.samples s WHERE s.sample_id = benthic_analyses.sample_id)
    AND (release_status = 'released' OR pg_has_role(current_user, 'admin', 'USAGE')));
CREATE POLICY parent_analysis_access ON discrete.benthic_count_portions
  USING (EXISTS (SELECT FROM discrete.benthic_analyses a WHERE a.analysis_id = benthic_count_portions.analysis_id));
CREATE POLICY parent_analysis_access ON discrete.benthic_taxon_counts
  USING (EXISTS (SELECT FROM discrete.benthic_analyses a WHERE a.analysis_id = benthic_taxon_counts.analysis_id));
CREATE POLICY parent_analysis_access ON discrete.benthic_reported_counts
  USING (EXISTS (SELECT FROM discrete.benthic_analyses a WHERE a.analysis_id = benthic_reported_counts.analysis_id));

DO $benthic_grants$
DECLARE
  reader_role name;
BEGIN
  -- Use the target database's existing explicit sample reader grants.
  FOR reader_role IN
    SELECT DISTINCT roles.rolname
    FROM pg_catalog.pg_class AS samples
    CROSS JOIN LATERAL pg_catalog.aclexplode(samples.relacl) AS acl
    JOIN pg_catalog.pg_roles AS roles ON roles.oid = acl.grantee
    WHERE samples.oid = 'discrete.samples'::regclass AND acl.privilege_type = 'SELECT'
  LOOP
    EXECUTE format(
      'GRANT SELECT ON discrete.benthic_sample_effort, discrete.benthic_taxon_ranks,
         discrete.benthic_taxa, discrete.benthic_analyses, discrete.benthic_count_portions,
         discrete.benthic_taxon_counts, discrete.benthic_reporting_resolutions,
         discrete.benthic_reported_counts TO %I',
      reader_role
    );
  END LOOP;
END;
$benthic_grants$;

GRANT SELECT, INSERT, UPDATE, DELETE ON discrete.benthic_sample_effort,
  discrete.benthic_taxa, discrete.benthic_analyses, discrete.benthic_count_portions,
  discrete.benthic_taxon_counts, discrete.benthic_reported_counts TO admin;
GRANT SELECT ON discrete.benthic_taxon_ranks, discrete.benthic_reporting_resolutions TO admin;
