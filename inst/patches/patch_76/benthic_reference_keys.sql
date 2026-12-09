DO $benthic_reference_keys$
BEGIN
  IF EXISTS (
    SELECT FROM pg_catalog.pg_attribute
    WHERE attrelid = 'discrete.benthic_reported_counts'::regclass
      AND attname = 'reporting_resolution' AND NOT attisdropped
  ) THEN
    ALTER TABLE discrete.benthic_reporting_resolutions
      ADD COLUMN reporting_resolution_id integer GENERATED ALWAYS AS IDENTITY;
    ALTER TABLE discrete.benthic_reported_counts ADD COLUMN reporting_resolution_id integer;
    UPDATE discrete.benthic_reported_counts c SET reporting_resolution_id = r.reporting_resolution_id
    FROM discrete.benthic_reporting_resolutions r WHERE r.reporting_resolution = c.reporting_resolution;

    ALTER TABLE discrete.benthic_reported_counts DROP COLUMN reporting_resolution;
    ALTER TABLE discrete.benthic_reporting_resolutions
      DROP CONSTRAINT benthic_reporting_resolutions_pkey,
      ADD PRIMARY KEY (reporting_resolution_id),
      ADD UNIQUE (reporting_resolution);
    ALTER TABLE discrete.benthic_reported_counts ADD FOREIGN KEY (reporting_resolution_id)
      REFERENCES discrete.benthic_reporting_resolutions (reporting_resolution_id);
    CREATE INDEX benthic_reported_counts_resolution_idx ON discrete.benthic_reported_counts (reporting_resolution_id)
      WHERE reporting_resolution_id IS NOT NULL;
  END IF;

  IF EXISTS (
    SELECT FROM pg_catalog.pg_attribute
    WHERE attrelid = 'discrete.benthic_analyses'::regclass
      AND attname = 'superseded_release_status' AND NOT attisdropped
  ) THEN
    -- Earlier patch 76 views depend on the old generated text column. The
    -- review script recreates them with the updated projection and grants.
    IF to_regclass('discrete.benthic_current_analyses') IS NOT NULL THEN
      DROP VIEW IF EXISTS discrete.benthic_analysis_review, discrete.benthic_taxon_totals,
        discrete.benthic_current_analyses;
    END IF;

    ALTER TABLE discrete.benthic_analyses
      ADD COLUMN analysis_kind_key smallint GENERATED ALWAYS AS (
        CASE analysis_kind
          WHEN 'routine' THEN 1
          WHEN 'qc_recount' THEN 2
          WHEN 'qc_resort' THEN 3
          WHEN 'qc_identification' THEN 4
        END::smallint
      ) STORED NOT NULL,
      ADD COLUMN is_released boolean GENERATED ALWAYS AS (release_status = 'released') STORED,
      ADD COLUMN requires_released_predecessor boolean GENERATED ALWAYS AS (
        CASE WHEN release_status = 'released' AND supersedes_analysis_id IS NOT NULL THEN true END
      ) STORED,
      DROP CONSTRAINT benthic_analyses_sample_id_supersedes_analysis_id_analysis_fkey,
      DROP CONSTRAINT benthic_analyses_supersedes_analysis_id_superseded_release_fkey,
      DROP CONSTRAINT benthic_analyses_sample_id_analysis_id_analysis_kind_key,
      DROP CONSTRAINT benthic_analyses_analysis_id_release_status_key,
      DROP COLUMN superseded_release_status,
      ADD UNIQUE (sample_id, analysis_id, analysis_kind_key),
      ADD UNIQUE (analysis_id, is_released),
      ADD CONSTRAINT benthic_analyses_supersedes_kind_fkey FOREIGN KEY (sample_id, supersedes_analysis_id, analysis_kind_key)
        REFERENCES discrete.benthic_analyses (sample_id, analysis_id, analysis_kind_key) ON DELETE RESTRICT,
      ADD CONSTRAINT benthic_analyses_supersedes_release_fkey FOREIGN KEY (supersedes_analysis_id, requires_released_predecessor)
        REFERENCES discrete.benthic_analyses (analysis_id, is_released);
  END IF;
END;
$benthic_reference_keys$;
