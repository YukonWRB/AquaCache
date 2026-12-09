DO $benthic_rank_keys$
BEGIN
  -- Preserve references from an earlier patch 76 install by mapping the
  -- original rank codes before changing either foreign key.
  IF EXISTS (
    SELECT FROM pg_catalog.pg_attribute
    WHERE attrelid = 'discrete.benthic_taxon_ranks'::regclass
      AND attname = 'taxon_rank_id' AND NOT attisdropped
  ) THEN
    IF EXISTS (
      SELECT FROM pg_catalog.pg_attribute
      WHERE attrelid = 'discrete.benthic_taxon_ranks'::regclass
        AND attname = 'taxon_rank_label' AND NOT attisdropped
    ) THEN
      ALTER TABLE discrete.benthic_taxon_ranks DROP COLUMN taxon_rank_label;
    END IF;
    RETURN;
  END IF;

  ALTER TABLE discrete.benthic_taxon_ranks
    ADD COLUMN taxon_rank_id integer GENERATED ALWAYS AS IDENTITY;

  ALTER TABLE discrete.benthic_taxa ADD COLUMN taxon_rank_id integer;
  UPDATE discrete.benthic_taxa t SET taxon_rank_id = r.taxon_rank_id
  FROM discrete.benthic_taxon_ranks r WHERE r.taxon_rank = t.taxon_rank;

  ALTER TABLE discrete.benthic_reporting_resolutions ADD COLUMN target_taxon_rank_id integer;
  UPDATE discrete.benthic_reporting_resolutions res SET target_taxon_rank_id = r.taxon_rank_id
  FROM discrete.benthic_taxon_ranks r WHERE r.taxon_rank = res.target_taxon_rank;

  ALTER TABLE discrete.benthic_taxa
    ALTER COLUMN taxon_rank_id SET NOT NULL,
    DROP COLUMN taxon_rank,
    ADD UNIQUE NULLS NOT DISTINCT (parent_taxon_id, taxon_rank_id, taxon_name);
  ALTER TABLE discrete.benthic_reporting_resolutions DROP COLUMN target_taxon_rank;

  ALTER TABLE discrete.benthic_taxon_ranks
    DROP CONSTRAINT benthic_taxon_ranks_pkey,
    ADD PRIMARY KEY (taxon_rank_id),
    ADD UNIQUE (taxon_rank);
  ALTER TABLE discrete.benthic_taxa
    ADD FOREIGN KEY (taxon_rank_id) REFERENCES discrete.benthic_taxon_ranks (taxon_rank_id);
  ALTER TABLE discrete.benthic_reporting_resolutions
    ADD FOREIGN KEY (target_taxon_rank_id) REFERENCES discrete.benthic_taxon_ranks (taxon_rank_id);
END;
$benthic_rank_keys$;
