-- Install the verified parent taxa before their children.
CREATE TEMP TABLE benthic_taxa_seed_tree ON COMMIT DROP AS
WITH RECURSIVE tree (itis_tsn, parent_tsn, taxon_name, taxon_rank, depth) AS (
  SELECT source.itis_tsn, source.parent_tsn, source.taxon_name, source.taxon_rank, 0
  FROM pg_temp.benthic_taxa_seed_input source
  WHERE source.parent_tsn IS NULL
  UNION ALL
  SELECT child.itis_tsn, child.parent_tsn, child.taxon_name, child.taxon_rank, tree.depth + 1
  FROM tree JOIN pg_temp.benthic_taxa_seed_input child ON child.parent_tsn = tree.itis_tsn
)
SELECT * FROM tree;

CREATE UNIQUE INDEX ON pg_temp.benthic_taxa_seed_tree (itis_tsn);
CREATE INDEX ON pg_temp.benthic_taxa_seed_tree (depth);
ANALYZE pg_temp.benthic_taxa_seed_tree;

DO $benthic_taxa_seed$
DECLARE
  missing_tsn integer;
  seed_depth integer;
BEGIN
  SELECT itis_tsn INTO missing_tsn FROM pg_temp.benthic_taxa_seed_input source
  WHERE NOT EXISTS (
    SELECT FROM pg_temp.benthic_taxa_seed_tree tree WHERE tree.itis_tsn = source.itis_tsn
  )
  ORDER BY itis_tsn LIMIT 1;
  IF FOUND THEN
    RAISE EXCEPTION 'Benthic taxon import has an incomplete or invalid ITIS lineage at TSN %.', missing_tsn;
  END IF;

  -- Keep existing identifiers and their curated hierarchy.
  IF EXISTS (
    SELECT FROM pg_temp.benthic_taxa_seed_tree seed
    WHERE NOT EXISTS (SELECT FROM discrete.benthic_taxon_ranks existing WHERE existing.taxon_rank = seed.taxon_rank)
  ) THEN
    INSERT INTO discrete.benthic_taxon_ranks (taxon_rank)
    SELECT DISTINCT seed.taxon_rank FROM pg_temp.benthic_taxa_seed_tree seed
    WHERE NOT EXISTS (SELECT FROM discrete.benthic_taxon_ranks existing WHERE existing.taxon_rank = seed.taxon_rank)
    ORDER BY seed.taxon_rank
    ON CONFLICT (taxon_rank) DO NOTHING;
  END IF;

  FOR seed_depth IN SELECT DISTINCT depth FROM pg_temp.benthic_taxa_seed_tree ORDER BY depth LOOP
    UPDATE discrete.benthic_taxa AS local SET itis_tsn = seed.itis_tsn
    FROM pg_temp.benthic_taxa_seed_tree seed
    JOIN discrete.benthic_taxon_ranks rank USING (taxon_rank)
    LEFT JOIN discrete.benthic_taxa parent ON parent.itis_tsn = seed.parent_tsn
    WHERE seed.depth = seed_depth AND local.itis_tsn IS NULL
      AND (seed.parent_tsn IS NULL OR parent.taxon_id IS NOT NULL)
      AND local.taxon_name = seed.taxon_name AND local.taxon_rank_id = rank.taxon_rank_id
      AND local.parent_taxon_id IS NOT DISTINCT FROM parent.taxon_id
      AND NOT EXISTS (SELECT FROM discrete.benthic_taxa linked WHERE linked.itis_tsn = seed.itis_tsn);

    INSERT INTO discrete.benthic_taxa (parent_taxon_id, taxon_name, taxon_rank_id, itis_tsn)
    SELECT parent.taxon_id, seed.taxon_name, rank.taxon_rank_id, seed.itis_tsn
    FROM pg_temp.benthic_taxa_seed_tree seed
    JOIN discrete.benthic_taxon_ranks rank USING (taxon_rank)
    LEFT JOIN discrete.benthic_taxa parent ON parent.itis_tsn = seed.parent_tsn
    WHERE seed.depth = seed_depth
      AND (seed.parent_tsn IS NULL OR parent.taxon_id IS NOT NULL)
      AND NOT EXISTS (SELECT FROM discrete.benthic_taxa linked WHERE linked.itis_tsn = seed.itis_tsn)
    ORDER BY seed.itis_tsn;
  END LOOP;

  SELECT itis_tsn INTO missing_tsn FROM pg_temp.benthic_taxa_seed_tree seed
  WHERE NOT EXISTS (SELECT FROM discrete.benthic_taxa local WHERE local.itis_tsn = seed.itis_tsn)
  ORDER BY itis_tsn LIMIT 1;
  IF FOUND THEN
    RAISE EXCEPTION 'Benthic taxon import did not install ITIS TSN %.', missing_tsn;
  END IF;
END;
$benthic_taxa_seed$;

DROP TABLE pg_temp.benthic_taxa_seed_tree, pg_temp.benthic_taxa_seed_input;
