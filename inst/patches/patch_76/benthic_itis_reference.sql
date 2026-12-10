CREATE TABLE IF NOT EXISTS discrete.benthic_itis_reference (
  itis_tsn integer PRIMARY KEY CHECK (itis_tsn > 0),
  parent_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  scientific_name text NOT NULL CHECK (btrim(scientific_name) <> ''),
  name_without_rank text,
  kingdom text NOT NULL,
  taxon_rank text NOT NULL,
  name_usage text NOT NULL CHECK (name_usage IN ('accepted', 'valid', 'not accepted', 'invalid')),
  invertebrate boolean NOT NULL DEFAULT false,
  source_release date
);

-- A verified out-of-scope TSN can be used locally, and releases can retire names.
ALTER TABLE discrete.benthic_taxa DROP CONSTRAINT IF EXISTS benthic_taxa_itis_tsn_fkey;

-- Earlier drafts stored the same names with a smaller set of lookup fields.
ALTER TABLE discrete.benthic_itis_reference
  ADD COLUMN IF NOT EXISTS name_without_rank text,
  ADD COLUMN IF NOT EXISTS invertebrate boolean NOT NULL DEFAULT false,
  ADD COLUMN IF NOT EXISTS source_release date,
  DROP COLUMN IF EXISTS north_america,
  DROP COLUMN IF EXISTS canada,
  DROP COLUMN IF EXISTS alaska;

CREATE INDEX IF NOT EXISTS benthic_itis_reference_scientific_name_idx
  ON discrete.benthic_itis_reference (lower(regexp_replace(btrim(scientific_name), '[[:space:]]+', ' ', 'g')));
CREATE INDEX IF NOT EXISTS benthic_itis_reference_plain_name_idx
  ON discrete.benthic_itis_reference (lower(regexp_replace(btrim(name_without_rank), '[[:space:]]+', ' ', 'g')));
CREATE INDEX IF NOT EXISTS benthic_itis_reference_parent_idx
  ON discrete.benthic_itis_reference (parent_tsn) WHERE parent_tsn IS NOT NULL;

CREATE TABLE IF NOT EXISTS discrete.benthic_itis_synonyms (
  synonym_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  accepted_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  PRIMARY KEY (synonym_tsn, accepted_tsn),
  CHECK (synonym_tsn <> accepted_tsn)
);
CREATE INDEX IF NOT EXISTS benthic_itis_synonyms_accepted_idx ON discrete.benthic_itis_synonyms (accepted_tsn);

COMMENT ON TABLE discrete.benthic_itis_reference IS
  'Worldwide ITIS invertebrate names, their synonyms, and required lineages and targets. Updated by the AquaCache ITIS synchronizer. Local observation links use discrete.benthic_taxa.';
COMMENT ON COLUMN discrete.benthic_itis_reference.itis_tsn IS
  'Taxonomic Serial Number assigned by ITIS to the scientific name.';
COMMENT ON COLUMN discrete.benthic_itis_reference.parent_tsn IS
  'ITIS TSN of the immediate parent when supplied by the source.';
COMMENT ON COLUMN discrete.benthic_itis_reference.scientific_name IS
  'Scientific name from ITIS with nomenclatural rank indicators where supplied.';
COMMENT ON COLUMN discrete.benthic_itis_reference.name_without_rank IS
  'Scientific name components joined without nomenclatural rank indicators for workbook lookup.';
COMMENT ON COLUMN discrete.benthic_itis_reference.kingdom IS 'Kingdom assigned by ITIS.';
COMMENT ON COLUMN discrete.benthic_itis_reference.taxon_rank IS 'Taxonomic rank assigned by ITIS.';
COMMENT ON COLUMN discrete.benthic_itis_reference.name_usage IS
  'Standing of the name in its ITIS release. Valid and accepted names are current in their respective kingdoms.';
COMMENT ON COLUMN discrete.benthic_itis_reference.invertebrate IS
  'Identifies valid animal names with complete ITIS ancestry outside Vertebrata.';
COMMENT ON COLUMN discrete.benthic_itis_reference.source_release IS
  'Calendar date of the ITIS release that supplied this row.';
COMMENT ON TABLE discrete.benthic_itis_synonyms IS
  'ITIS links from a name in synonymy to its accepted targets. A name can have more than one target.';
COMMENT ON COLUMN discrete.benthic_itis_synonyms.synonym_tsn IS 'ITIS TSN of the name in synonymy.';
COMMENT ON COLUMN discrete.benthic_itis_synonyms.accepted_tsn IS 'ITIS TSN of one accepted or valid target.';

CREATE UNIQUE INDEX IF NOT EXISTS version_info_benthic_itis_item_idx
  ON information.version_info (item)
  WHERE item IN ('Benthic ITIS release', 'Benthic ITIS checksum', 'Benthic ITIS available checksum');
CREATE UNIQUE INDEX IF NOT EXISTS version_info_benthic_itis_scope_idx
  ON information.version_info (item) WHERE item = 'Benthic ITIS lookup scope';
INSERT INTO information.version_info (item)
VALUES ('Benthic ITIS release'), ('Benthic ITIS checksum'), ('Benthic ITIS available checksum'),
  ('Benthic ITIS lookup scope')
ON CONFLICT DO NOTHING;

DO $benthic_itis_grants$
DECLARE
  reader_role name;
BEGIN
  FOR reader_role IN
    SELECT DISTINCT roles.rolname
    FROM pg_catalog.pg_class taxa
    CROSS JOIN LATERAL pg_catalog.aclexplode(taxa.relacl) acl
    JOIN pg_catalog.pg_roles roles ON roles.oid = acl.grantee
    WHERE taxa.oid = 'discrete.benthic_taxa'::regclass AND acl.privilege_type = 'SELECT'
  LOOP
    EXECUTE format('GRANT SELECT ON discrete.benthic_itis_reference, discrete.benthic_itis_synonyms TO %I', reader_role);
  END LOOP;
END;
$benthic_itis_grants$;
GRANT SELECT, INSERT, UPDATE, DELETE ON discrete.benthic_itis_reference, discrete.benthic_itis_synonyms TO admin;
