CREATE TABLE IF NOT EXISTS discrete.benthic_itis_reference (
  itis_tsn integer PRIMARY KEY CHECK (itis_tsn > 0),
  scientific_name text NOT NULL CHECK (scientific_name ~ '[^[:space:]]'),
  kingdom text NOT NULL,
  taxon_rank text NOT NULL,
  name_usage text NOT NULL CHECK (name_usage IN ('accepted', 'valid', 'not accepted', 'invalid')),
  parent_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  north_america boolean NOT NULL,
  canada boolean NOT NULL,
  alaska boolean NOT NULL
);

CREATE INDEX IF NOT EXISTS benthic_itis_reference_name_idx
  ON discrete.benthic_itis_reference (lower(scientific_name) text_pattern_ops);
CREATE INDEX IF NOT EXISTS benthic_itis_reference_parent_idx
  ON discrete.benthic_itis_reference (parent_tsn) WHERE parent_tsn IS NOT NULL;

CREATE TABLE IF NOT EXISTS discrete.benthic_itis_synonyms (
  synonym_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  accepted_tsn integer REFERENCES discrete.benthic_itis_reference (itis_tsn),
  PRIMARY KEY (synonym_tsn, accepted_tsn),
  CHECK (synonym_tsn <> accepted_tsn)
);

CREATE INDEX IF NOT EXISTS benthic_itis_synonyms_accepted_idx
  ON discrete.benthic_itis_synonyms (accepted_tsn);

COMMENT ON TABLE discrete.benthic_itis_reference IS
  'Searchable reference from the 2026-11-23 ITIS release. Includes all rows with a North America division, Canada jurisdiction, or Alaska jurisdiction tag, plus ancestors and synonym targets. Observation records link to the local benthic catalogue.';
COMMENT ON COLUMN discrete.benthic_itis_reference.itis_tsn IS
  'ITIS Taxonomic Serial Number for this scientific name. Where available, discrete.benthic_taxa.itis_tsn can be used to match a local taxon to this reference.';
COMMENT ON COLUMN discrete.benthic_itis_reference.scientific_name IS
  'Complete scientific name from ITIS, including nomenclatural indicators where supplied.';
COMMENT ON COLUMN discrete.benthic_itis_reference.kingdom IS
  'Kingdom recorded for this name in ITIS.';
COMMENT ON COLUMN discrete.benthic_itis_reference.taxon_rank IS
  'Taxonomic rank recorded in ITIS, using its rank labels.';
COMMENT ON COLUMN discrete.benthic_itis_reference.name_usage IS
  'Current standing of the scientific name in this ITIS release. Accepted and valid denote names in current use. Not accepted and invalid denote names placed in synonymy.';
COMMENT ON COLUMN discrete.benthic_itis_reference.parent_tsn IS
  'ITIS TSN of the immediate taxonomic parent, when supplied. Use benthic_itis_synonyms to find the currently accepted or valid name of a synonym.';
COMMENT ON COLUMN discrete.benthic_itis_reference.north_america IS
  'True when ITIS assigns the North America geographic division to this TSN. False indicates the tag was absent.';
COMMENT ON COLUMN discrete.benthic_itis_reference.canada IS
  'True when ITIS assigns the Canada jurisdiction to this TSN. False indicates the tag was absent.';
COMMENT ON COLUMN discrete.benthic_itis_reference.alaska IS
  'True when ITIS assigns the Alaska jurisdiction to this TSN. False indicates the tag was absent.';

COMMENT ON TABLE discrete.benthic_itis_synonyms IS
  'ITIS links from names in synonymy to their accepted or valid names. A synonym may have more than one target.';
COMMENT ON COLUMN discrete.benthic_itis_synonyms.synonym_tsn IS
  'ITIS TSN of the name placed in synonymy.';
COMMENT ON COLUMN discrete.benthic_itis_synonyms.accepted_tsn IS
  'ITIS TSN of an accepted or valid name linked to the synonym.';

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
    EXECUTE format(
      'GRANT SELECT ON discrete.benthic_itis_reference, discrete.benthic_itis_synonyms TO %I',
      reader_role
    );
  END LOOP;
END;
$benthic_itis_grants$;
