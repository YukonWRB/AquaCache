-- Earlier patch 76 drafts installed a local mirror for ITIS names and synonyms.
-- Retain local taxon IDs and the TSNs already stored on those rows.
ALTER TABLE discrete.benthic_taxa DROP CONSTRAINT IF EXISTS benthic_taxa_itis_tsn_fkey;
DROP VIEW IF EXISTS discrete.benthic_itis_name_candidates;
DROP TABLE IF EXISTS discrete.benthic_itis_synonyms;
DROP TABLE IF EXISTS discrete.benthic_itis_reference;
