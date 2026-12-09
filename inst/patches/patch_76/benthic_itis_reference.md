# Regional ITIS reference

Patch 76 installs a fixed seed from the [ITIS SQLite release](https://www.itis.gov/downloads/index.html)
dated 2026-11-23. The published MD5 of `itisSqlite.zip` is `9b79d765c093d7f877aa1bbe1160f63b`.
ITIS publishes its data in the [public domain](https://www.itis.gov/privacy.html).

`discrete.benthic_itis_reference` includes 110,209 names tagged with the ITIS
North America geographic division, Canada jurisdiction, or Alaska jurisdiction.
An additional 21,854 names complete the parent lineages and supply accepted or
valid names for synonyms. The three flags record the exact tags attached to
each TSN in the snapshot. An absent tag leaves geographic presence unknown.
`discrete.benthic_itis_synonyms` holds 11,170 links between synonym and accepted
or valid TSNs. Both tables are shipped as compressed CSV files so the patch
can run offline. Sample counts continue to reference the local `discrete.benthic_taxa`
catalogue. Its optional `itis_tsn` can be used to look up a local taxon in the
reference.

To reproduce this extract, unpack the matching ITIS archive and run
`python inst/patches/patch_76/build_benthic_itis_reference.py path/to/ITIS.sqlite` from the
AquaCache checkout.
