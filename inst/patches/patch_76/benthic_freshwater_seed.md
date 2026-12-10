# Freshwater benthic catalogue seed

Patch 76 loads the original ITIS benthic seed and verified additions from
public Canadian and U.S. freshwater biomonitoring. It installs each selected
animal taxon and its ITIS ancestors in `discrete.benthic_taxa`. Existing local
taxon IDs, names and parent links are retained. An existing row with the same
name, parent and rank can receive its verified TSN when the TSN is blank.
The public datasets contribute 2,339 distinct verified taxa. Of these, 450
are in the original 1,250-entry seed. The patch adds 1,889 directly matched
taxa and 521 additional ancestors, for 3,660 catalogue entries in a fresh seed.
The patch also seeds 75,736 additional valid invertebrate TSNs from the ITIS
North America division, Canada jurisdiction, or Alaska jurisdiction, with
their missing ancestors. Two TSNs with colliding catalogue identities are
held in the lookup for review. The combined seed contains 79,396 taxa. It
provides identities for matching and includes terrestrial and marine taxa
reported in that ITIS extract.

## Inputs

- Environment and Climate Change Canada’s public benthic exports for major
  drainage areas 01 through 11, including the Yukon and Arctic drainages.
  The source contributes positive counts with `Valid/Valide = True`.
  Drainage 11 contained a header only in this download.
  [CABIN dataset and drainage files](https://app.geo.ca/en-ca/map-browser/record/13564ca4-e330-40a5-9521-bfb1be767147)
- U.S. EPA National Rivers and Streams Assessment 2013–14 benthic taxa list
  and National Lakes Assessment 2022 benthic taxa list. Entries flagged
  `NON_TARGET = Y` are excluded.
  [EPA National Aquatic Resource Surveys data](https://www.epa.gov/national-aquatic-resource-surveys/data-national-aquatic-resource-surveys)
- Official ITIS SQLite release dated 2026-11-23. The published MD5 for
  `itisSqlite.zip` is `9b79d765c093d7f877aa1bbe1160f63b`.
  [ITIS download](https://www.itis.gov/downloads/index.html)
- World Register of Marine Species records retrieved for habitat review.
  This holds out several reviewed marine groups and exact species matches
  with an explicit freshwater flag of zero and a marine or brackish flag.
  A missing freshwater flag alone is insufficient for exclusion.
  `benthic_freshwater_habitat_review.csv` records the TSNs, AphiaIDs and reasons
  for these decisions. [WoRMS service documentation](https://www.marinespecies.org/rest/)

The source files were retrieved on 2026-12-09. The two EPA list filenames are
`nrsa1314_benttaxa_02012019.csv` and `nla22_benthic_taxa.csv`. The 2023–24
river and stream file was returning HTTP 503 at the time of this extract.

## Matching and installation

The source name is compared with an exact ITIS scientific name or synonym,
using the supplied ITIS TSN and rank to check the result where available.
The matcher uses source lineage to resolve ambiguous names and checks the
phylum for name-only matches when the phylum can be verified. A supplied TSN
that conflicts with the source name, an unresolved label, or a split
identification that has no exact ITIS match stays in the audit file.

`benthic_freshwater_seed_matches.csv.gz` records the source assertions, original
names and ranks, match decisions, and accepted TSNs. `benthic_taxa_seed.csv.gz`
contains the verified names and parent lineages loaded by the patch. A documented
source identification supports including a taxon even when ITIS geography is blank.

## Import additional taxa

Use `AquaCache::previewACBenthicTaxa()` to show candidate identifications for
the mapped workbook TSN or name and rank. The preview retains the input row,
the submitted and accepted TSNs, the canonical names and ranks, the parent
names, and the existing local taxon IDs. Review ambiguous candidates and use
the chosen valid TSN on upload. Rows outside the database lookup can
proceed to live verification at import.

Use `AquaCache::addACBenthicTaxa()` on a patched database. A supplied TSN is
checked against the database lookup or live ITIS for TSNs outside
that lookup before catalogue rows are written.
A synonym with one valid target uses that target's TSN. Each returned result
includes the submitted TSN, the stored TSN, and the local `taxon_id`.
Supplied names and ranks are checked when present. Local groups can be entered
with a name, a controlled rank, and an optional existing parent ID.

```r
AquaCache::previewACBenthicTaxa(con, data.frame(taxon_name = "Ameletus", taxon_rank = "genus"))
AquaCache::addACBenthicTaxa(con, data.frame(itis_tsn = 100996L))
AquaCache::addACBenthicTaxa(con, data.frame(
  taxon_name = "Laboratory morphotype A",
  taxon_rank = "informal group"
))
```

Patch 76 loads the two bundled lookup files into
`discrete.benthic_itis_reference` (610,401 names) and
`discrete.benthic_itis_synonyms` (145,829 links).
The lookup follows worldwide ITIS Animalia lineages outside Vertebrata.
It includes linked synonyms even when ITIS supplies no parent for the
synonym, all their accepted targets, and the required parent lineages.
The local catalogue stores
the taxon IDs used by observations. PostgreSQL enforces unique, positive
catalogue TSNs when supplied, and a refresh of the lookup preserves local
taxa and their observation links.

A workbook upload can follow the discrete water quality flow. Map the
source columns and review the taxon and sample matches before writing.
Record the chosen local `taxon_id` on each count, preserve the original lab
label and code, and link the original workbook using the sample document
and import-run workflow.

## Check for a new ITIS release

`AquaCache::syncACBenthicITIS(con, refresh = FALSE)` returns cached status
from one database query when a successful check is less than seven days old.
It is suitable for a module-load status check. When a check is due, a
maintenance connection can fetch the small published ITIS checksum file.
A reader connection returns `maintenance_connection_required` when a due
check needs to be delegated.

Use `AquaCache::syncACBenthicITIS(con)` on a maintenance connection to detect
and install a changed release. The function verifies the published checksum
before extracting the worldwide lookup from the SQLite archive. A database lock
prevents concurrent syncs, and the active release changes in one transaction.
Failed upstream checks retry after one day and failed refreshes after one hour.

`information.version_info` records the installed release date, checksum,
and lookup scope, plus the last available checksum. The scope distinguishes
an older regional installation from the worldwide lookup for the same
ITIS release. `information.internal_status` records ITIS
check attempts, successful checks, refresh attempts, and successful syncs.
The [ITIS downloads page](https://www.itis.gov/downloads/index.html) publishes
the archive and checksum file.

## Rebuild the bundled seed

Download the 11 CABIN benthic CSVs and the two EPA lists into one folder and
unpack the specified ITIS release. Rebuild the local catalogue seed from
this directory.

```text
python -B build_benthic_freshwater_seed.py path/to/ITIS.sqlite path/to/source-files --habitat-review benthic_freshwater_habitat_review.csv
python -B build_benthic_itis_import.py path/to/ITIS.sqlite
```

Rebuild the worldwide lookup from the AquaCache repository root using the
same extractor as the release synchronizer.

```r
pkgload::load_all(".", quiet = TRUE)
release <- AquaCache:::read_benthic_itis_archive(
  "path/to/itisSqlite.zip", "9b79d765c093d7f877aa1bbe1160f63b"
)
directory <- file.path("inst", "patches", "patch_76")
data.table::fwrite(release$names, file.path(directory, "benthic_itis_names.csv.gz"),
  compress = "gzip", encoding = "UTF-8")
data.table::fwrite(release$synonyms, file.path(directory, "benthic_itis_synonyms.csv.gz"),
  compress = "gzip")
```

SHA-256 values for the CABIN and EPA inputs used for this build are listed below.

```text
0e36ccd77e47dce11089f0d73873aab8ebac8eb51183c5820f1e4c9186f8f974 cabin_benthic_data_mda01_1987-present.csv
cd053b435855e89d0f2d533fafa47868c2837c420d68ecc7e0e0e0b77096db51 cabin_benthic_data_mda02_1987-present.csv
b24e2b9d19707e2234578a4e6bda3633343eb6314cc140639bc4c928a40bc531 cabin_benthic_data_mda03_1987-present.csv
6c161001f9b1ced01da9a86e9a1fb7ed5c4dd21429b6fa030a5ed1fc167ff281 cabin_benthic_data_mda04_1987-present.csv
76d97f1b9be02425b2613d38695c9eb45152b5ac4b6c0ed38cb0087d418bf213 cabin_benthic_data_mda05_1987-present.csv
cff3d19def0fae64231318102bb56bd7cc13823f005846b74e032e0e1c9c6c4e cabin_benthic_data_mda06_1987-present.csv
4006f81d5523ead8c35fee818335bcd53c2ab5eef3a73c61c99b2a684dddd749 cabin_benthic_data_mda07_1987-present.csv
ac0130bc5d6039af69fb364cd2dff6d465578bce1d156b3d8d985abdb8dda0d9 cabin_benthic_data_mda08_1987-present.csv
7216645d27e181701e8fa1247c4f20e64754bf246a16797708135c451531d446 cabin_benthic_data_mda09_1987-present.csv
e9c8879b6cbb7b41b2ef9120303d590f87031b0fb86d569326a9c11be4b77cbe cabin_benthic_data_mda10_1987-present.csv
17cb428a221400580f6e4316b19cc13c3e1841d3fee62cacbe5b9f08b5d9c98d cabin_benthic_data_mda11_1987-present.csv
5fea5552127603d26686f9d2e2ee3276a52c21d51b3d5c27cbe3ece53ba79b6d nla22_benthic_taxa.csv
4b0a45b6088326c98dd06ac4ccda272b656e686a81f66b7d0f6aa451ddfd1957 nrsa1314_benttaxa_02012019.csv
```
