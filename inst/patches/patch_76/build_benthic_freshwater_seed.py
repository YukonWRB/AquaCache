"""Match the public CABIN and EPA benthic names to an official ITIS SQLite release."""

import argparse
import csv
import gzip
import io
import sqlite3
from collections import Counter, defaultdict
from contextlib import closing
from pathlib import Path

EPA_LISTS = {
    "nrsa1314_benttaxa_02012019.csv": "EPA NRSA 2013-14",
    "nla22_benthic_taxa.csv": "EPA NLA 2022",
}
CABIN_RANKS = ("phylum", "class", "order", "family", "genus", "species")
EPA_RANKS = ("phylum", "class", "order", "family", "subfamily", "tribe", "genus")
CURRENT_USAGE = {"valid", "accepted"}


def normalize(name):
    return " ".join(name.casefold().split()) if name else ""


def write_csv(path, rows, columns):
    with path.open("wb") as destination:
        with gzip.GzipFile(filename="", fileobj=destination, mode="wb", mtime=0) as compressed:
            with io.TextIOWrapper(compressed, encoding="utf-8", newline="") as stream:
                writer = csv.writer(stream, lineterminator="\n")
                writer.writerow(columns)
                writer.writerows(rows)


def ancestors(records, tsn):
    lineage = set()
    while tsn is not None:
        if tsn in lineage:
            raise ValueError(f"Cyclic ITIS parent lineage at TSN {tsn}")
        if tsn not in records:
            raise ValueError(f"ITIS parent lineage is missing TSN {tsn}")
        lineage.add(tsn)
        tsn = records[tsn][3]
    return lineage


def read_evidence(directory):
    """Return unique taxon assertions with the source files that contain them."""
    evidence = defaultdict(set)
    excluded = Counter()
    for drainage in range(1, 12):
        filename = f"cabin_benthic_data_mda{drainage:02d}_1987-present.csv"
        with (directory / filename).open(encoding="utf-16", newline="") as stream:
            reader = csv.DictReader(stream)
            fields = {field.split("/")[0].lower(): field for field in reader.fieldnames}
            for row in reader:
                if float(row[fields["count"]] or 0) <= 0:
                    continue
                lineage = tuple(
                    (rank, row[fields[rank]].strip()) for rank in CABIN_RANKS
                    if row[fields[rank]].strip()
                )
                if not lineage:
                    continue
                rank, name = lineage[-1]
                tsn = row[fields["itis_tsn"]].strip()
                assertion = ("CABIN", name, rank, tsn, lineage[:-1])
                if normalize(row[fields["valid"]]) == "true":
                    evidence[assertion].add(f"MDA{drainage:02d}")
                else:
                    excluded[(assertion, "CABIN unverified flag")] += 1

    for filename, program in EPA_LISTS.items():
        with (directory / filename).open(encoding="utf-8-sig", newline="") as stream:
            for row in csv.DictReader(stream):
                name = row["TARGET_TAXON"].strip()
                if not name:
                    continue
                lineage = tuple(
                    (rank, row[rank.upper()].strip()) for rank in EPA_RANKS
                    if row[rank.upper()].strip()
                )
                rank = next((rank for rank, label in reversed(lineage) if normalize(label) == normalize(name)), "")
                if rank:
                    lineage = lineage[:next(i for i, item in enumerate(lineage) if item[0] == rank)]
                assertion = (program, name, rank, row["ITISTSN"].strip(), lineage)
                if normalize(row["NON_TARGET"]) == "y":
                    excluded[(assertion, "EPA non-target flag")] += 1
                else:
                    evidence[assertion].add(filename)
    return evidence, excluded


def read_itis(archive, evidence, original_seed):
    """Fetch evidence names, supplied TSNs, accepted targets and ancestors."""
    names = {normalize(name) for _, name, _, _, _ in evidence}
    names.update(normalize(label) for *_, lineage in evidence for _, label in lineage)
    tsns = original_seed | {int(tsn) for _, _, _, tsn, _ in evidence if tsn.isdigit() and int(tsn) > 0}
    with closing(sqlite3.connect(archive.resolve().as_uri() + "?mode=ro", uri=True)) as db:
        db.create_function("normalize", 1, normalize, deterministic=True)
        db.executescript("""
            CREATE TEMP TABLE evidence_names (name text PRIMARY KEY);
            CREATE TEMP TABLE evidence_tsns (tsn integer PRIMARY KEY);
        """)
        db.executemany("INSERT INTO evidence_names VALUES (?)", ((name,) for name in sorted(names)))
        db.executemany("INSERT INTO evidence_tsns VALUES (?)", ((tsn,) for tsn in sorted(tsns)))
        db.execute("""
            CREATE TEMP TABLE selected AS
            WITH RECURSIVE relevant(tsn) AS (
                SELECT tsn FROM evidence_tsns
                UNION
                SELECT units.tsn FROM taxonomic_units units
                JOIN evidence_names evidence ON evidence.name = normalize(units.complete_name)
                WHERE units.kingdom_id = 5 AND units.complete_name IS NOT NULL
                UNION
                SELECT units.parent_tsn FROM relevant JOIN taxonomic_units units USING (tsn)
                WHERE units.parent_tsn > 0
                UNION
                SELECT link.tsn_accepted FROM relevant JOIN synonym_links link USING (tsn)
            )
            SELECT tsn FROM relevant;
        """)
        records = {
            tsn: (name, rank.lower(), usage, parent)
            for tsn, name, rank, usage, parent in db.execute("""
                SELECT units.tsn, trim(units.complete_name), trim(rank.rank_name),
                       units.name_usage, nullif(units.parent_tsn, 0)
                FROM selected JOIN taxonomic_units units USING (tsn)
                JOIN taxon_unit_types rank ON rank.kingdom_id = units.kingdom_id AND rank.rank_id = units.rank_id
                WHERE units.kingdom_id = 5
            """)
        }
        synonyms = defaultdict(set)
        for alias, target in db.execute("""
            SELECT synonym.tsn, synonym.tsn_accepted
            FROM selected JOIN synonym_links synonym USING (tsn)
        """):
            if target in records and records[target][2] in CURRENT_USAGE:
                synonyms[alias].add(target)
    return records, synonyms


def resolve(evidence, records, synonyms):
    by_name = defaultdict(set)
    for tsn, (name, _, _, _) in records.items():
        by_name[normalize(name)].add(tsn)

    def accepted(tsn):
        if tsn in records and records[tsn][2] in CURRENT_USAGE:
            return {tsn}
        return synonyms.get(tsn, set())

    for assertion in sorted(evidence):
        program, name, rank, reported_tsn, context = assertion
        lookup = by_name.get(normalize(name), set())
        candidates = {target for source in lookup for target in accepted(source)}
        if reported_tsn not in ("", "0"):
            supplied = accepted(int(reported_tsn)) if reported_tsn.isdigit() else set()
            candidates &= supplied
            if not candidates:
                yield assertion, None, None, "supplied ITIS TSN could not be verified"
                continue
        if rank:
            candidates = {target for target in candidates if records[target][1] == rank}

        # Resolve homonyms using source lineage where possible. A confirmed
        # explicit TSN can still carry an older higher-rank classification.
        for parent_rank, parent_name in context:
            if len(candidates) != 1 or reported_tsn in ("", "0") and parent_rank == "phylum":
                named_parents = {
                    target for source in by_name.get(normalize(parent_name), set())
                    for target in accepted(source)
                }
                if named_parents:
                    candidates = {target for target in candidates if ancestors(records, target) & named_parents}

        if len(candidates) != 1:
            yield assertion, None, None, "no verified exact match" if not candidates else "ambiguous name"
            continue
        target = next(iter(candidates))
        if any(normalize(records[tsn][0]) == "vertebrata" for tsn in ancestors(records, target)):
            yield assertion, None, None, "vertebrate"
            continue
        matching = sorted(source for source in lookup if target in accepted(source))
        # Prefer the recorded TSN when it names the match directly.
        preferred = int(reported_tsn) if reported_tsn.isdigit() else None
        matched_name = preferred if preferred in matching else target if target in matching else matching[0]
        method = "exact name" if matched_name == target else "ITIS synonym"
        yield assertion, matched_name, target, method


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sqlite", type=Path, help="Official unpacked ITIS.sqlite archive")
    parser.add_argument("source_files", type=Path, help="Original CABIN drainage and EPA CSV files")
    parser.add_argument("--output", type=Path, default=Path(__file__).resolve().parent)
    parser.add_argument("--habitat-review", type=Path,
                        help="CSV of matched TSNs held for marine or brackish habitat review")
    args = parser.parse_args()
    original_seed = Path(__file__).resolve().with_name("benthic_itis_seed_tsns.txt")
    original = {
        int(tsn) for line in original_seed.read_text(encoding="utf-8").splitlines()
        for tsn in line.partition("#")[0].split()
    }
    evidence, excluded = read_evidence(args.source_files)
    records, synonyms = read_itis(args.sqlite, evidence, original)
    outcomes = Counter()
    matched = set()
    out = []
    habitat_review = set()
    if args.habitat_review is not None:
        with args.habitat_review.open(encoding="utf-8", newline="") as stream:
            habitat_review = {int(row["itis_tsn"]) for row in csv.DictReader(stream)}
    for assertion, synonym, target, method in resolve(evidence, records, synonyms):
        program, name, rank, tsn, context = assertion
        if target in habitat_review:
            target = None
            method = "marine or brackish habitat, freshwater unconfirmed"
        outcomes[(program, method)] += 1
        if target is not None:
            matched.add(target)
        out.append((program, "|".join(sorted(evidence[assertion])), name, rank, tsn,
                    "|".join(f"{rank}={label}" for rank, label in context),
                    synonym, target, method))
    for (assertion, reason), _ in sorted(excluded.items()):
        program, name, rank, tsn, context = assertion
        outcomes[(program, reason)] += 1
        out.append((program, "", name, rank, tsn, "|".join(f"{rank}={label}" for rank, label in context),
                    None, None, reason))

    columns = ("source", "source_files", "reported_name", "reported_rank", "reported_tsn",
               "reported_lineage", "matched_name_tsn", "itis_tsn", "outcome")
    write_csv(args.output / "benthic_freshwater_seed_matches.csv.gz", out, columns)
    seeded = {tsn for root in original | matched for tsn in ancestors(records, root)}
    rows = []
    for tsn in sorted(seeded):
        name, rank, usage, parent_tsn = records[tsn]
        if usage != "valid":
            raise ValueError(f"ITIS TSN {tsn} is not a valid animal name")
        rows.append((tsn, parent_tsn, name, rank))
    write_csv(args.output / "benthic_taxa_seed.csv.gz", rows, ("itis_tsn", "parent_tsn", "taxon_name", "taxon_rank"))
    for (program, method), count in sorted(outcomes.items()):
        print(f"{program}: {method}: {count:,}")
    print(f"{len(matched):,} distinct accepted ITIS TSNs")
    print(f"{len(rows):,} catalogue entries including ancestor taxa")


if __name__ == "__main__":
    main()
