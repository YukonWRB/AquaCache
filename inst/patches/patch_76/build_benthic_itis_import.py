"""Build the regional invertebrate seed for the working benthic catalogue."""

import argparse
import csv
import gzip
import sqlite3
from collections import defaultdict
from contextlib import closing
from pathlib import Path

from build_benthic_freshwater_seed import write_csv


def read_tsns(path, columns):
    with gzip.open(path, "rt", encoding="utf-8", newline="") as source:
        return {int(row[column]) for row in csv.DictReader(source) for column in columns if row[column]}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sqlite", type=Path, help="Official unpacked ITIS SQLite database")
    parser.add_argument("--output", type=Path, default=Path(__file__).resolve().parent)
    args = parser.parse_args()
    bundled = Path(__file__).resolve().parent
    freshwater = read_tsns(bundled / "benthic_taxa_seed.csv.gz", ("itis_tsn",))

    with closing(sqlite3.connect(args.sqlite.resolve().as_uri() + "?mode=ro", uri=True)) as db:
        db.executescript("""
            CREATE TEMP TABLE regional AS
            SELECT tsn FROM geographic_div WHERE geographic_value = 'North America'
            UNION
            SELECT tsn FROM jurisdiction WHERE jurisdiction_value IN ('Canada', 'Alaska');
            CREATE UNIQUE INDEX regional_tsn ON regional (tsn);
            CREATE TEMP TABLE previous (tsn integer PRIMARY KEY);
        """)
        db.executemany("INSERT INTO previous VALUES (?)", ((tsn,) for tsn in sorted(freshwater)))
        db.executescript("""
            CREATE TEMP TABLE included AS
            WITH RECURSIVE names(tsn) AS (
                SELECT tsn FROM regional
                UNION
                SELECT tsn FROM previous
                UNION
                SELECT t.parent_tsn FROM names JOIN taxonomic_units t USING (tsn) WHERE t.parent_tsn > 0
            )
            SELECT tsn FROM names;
            CREATE UNIQUE INDEX included_tsn ON included (tsn);
        """)
        for tsn, in db.execute("""
            SELECT included.tsn FROM included LEFT JOIN taxonomic_units t USING (tsn)
            WHERE t.tsn IS NULL LIMIT 1
        """):
            raise ValueError(f"ITIS snapshot lacks required TSN {tsn}")

        # Classify the included animal names from the official parent tree.
        records = list(db.execute("""
            SELECT t.tsn, nullif(t.parent_tsn, 0), trim(t.complete_name),
                   trim(r.rank_name), t.name_usage, regional.tsn IS NOT NULL
            FROM included JOIN taxonomic_units t USING (tsn)
            JOIN taxon_unit_types r ON r.kingdom_id = t.kingdom_id AND r.rank_id = t.rank_id
            LEFT JOIN regional USING (tsn)
            ORDER BY t.tsn
        """))

    by_tsn = {row[0]: row for row in records}
    children = defaultdict(list)
    for tsn, parent, *_ in records:
        children[parent].append(tsn)
    animal_root, = (row[0] for row in records if row[2] == "Animalia" and row[3] == "Kingdom")
    pending = [animal_root]
    invertebrates = set()
    while pending:
        tsn = pending.pop()
        record = by_tsn[tsn]
        if record[2] == "Vertebrata" or record[4] != "valid":
            continue
        invertebrates.add(tsn)
        pending.extend(children[tsn])

    seed = set(freshwater)
    for tsn in invertebrates:
        if by_tsn[tsn][-1]:
            while tsn is not None and tsn not in seed:
                seed.add(tsn)
                tsn = by_tsn[tsn][1]
    assert freshwater <= invertebrates
    identities = defaultdict(list)
    for tsn in seed:
        _, parent, name, rank, *_ = by_tsn[tsn]
        identities[(parent, name, rank.lower())].append(tsn)
    withheld = set()
    for duplicates in identities.values():
        if len(duplicates) > 1:
            withheld.update(tsn for tsn in duplicates if tsn not in freshwater)
    pending = list(withheld)
    while pending:
        tsn = pending.pop()
        for child in children[tsn]:
            if child in seed and child not in withheld:
                withheld.add(child)
                pending.append(child)
    if freshwater & withheld:
        raise ValueError("Regional name conflict would withhold an existing freshwater seed")
    seed.difference_update(withheld)

    write_csv(args.output / "benthic_regional_taxa_seed.csv.gz",
              ((tsn, parent, name, rank.lower()) for tsn, parent, name, rank, *_ in records
               if tsn in seed and tsn not in freshwater),
              ("itis_tsn", "parent_tsn", "taxon_name", "taxon_rank"))
    print(f"Seed {len(seed - freshwater):,} additional taxa. Withheld {len(withheld):,} structural conflicts.")


if __name__ == "__main__":
    main()
