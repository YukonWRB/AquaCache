"""Extract the patch 76 reference from an official unpacked ITIS.sqlite file."""

import argparse
import csv
import gzip
import io
import sqlite3
from contextlib import closing
from pathlib import Path


def write_csv(path, cursor):
    with path.open("wb") as destination:
        with gzip.GzipFile(filename="", fileobj=destination, mode="wb", mtime=0) as compressed:
            with io.TextIOWrapper(compressed, encoding="utf-8", newline="") as stream:
                writer = csv.writer(stream, lineterminator="\n")
                writer.writerow(column[0] for column in cursor.description)
                writer.writerows(cursor)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sqlite", type=Path, help="Path to the official ITIS.sqlite file")
    parser.add_argument("--output", type=Path, default=Path(__file__).resolve().parent)
    args = parser.parse_args()
    source = args.sqlite.resolve().as_uri() + "?mode=ro"

    with closing(sqlite3.connect(source, uri=True)) as db:
        db.executescript("""
            CREATE TEMP TABLE regional AS
            SELECT tsn, max(north_america) AS north_america, max(canada) AS canada,
              max(alaska) AS alaska
            FROM (
                SELECT tsn, 1 AS north_america, 0 AS canada, 0 AS alaska
                FROM geographic_div WHERE geographic_value = 'North America'
                UNION ALL
                SELECT tsn, 0, jurisdiction_value = 'Canada', jurisdiction_value = 'Alaska'
                FROM jurisdiction WHERE jurisdiction_value IN ('Canada', 'Alaska')
            )
            GROUP BY tsn;
            CREATE UNIQUE INDEX regional_tsn ON regional (tsn);

            -- Include untagged parents and synonym targets needed to resolve names.
            CREATE TEMP TABLE selected AS
            WITH RECURSIVE reference(tsn) AS (
                SELECT tsn FROM regional
                UNION
                SELECT units.parent_tsn FROM reference JOIN taxonomic_units units USING (tsn)
                WHERE units.parent_tsn > 0
                UNION
                SELECT synonym.tsn_accepted FROM reference JOIN synonym_links synonym USING (tsn)
            )
            SELECT tsn FROM reference;
        """)
        regional_count, reference_count, missing = db.execute("""
            SELECT (SELECT count(*) FROM regional), count(*), count(*) - count(units.tsn)
            FROM selected LEFT JOIN taxonomic_units units USING (tsn)
        """).fetchone()
        if regional_count == 0 or missing != 0:
            raise ValueError(f"Invalid extract: {regional_count} regional names, {missing} missing TSNs")

        write_csv(args.output / "benthic_itis_reference.csv.gz", db.execute("""
            SELECT units.tsn AS itis_tsn, trim(units.complete_name) AS scientific_name,
              trim(kingdom.kingdom_name) AS kingdom, trim(rank.rank_name) AS taxon_rank,
              units.name_usage, nullif(units.parent_tsn, 0) AS parent_tsn,
              coalesce(regional.north_america, 0) AS north_america,
              coalesce(regional.canada, 0) AS canada, coalesce(regional.alaska, 0) AS alaska
            FROM selected JOIN taxonomic_units units USING (tsn)
            JOIN kingdoms kingdom ON kingdom.kingdom_id = units.kingdom_id
            JOIN taxon_unit_types rank ON rank.kingdom_id = units.kingdom_id AND rank.rank_id = units.rank_id
            LEFT JOIN regional USING (tsn)
            ORDER BY units.tsn
        """))
        write_csv(args.output / "benthic_itis_synonyms.csv.gz", db.execute("""
            SELECT synonym.tsn AS synonym_tsn, synonym.tsn_accepted AS accepted_tsn
            FROM selected JOIN synonym_links synonym USING (tsn)
            ORDER BY synonym.tsn, synonym.tsn_accepted
        """))
        print(f"{regional_count:,} regional names, {reference_count:,} including reference links")


if __name__ == "__main__":
    main()
