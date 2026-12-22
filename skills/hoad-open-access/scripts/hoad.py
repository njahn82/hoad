#!/usr/bin/env python3
"""Run a query on the article table of the Hybrid Open Access Dashboard (HOAD).

    python3 hoad.py "SELECT publisher, count(*) AS articles FROM articles WHERE year = 2025 GROUP BY publisher"
    python3 hoad.py --csv articles.csv "SELECT ..."   write the whole result to a file
    python3 hoad.py --link "SELECT ..."               only print the link to the Data viewer
    python3 hoad.py - < query.sql                     read the query from standard input

The data: --data or HOAD_DATA, a folder or web address with articles-2025.parquet and so
on. Without them the script looks for site/figures/viewer in this folder and above it.
Needs DuckDB, as a Python package (pip install duckdb) or as a command line tool.
"""
import argparse
import csv
import io
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path
from urllib.parse import urlencode

# Address of the dashboard, e.g. "https://example.org/hoad". Empty until it is published
SITE = os.environ.get("HOAD_SITE", "")
SETUP = Path(__file__).with_name("setup.sql")


def stop(message):
    sys.exit(f"hoad.py: {message}")


def find_data(given):
    data = given or os.environ.get("HOAD_DATA")
    if not data:
        here = Path.cwd()
        found = [p / "site/figures/viewer" for p in (here, *here.parents) if (p / "site/figures/viewer/institutions.parquet").is_file()]
        if not found and SITE:
            return f"{SITE.rstrip('/')}/figures/viewer"
        if not found:
            stop("no data found. Give the folder or address of the Parquet files with --data or HOAD_DATA.")
        data = found[0]
    data = str(data).rstrip("/")
    if not re.match(r"https?://", data):
        if not (Path(data) / "institutions.parquet").is_file():
            stop(f"{data} has no institutions.parquet. It should be the folder with the files of the Data viewer.")
        data = str(Path(data).resolve())
    return data


def run(setup, sql):
    """Column names and rows of the result, as text. An empty value is None."""
    try:
        import duckdb
    except ImportError:
        duckdb = None
    if duckdb:
        try:
            con = duckdb.connect()
            con.execute(setup)
            result = con.execute(sql)
            if result.description is None:
                return [], []
            return [c[0] for c in result.description], [[None if v is None else str(v) for v in row] for row in result.fetchall()]
        except duckdb.Error as error:
            stop(f"the query did not run. {error}")
    tool = shutil.which("duckdb")
    if not tool:
        stop("DuckDB is missing. Install it with: pip install duckdb")
    # AI_AGENT makes newer versions add remarks to the output
    env = {k: v for k, v in os.environ.items() if k != "AI_AGENT"}
    missing = "\x01"
    done = subprocess.run([tool, "-no-init", "-bail", "-csv", "-nullvalue", missing], input=f"{setup}\n{sql};\n", capture_output=True, text=True, env=env)
    if done.returncode or (done.stderr.strip() and not done.stdout):
        stop(f"the query did not run. {done.stderr.strip()}")
    rows = list(csv.reader(io.StringIO(done.stdout)))
    return (rows[0], [[None if v == missing else v for v in row] for row in rows[1:]]) if rows else ([], [])


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("sql", help="the query, or - for standard input")
    parser.add_argument("--data", help="folder or address of the Parquet files")
    parser.add_argument("--rows", type=int, default=50, help="rows to print (default: 50)")
    parser.add_argument("--csv", metavar="FILE", help="write the whole result to this file")
    parser.add_argument("--link", action="store_true", help="only print the link to the Data viewer")
    args = parser.parse_args()
    sql = (sys.stdin.read() if args.sql == "-" else args.sql).strip().rstrip(";").strip()
    if not sql:
        stop("the query is empty.")

    # the form of the Data viewer reads the query from the address
    link = (SITE.rstrip("/") if SITE else "[address of the dashboard]") + "/data/#" + urlencode({"sql": sql})
    if args.link:
        print(link)
        return
    setup = SETUP.read_text(encoding="utf-8")
    columns, rows = run(setup.replace("{data}", find_data(args.data).replace("'", "''")), sql)
    if args.csv:
        with open(args.csv, "w", newline="", encoding="utf-8") as file:
            writer = csv.writer(file)
            writer.writerow(columns)
            writer.writerows([["" if v is None else v for v in row] for row in rows])
    if columns:
        cell = lambda v: "" if v is None else v.replace("|", "\\|").replace("\n", " ")
        print("| " + " | ".join(map(cell, columns)) + " |\n|" + "---|" * len(columns))
        for row in rows[: args.rows]:
            print("| " + " | ".join(map(cell, row)) + " |")
    print(f"\n{len(rows):,} rows" + (f", {args.rows} shown" if len(rows) > args.rows else "") + (f", all in {args.csv}" if args.csv else ""))
    print(setup.splitlines()[0].removeprefix("-- "))
    print(f"Data viewer: {link}")


if __name__ == "__main__":
    main()
