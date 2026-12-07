"""Shared schema and helpers for the council-size (seats_total) parsers.

The parsers in this folder are run by
code/municipality_elections/00_council_seats_total.py. Each one reads raw
files only and writes one CSV per Land into OUT_DIR (a temporary work folder,
not the repo); the driver then picks one value per Gemeinde-election.

One row = one council election in one Gemeinde as printed by ONE source file.
Where two files give the same election, each gives its own row; source_kind
tells them apart.

Columns
- state            2-digit Land code ("09")
- ags              8-digit AGS of the election year, character
- ags_name         Gemeinde name as printed
- election_year    int
- election_date    "YYYY-MM-DD" where the source prints it, else ""
- seats_total      council seats of that election, excluding the mayor
                   (incl. overhang/balancing seats where the Land has them)
- seats_statutory  legal number to be elected, where the source prints it
                   separately ("Zu Wählende"); else ""
- seats_list_sum   sum of the seats of all lists, where the source has the
                   full breakdown; else ""
- majority_vote    "1" Mehrheitswahl, "0" list election, "" unknown
- source_kind      "gerda_raw" (a file in GERDA's raw folders) or
                   "contributed" (the November 2026 contributed collection)
- source_file      path relative to CONTRIB (contributed) or to the repo root
- source_locator   sheet / table / page
- note             free text
"""
import csv
import os
import tempfile

REPO = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", ".."))
CONTRIB = os.path.join(REPO, "data", "municipal_elections", "raw",
                       "contributed_council_seats_2026-11", "Gemeinderatssitze")
OUT_DIR = os.environ.get("GERDA_SEATS_WORKDIR",
                         os.path.join(tempfile.gettempdir(), "gerda_council_seats"))

COLS = ["state", "ags", "ags_name", "election_year", "election_date", "seats_total",
        "seats_statutory", "seats_list_sum", "majority_vote", "source_kind",
        "source_file", "source_locator", "note"]


def pad_ags(x, width=8):
    s = str(x).strip()
    if s.endswith(".0"):
        s = s[:-2]
    return s.zfill(width)


def write_rows(rows, name):
    os.makedirs(OUT_DIR, exist_ok=True)
    path = os.path.join(OUT_DIR, f"{name}.csv")
    with open(path, "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=COLS)
        w.writeheader()
        for r in rows:
            missing = set(COLS) - set(r)
            extra = set(r) - set(COLS)
            if missing or extra:
                raise ValueError(f"bad row keys: missing={missing} extra={extra}: {r}")
            w.writerow({k: ("" if r[k] is None else r[k]) for k in COLS})
    print(f"wrote {len(rows)} rows -> {path}")
    return path
