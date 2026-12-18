"""Compare the sum of the Schleswig-Holstein municipalities with the Kreis totals printed at the front of the volumes
(tables 1.2 / 1.12 votes, 2.11 seats; typed in by hand: council_scans/sh_kreis_totals_printed.csv). Usage: python3 code/15_check_sh_kreis_totals.py"""
import collections, csv, os
B = os.path.dirname(os.path.dirname(os.path.abspath(__file__))) + "/"; S = collections.Counter()
for fn in ("sh_councils_1974_1982", "sh_kreiswahl_1974_1982"):
    for r in csv.DictReader(open(B + f"tidy/{fn}.csv")):
        for c, v in r.items():
            city = r["ags"].startswith("0100"); k = r["ags"][2:5] if city else r["ags"][3:5]
            if v.isdigit() and (c.startswith("seats") or city or "kreiswahl" in fn): S[r["election_year"], k, c] += int(v)
n = bad = 0
for r in csv.DictReader(open(B + "council_scans/sh_kreis_totals_printed.csv")):
    n += 1; s = S[r["year"], r["kreis"], r["column"]]
    if s != int(r["printed_total"]): bad += 1; print(r["year"], r["kreis"], r["column"], "sum", s, "printed", r["printed_total"], "difference", s - int(r["printed_total"]))
print(n - bad, "of", n, "totals equal")
