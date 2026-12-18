"""Write tidy SH council (Gemeindewahl seats) and Kreiswahl (votes) tables for 1986 and 1990.

Input: council_scans/sh_1986_1990_solved/solved_S86.json, solved_S90.json (output of code/26 with
council_scans/sh_1986_1990_corrections.csv applied) and printed.txt (Kreis totals typed from pp. 6-7
of each volume). Run from the staging folder root: python3 code/30_sh_1986_1990_tables.py
"""
import csv, json, collections

SRC = "council_scans/sh_1986_1990_solved"
PARTY = {"CDU": "cdu_csu", "SPD": "spd", "FDP": "fdp", "SSW": "ssw", "DKP": "dkp", "WG": "voter_groups",
         "EB": "independents", "NPD": "npd", "GRUENE": "gruene", "OEDP": "oedp", "REP": "rep", "ANDERE": "other"}
P = list(PARTY.values())
BASE = ["ags", "ags_name", "state", "state_name", "election_year", "election_type", "eligible_voters",
        "eligible_without_w", "eligible_with_w", "number_voters", "postal_voters", "valid_votes", "invalid_votes"]
COUN = BASE + P + ["seats_total", "seats_direct", "no_council"] + ["seats_" + p for p in P] + \
       ["seats_women_total", "seats_women_direct"] + ["seats_women_" + p for p in P] + ["flag_check"]
KREIS = BASE + P + ["flag_check"]
CITY = {"01", "02", "03", "04"}
rows_c, rows_k = [], []
for v, year in (("S86", 1986), ("S90", 1990)):
    for o in json.load(open(f"{SRC}/solved_{v}.json")):
        c = o["code"]; x = o["votes"]
        r = dict(ags="010" + c, ags_name=o["name"], state="01",
                 state_name="Schleswig-Holstein", election_year=year,
                 eligible_voters=x.get("elig"), eligible_without_w=x.get("elig_ohne"),
                 eligible_with_w=x.get("elig_mit"), number_voters=x.get("voters"), postal_voters=x.get("postal"),
                 valid_votes=x.get("valid"), invalid_votes=x.get("invalid"),
                 flag_check="; ".join(f for f in o["flags"] if f != "entered by hand") or None)
        for k, p in PARTY.items():
            if x.get(k): r[p] = x[k]
        city = c[:2] in CITY
        seat = dict(r, election_type="Gemeindewahl")
        if not city:  # votes printed for Kreis municipalities are Kreiswahl votes
            for f in BASE[6:] + P: seat.pop(f, None)
            rows_k.append(dict(r, election_type="Kreiswahl"))
        S, W = o.get("seats"), o.get("women")
        seat["no_council"] = S is None
        if S:
            seat["seats_total"], seat["seats_direct"] = S["total"]
            for k, z in S.items():
                if k != "total": seat["seats_" + PARTY[k]] = z[0]
        if W:
            seat["seats_women_total"], seat["seats_women_direct"] = W["total"]
            for k, z in W.items():
                if k != "total": seat["seats_women_" + PARTY[k]] = z[0]
        elif year == 1990 and S:
            seat["seats_women_total"] = 0
        rows_c.append(seat)

def check(rows, seats):
    keys = collections.Counter((r["ags"], r["election_year"]) for r in rows)
    assert max(keys.values()) == 1, "duplicate ags x year"
    for r in rows:
        if r.get("valid_votes") is not None:
            assert sum(r.get(p) or 0 for p in P) == r["valid_votes"], r["ags"]
            assert r["valid_votes"] + (r["invalid_votes"] or 0) == r["number_voters"], r["ags"]
            assert r["eligible_without_w"] + (r["eligible_with_w"] or 0) == r["eligible_voters"], r["ags"]
        if seats and r.get("seats_total") is not None:
            assert sum(r.get("seats_" + p) or 0 for p in P) == r["seats_total"], r["ags"]
check(rows_c, True); check(rows_k, False)

# Kreis sums against the printed totals
pr = collections.defaultdict(dict)
CC = ["eligible_voters", "eligible_without_w", "eligible_with_w", "number_voters", None, None, "postal_voters", "invalid_votes"]
for l in open(f"{SRC}/printed.txt"):
    q = l.split(); y = 1986 if q[0] == "S86" else 1990
    cols = CC if q[1] == "C" else ["valid_votes"] + [PARTY[k] for k in ({"S86": "CDU SPD GRUENE FDP SSW DKP OEDP WG EB", "S90": "SPD CDU FDP GRUENE SSW NPD REP DKP ANDERE WG"}[q[0]]).split()]
    for c, n in zip(cols, q[3:]):
        if c: pr[(y, q[2])][c] = int(n)
sums = collections.defaultdict(collections.Counter)
for r in rows_k + [r for r in rows_c if r["ags"][2:5] in ("001", "002", "003", "004")]:
    for c in set().union(*[set(d) for d in pr.values()]): sums[(r["election_year"], r["ags"][3:5])][c] += r.get(c) or 0
n = bad = 0
for k, d in sorted(pr.items()):
    for c, x in d.items():
        n += 1
        if sums[k][c] != x: bad += 1; print("differs from printed Kreis total:", k, c, "rows", sums[k][c], "printed", x)
print(f"Kreis totals: {n - bad} of {n} equal")

for f, rows, cols in (("tidy/sh_councils_1986_1990.csv", rows_c, COUN), ("tidy/sh_kreiswahl_1986_1990.csv", rows_k, KREIS)):
    rows.sort(key=lambda r: (r["election_year"], r["ags"]))
    with open(f, "w", newline="") as h:
        w = csv.DictWriter(h, cols, extrasaction="ignore"); w.writeheader(); w.writerows(rows)
    print(f, len(rows), "rows")
