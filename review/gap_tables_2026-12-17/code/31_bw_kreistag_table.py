"""Write tidy/bw_kreistag_1984.csv from the solved BW Kreistag readings (code/29).
One row per Wahlkreis, Landkreis, Region, Regierungsbezirk and the Land. Wahlkreise are named after their
main municipality; that name is matched to the 1990 municipality list within the Landkreis.
Usage (from the staging folder root): python3 code/31_bw_kreistag_table.py council_scans/bw_kreistag_1984_solved.json"""
import csv, json, sys, re, collections
from rapidfuzz import process, fuzz

S = json.load(open(sys.argv[1]))
names = collections.defaultdict(dict)
for r in csv.DictReader(open("council_scans/names_1990.csv")):
    if r["ags"].startswith("08"): names[r["ags"][2:5]][r["ags"]] = r["ags_name"].split(",")[0]
PARTY = {"CDU": "cdu_csu", "SPD": "spd", "FDP": "fdp", "GRUENE": "gruene", "ANDERE": "other", "GEM": "joint_lists", "WG": "voter_groups"}
LEVEL = {6: "wahlkreis", 3: "landkreis", 2: "region", 1: "regierungsbezirk"}
def clean(s):
    s = re.sub(r"\b(Proz|PIOZ|PrOz|Ptoz|PrOX|Abs)\S*", "", s)
    return re.sub(r"[^A-Za-zÄÖÜäöüß .\-]", " ", s).strip()
HR = list(csv.DictReader(open("council_scans/bw_kreistag_1984_names.csv")))
HAND = {r["row_id"]: r["wahlkreis_name"] for r in HR}; SEAT = {r["row_id"]: r["seat"] for r in HR if r["seat"]}
AREA = re.compile(r"Land\b|L\. |-L\.|tal\b|Alb\b|land\b|wald\b|grund\b|Ries\b|^Neckar$|^Eschach$|/|, |Klettgau|Kust|Leintal|Waldstetten|Wahlvorort")
out = []; gl = {o["row_id"][:-1]: o for o in S if o["type"] == "G"}
for o in S:
    if o["type"] == "G": continue
    c = o["row_id"]; v, l1 = o["values"], o["line1"]
    r = dict(unit_id=c, unit_level="land" if c == "000" else LEVEL[len(c)], state="08", state_name="Baden-Württemberg",
             election_year=1984, election_type="Kreistagswahl", landkreis_code=c[:3] if len(c) >= 3 and c != "000" else "")
    if len(c) == 6:
        cands = names[c[:3]]; best = None
        ocr = [HAND[c]] if c in HAND else o["name_ocr"]
        for s_ in ocr:
            m = process.extractOne(clean(s_).replace("Stadt", "").replace("Univ.", "").replace("Bd.", "Bad"), cands, scorer=fuzz.WRatio, processor=lambda x: x.lower())
            if m and (best is None or m[1] > best[1]): best = m
        if c in HAND:
            r["wahlkreis_name"] = HAND[c]
            if SEAT.get(c, "-") != "-":
                best = process.extractOne(SEAT[c], cands, scorer=fuzz.WRatio, processor=lambda x: x.lower())
                r.update(seat_ags=best[2], seat_name=best[0], name_match_score=round(best[1]))
            elif c not in SEAT and best and best[1] >= 86 and not AREA.search(HAND[c]): r.update(seat_ags=best[2], seat_name=best[0], name_match_score=round(best[1]))
        elif best:
            r.update(wahlkreis_name=best[0], seat_ags=best[2], seat_name=best[0], name_match_score=round(best[1]))
        r["wahlkreis_no"] = int(c[3:]) - 200; r["_ocr"] = o["name_ocr"]
    elif len(c) == 3 and c != "000":
        lk = [a for a in names[c] if a[5:] == "000"]
    r.update(population=v["pop"], eligible_voters=v["elig"], number_voters=v["voters"], invalid_ballots=v["invalid"],
             valid_votes=v["valid"], votes_majority=v["v_maj"], votes_proportional=v["v_prop"])
    if o["type"] == "W":  # Wahlkreis rows print no population, electorate, voters or invalid ballots
        r.update(population=None, eligible_voters=None, number_voters=None, invalid_ballots=None)
    for k, p in PARTY.items(): r[p] = v[k]
    r.update(seats_total=v["s_total"], seats_majority=v["s_maj"], seats_proportional=v["s_prop"], seats_ausgleich=l1["s_total"])
    for k, p in PARTY.items(): r["seats_" + p] = v["s_" + k]
    for k, p in PARTY.items(): r["seats_ausgleich_" + p] = l1["s_" + k]
    g = gl.get(c)
    if g:
        r["equiv_valid_votes"] = g["values"]["valid"]
        for k, p in PARTY.items(): r["equiv_" + p] = g["values"][k]
    r["flag_check"] = "; ".join(o.get("flags", [])) or None
    out.append(r)
cols = [k for k in dict.fromkeys(k for r in out for k in r) if k != "_ocr"]
cols.remove("flag_check"); cols.append("flag_check")
assert len({r["unit_id"] for r in out}) == len(out)
P = list(PARTY.values())
for r in out:
    assert sum(r[p] for p in P) == r["valid_votes"], r["unit_id"]
    assert sum(r["seats_" + p] for p in P) == r["seats_total"], r["unit_id"]
    assert sum(r["seats_ausgleich_" + p] for p in P) == r["seats_ausgleich"], r["unit_id"]
lk = {r["unit_id"]: r for r in out if r["unit_level"] == "landkreis"}
for c, t in lk.items():
    ws = [r for r in out if r["unit_level"] == "wahlkreis" and r["landkreis_code"] == c]
    for x in ["valid_votes", "seats_total", "seats_ausgleich"] + P + ["seats_" + p for p in P]:
        assert sum(r[x] for r in ws) == t[x], (c, x)
print("checks passed: party sums, seat sums, Wahlkreis sums equal Landkreis totals")
with open("tidy/bw_kreistag_1984.csv", "w", newline="") as h:
    w = csv.DictWriter(h, cols, extrasaction="ignore"); w.writeheader(); w.writerows(out)
print(len(out), "rows", collections.Counter(r["unit_level"] for r in out))
low = [(r["unit_id"], r.get("wahlkreis_name"), r.get("seat_name"), r.get("name_match_score"), r["_ocr"]) for r in out if r["unit_level"] == "wahlkreis" and (r["unit_id"] in HAND or r.get("name_match_score", 0) < 85)]
print("hand-read names", len(low)); [print(x[:4]) for x in low]
