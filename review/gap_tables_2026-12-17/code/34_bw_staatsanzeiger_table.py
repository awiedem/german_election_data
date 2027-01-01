"""Build tidy/bw_mayors_staatsanzeiger_2011_2026.csv from parse_sa.py output (rounds json).
Usage: python3 build_sa.py ROUNDS_JSON NAMES_CSV OUTCSV
One row per round. No candidate names: party and share only."""
import csv, json, re, sys, collections
from rapidfuzz import process, fuzz
R = json.load(open(sys.argv[1]))
ref = [r for r in csv.DictReader(open(sys.argv[2])) if r["ags"].startswith("08")]
def clean(x): return re.sub(r",.*$", "", x).replace("(", "").replace(")", "").strip()
names = {r["ags"]: clean(r["ags_name"]) for r in ref}
KR = {"Stuttgart": "111", "Böblingen": "115", "Esslingen": "116", "Göppingen": "117", "Ludwigsburg": "118", "Rems-Murr-Kreis": "119",
      "Heilbronn": "121 125", "Hohenlohekreis": "126", "Schwäbisch Hall": "127", "Main-Tauber-Kreis": "128", "Heidenheim": "135", "Ostalbkreis": "136",
      "Baden-Baden": "211", "Karlsruhe": "212 215", "Rastatt": "216", "Heidelberg": "221", "Mannheim": "222", "Neckar-Odenwald-Kreis": "225",
      "Rhein-Neckar-Kreis": "226", "Pforzheim": "231", "Calw": "235", "Enzkreis": "236", "Freudenstadt": "237", "Freiburg im Breisgau": "311",
      "Breisgau-Hochschwarzwald": "315", "Emmendingen": "316", "Ortenaukreis": "317", "Rottweil": "325", "Schwarzwald-Baar-Kreis": "326",
      "Tuttlingen": "327", "Konstanz": "335", "Lörrach": "336", "Waldshut": "337", "Reutlingen": "415", "Tübingen": "416", "Zollernalbkreis": "417",
      "Ulm": "421", "Alb-Donau-Kreis": "425", "Biberach": "426", "Bodenseekreis": "435", "Ravensburg": "436", "Sigmaringen": "437"}
bykreis = collections.defaultdict(dict)
for a, n in names.items(): bykreis[a[2:5]][a] = n
def find(muni, kreis):
    k = process.extractOne((kreis or "").replace("Landkreis", "").replace("Stadtkreis", "").strip(), list(KR), scorer=fuzz.WRatio, processor=lambda x: x.lower())
    pool = {a: n for c in KR[k[0]].split() for a, n in bykreis[c].items()} if k and k[1] >= 85 else names
    if not (k and k[1] >= 85): print("Kreis not matched:", kreis)
    m = process.extractOne(muni or "", pool, scorer=fuzz.WRatio, processor=lambda x: x.lower())
    return m
def party(p):
    q = p.strip(); l = q.lower()
    if l in ("parteilos", "parteiunabhängig", "unabhängig", "ohne partei", "-", ""): return "parteilos"
    return q
out = []
for r in R:
    office = "Oberbürgermeister" if "oberbuergermeister" in r["slug"] or "Oberbürgermeister" in (r["page_title"] or "") else "Bürgermeister"
    m = find(r["municipality"], r["landkreis"])
    c = sorted(r["cands"], key=lambda x: -x[3])
    final = r["round"] == r["n_rounds"]
    win = [x for x in c if x[0]]
    w = win[0] if win else (c[0] if final else None)
    o = dict(ags=m[2] if m else None, ags_name=m[0] if m else None, match_score=round(m[1]) if m else None,
             municipality=r["municipality"], landkreis=r["landkreis"], office=office,
             election_date=r["date"], election_year=(r["date"] or "")[:4] or None, round=r["round"], n_rounds=r["n_rounds"],
             eligible_voters=r["eligible_voters"], turnout_pct=r["turnout_pct"], n_candidates=r["n_candidates"],
             winner_party=party(w[2]) if w and final else None, winner_share=w[3] if w and final else None,
             winner_marked_on_page=bool(win))
    for i, x in enumerate(c[:6], 1):
        o[f"cand{i}_party"] = party(x[2]); o[f"cand{i}_share"] = x[3]
    o["share_named_candidates"] = r["share_sum"]; o["other_pct"] = r.get("other_pct"); o["invalid_pct"] = r.get("invalid_pct")
    o["term"] = r["term"] if final else None
    o["source_url"] = f"https://www.staatsanzeiger.de/wahl/{r['slug']}/"
    fl = []
    if r["eligible_voters"] is None and r.get("eligible_raw"): fl.append("electorate field misprinted on page")
    if r["date"] is None: fl.append("no date on page")
    if r["share_sum"] > 100.5: fl.append("shares above 100")
    if final and not win: fl.append("winner not marked, highest share taken")
    if final and r["n_rounds"] == 1 and c[0][3] <= 50: fl.append("no majority on page: second round pending, missing, or page shows only the second ballot")
    if m and m[1] < 90: fl.append("weak name match")
    o["flag_check"] = "; ".join(fl) or None
    out.append(o)
cols = list(dict.fromkeys(k for o in out for k in o))
with open(sys.argv[3], "w", newline="") as h:
    w_ = csv.DictWriter(h, cols); w_.writeheader(); w_.writerows(out)
print(len(out), "rounds,", len({o["source_url"] for o in out}), "elections,", len({o["ags"] for o in out}), "municipalities")
print(collections.Counter(f for o in out for f in (o["flag_check"] or "").split("; ") if f))
