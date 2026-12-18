"""Tidy tables from the council scans: BW council elections 1975, 1980, 1984; SH council seats and Kreiswahl votes 1974, 1978, 1982.
Uses 13_kreis_totals.load() (readings + council_scans/corrections.csv). Usage: python3 code/14_tidy_councils.py
Writes tidy/bw_councils_1975_1984.csv, tidy/sh_councils_1974_1982.csv, tidy/sh_kreiswahl_1974_1982.csv."""
import collections, csv, difflib, glob, importlib, json, os, re, sys
B = os.path.dirname(os.path.dirname(os.path.abspath(__file__))) + "/"; sys.path.insert(0, B + "code")
m = importlib.import_module("13_kreis_totals"); R, _ = m.load()
NAMES = {r["ags"]: r["ags_name"] for r in csv.DictReader(open(B + "council_scans/names_1990.csv"))}
# rows that are not municipalities: misread codes of rows that are also present (checked on the scan), an uninhabited area, a doubled row
DROP = {("C19_sh_kw_1974", "62000"): "Schulenburg (62067) read twice", ("C19_sh_kw_1978", "60014"): "uninhabited Forstgutsbezirk, no votes",
        ("C19_sh_kw_1982", "52026"): "misread 53026", **{("C19_sh_kw_1982", f"60{i}"): f"misread 59{i}" for i in (180, 181, 182)}}
for k in DROP: del R[k]
n_ = lambda s: int(re.sub(r"[ .]", "", s)) if s and re.fullmatch(r"[\d .]+", s) else None
def seat(s): return n_(re.split(r"[/(]", s)[0]) if s else None          # SH 1978/82 print total/direct
SC = collections.defaultdict(dict)                                      # names printed in the scan
for p in glob.glob(B + "council_scans/*/C*.json"):
    d = json.load(open(p))
    for l in d["text"].splitlines():
        q = [x.strip() for x in l.split("|")]
        if len(q) > 3 and q[1] == "abs" and re.search("[A-Za-z]", q[2]): SC[d["file"], d["page"]].setdefault(re.sub(r"\D", "", q[0]), re.sub(r"(?i)^wahl der gemeinder(ae|ä)te\s*", "", q[2]))
def scan_name(f, pages, code):
    for p in pages:
        for k in (code, code[:6], str(int(code[-3:]))): 
            if k in SC[f, p]: return SC[f, p][k]
norm = lambda s: re.sub("[^a-z]", "", (s or "").lower().replace("ä", "ae").replace("ö", "oe").replace("ü", "ue").replace("ß", "ss").split(",")[0])
MAP = {  # column numbers in the printed table; votes, then seats, per party group
 "1975": dict(eligible_voters=1, number_voters=2, valid_ballots=3, invalid_ballots=4, valid_votes=7, votes_majority=8, votes_proportional=9, cdu_csu=10, spd=11, fdp=12, other=13, joint_lists=14, voter_groups=15,
              seats_total=16, seats_majority=17, seats_proportional=18, seats_cdu_csu=19, seats_spd=20, seats_fdp=21, seats_other=22, seats_joint_lists=23, seats_voter_groups=24),
 "1980": dict(population=1, seats_to_elect=2, eligible_voters=3, number_voters=4, invalid_ballots=5, valid_votes=6, votes_majority=7, votes_proportional=8, cdu_csu=9, spd=10, fdp=11, other=12, joint_lists=13, voter_groups=14,
              seats_total=15, seats_majority=16, seats_proportional=17, seats_cdu_csu=18, seats_spd=19, seats_fdp=20, seats_other=21, seats_joint_lists=22, seats_voter_groups=23),
 "1984": dict(population=1, eligible_voters=2, number_voters=3, invalid_ballots=4, valid_votes=5, votes_majority=6, votes_proportional=7, cdu_csu=8, spd=9, fdp=10, gruene=11, other=12, joint_lists=13, voter_groups=14,
              seats_total=15, seats_majority=16, seats_proportional=17, seats_cdu_csu=18, seats_spd=19, seats_fdp=20, seats_gruene=21, seats_other=22, seats_joint_lists=23, seats_voter_groups=24)}
G = ["cdu_csu", "spd", "fdp", "gruene", "other", "joint_lists", "voter_groups"]
BWC = ["population", "seats_to_elect", "eligible_voters", "number_voters", "valid_ballots", "invalid_ballots", "valid_votes", "votes_majority", "votes_proportional", *G, "seats_total", "seats_majority", "seats_proportional", *["seats_" + g for g in G]]
def flag(o, ks): return "; ".join(t for t, bad in ks if bad)
z = lambda o, k: o.get(k) or 0
bw, odd = [], []
for (f, c), r in sorted(R.items()):
    if "_bw_" not in f: continue
    y = f.split("_")[3]
    if not (len(c) == 6 if y == "1975" else len(c) == 9 and c.endswith("000")): continue
    ags = "08" + c[:6]; sn = scan_name(f, r["pages"], c); nm = NAMES.get(ags) or sn
    o = {k: n_(r["u"].get(("abs", str(i)))) for k, i in MAP[y].items()}
    if y != "1975": o["valid_ballots"] = o["number_voters"] - o["invalid_ballots"] if None not in (o["number_voters"], o["invalid_ballots"]) else o["number_voters"]
    if ags in NAMES and sn and difflib.SequenceMatcher(None, norm(sn), norm(nm)).ratio() < .6 and norm(nm)[:5] != norm(sn)[:5]: odd.append((y, ags, nm, sn))
    o["flag_check"] = flag(o, [("voters missing", not o["number_voters"]), ("eligible missing", not o["eligible_voters"]), ("voters > eligible", z(o, "number_voters") > z(o, "eligible_voters") > 0),
        ("ballots", y == "1975" and z(o, "valid_ballots") + z(o, "invalid_ballots") != z(o, "number_voters")), ("valid votes missing", not o["valid_votes"]),
        ("majority + proportional", z(o, "votes_majority") + z(o, "votes_proportional") != z(o, "valid_votes")), ("parties", sum(z(o, g) for g in G) != z(o, "votes_proportional")),
        ("seats", sum(z(o, "seats_" + g) for g in G) != z(o, "seats_proportional") or z(o, "seats_majority") + z(o, "seats_proportional") != z(o, "seats_total") or not o["seats_total"]),
        *[(f"{g}: seats without votes", z(o, "seats_" + g) and not z(o, g)) for g in G]])
    bw.append(dict(ags=ags, ags_name=nm, state="08", state_name="Baden-Württemberg", election_year=y, election_type="Gemeinderatswahl", **o))
PS = {"1974": ["CDU", "SPD", "FDP", "SSW", "DKP", "GPD", "Waehlergruppen", "Einzelbewerber"], "1978": ["CDU", "SPD", "FDP", "SSW", "NPD", "DKP", "DMP", "KBW", "Waehlergruppen", "Einzelbewerber"],
      "1982": ["CDU", "SPD", "FDP", "GRL", "SSW", "DKP", "GR", "SON", "Waehlergruppen", "Einzelbewerber"]}
PA = list(dict.fromkeys(p for v in PS.values() for p in v)); co = lambda p: {"CDU": "cdu_csu", "Waehlergruppen": "voter_groups", "Einzelbewerber": "independents", "SON": "other", "GR": "gruene", "GRL": "grl"}.get(p, p.lower())
VC = ["eligible_voters", "number_voters", "valid_votes", "invalid_votes", *map(co, PA)]; SEC = ["seats_total", "seats_direct", "no_council", *["seats_" + co(p) for p in PA]]
cou, kw = [], []
for (f, c), r in sorted(R.items()):
    if "_sh_" not in f or len(c) != 5: continue
    y = f[-4:]; u = r["u"]; ags = "010" + c
    sn = scan_name(f, r["pages"], c); nm = NAMES.get(ags) or sn
    if ags in NAMES and sn and difflib.SequenceMatcher(None, norm(sn), norm(nm)).ratio() < .6 and norm(nm)[:5] != norm(sn)[:5]: odd.append((y, ags, nm, sn))
    v = dict(eligible_voters=n_(u.get(("abs", "eligible"))), number_voters=n_(u.get(("abs", "voters"))), valid_votes=n_(u.get(("abs", "valid"))), invalid_votes=n_(u.get(("abs", "invalid"))) or 0, **{co(p): n_(u.get(("abs", p))) for p in PS[y]})
    s = dict(seats_total=seat(u.get(("seats", "valid"))), **{"seats_" + co(p): seat(u.get(("seats", p))) for p in PS[y]})
    if y != "1974" and "/" in u.get(("seats", "valid"), ""): s["seats_direct"] = n_(u["seats", "valid"].split("/")[1])
    s["no_council"] = not s["seats_total"]          # under 60 eligible voters in all cases: Gemeindeversammlung instead of a council
    fv = flag(v, [("voters", v["number_voters"] != z(v, "valid_votes") + v["invalid_votes"]), ("parties", z(v, "valid_votes") != sum(z(v, co(p)) for p in PS[y])), ("eligible", z(v, "eligible_voters") < z(v, "number_voters"))])
    fs = flag(s, [("seats missing", not s["seats_total"] and z(v, "eligible_voters") >= 60), ("seats", z(s, "seats_total") != sum(z(s, "seats_" + co(p)) for p in PS[y]))])
    base = dict(ags=ags, ags_name=nm, state="01", state_name="Schleswig-Holstein", election_year=y); city = ags[2:5] in ("001", "002", "003", "004")
    cou.append(dict(base, election_type="Gemeindewahl", **(v if city else {}), **s, flag_check="; ".join(x for x in ((fv if city else ""), fs) if x)))
    if not city: kw.append(dict(base, election_type="Kreiswahl", **v, flag_check=fv))
I = ["ags", "ags_name", "state", "state_name", "election_year", "election_type"]
for fn, rows, cols in (("bw_councils_1975_1984", bw, I + BWC), ("sh_councils_1974_1982", cou, I + VC + SEC), ("sh_kreiswahl_1974_1982", kw, I + VC)):
    rows.sort(key=lambda o: (o["election_year"], o["ags"])); ks = [(o["ags"], o["election_year"]) for o in rows]; assert len(set(ks)) == len(ks), fn
    with open(B + f"tidy/{fn}.csv", "w", newline="") as h: w = csv.DictWriter(h, cols + ["flag_check"]); w.writeheader(); w.writerows(rows)
    print(fn, dict(collections.Counter(o["election_year"] for o in rows)), "flagged", sum(bool(o["flag_check"]) for o in rows), "no name", sum(not o["ags_name"] for o in rows), "ags length", {len(o["ags"]) for o in rows})
    [print("  ", o["election_year"], o["ags"], o["ags_name"], "|", o["flag_check"]) for o in rows if o["flag_check"]]
print("names that differ from the scan:", *odd, sep="\n  ")
