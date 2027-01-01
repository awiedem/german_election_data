"""NRW council volumes 1969-1989: names, places, checks against printed totals, tidy table.
Input: nrw_councils/rows_*.json (script 18), names_1969.csv, small_party_codes.csv, printed_totals.csv, corrections.csv (women's seats), code/nrw_ags.csv.
Output: tidy/nrw_councils_1969_1989.csv, nrw_councils/checks.txt.  Run from the staging folder: python3 code/20_nrw_tidy.py"""
import json, re, csv, collections, difflib, sys, os
B = "nrw_councils/"; OUT = open(B+"checks.txt", "w")
def say(*a): print(*a); print(*a, file=OUT)
sys.path.insert(0, "code"); import importlib; m18 = importlib.import_module("18_nrw_rows")
J = {k: json.load(open(f"{B}rows_{k}.json")) for k in ("1969g", "1969k", "1975", "1979", "1984", "1989")}
def norm(s):
    s = (s or "").lower(); s = re.sub(r"\b(stadt|anzah\S*|anz\S*|kreis\S*|krfr\S*|insgesamt)\b", " ", s)
    for a, b in (("ä","ae"),("ö","oe"),("ü","ue"),("ß","ss"),("á","a"),("ú","u")): s = s.replace(a, b)
    return re.sub(r"[^a-z]", "", s)
def sim(a, b): return difflib.SequenceMatcher(None, norm(a), norm(b)).ratio()
AGS = [(r["ags"], r["ags_name"]) for r in csv.DictReader(open("code/nrw_ags.csv"))]
GEM = [(a, n) for a, n in AGS if a[5:] != "000"]
def best(r, n): return max(sim(r.get("name_v"), n), sim(r.get("name_t"), n))
def align(rows, ref):
    """both lists are in the official order: best monotone matching by name"""
    n, k = len(rows), len(ref); S = [[0]*(k+1) for _ in range(n+1)]; W = [[best(r, q[1]) for q in ref] for r in rows]
    for i in range(1, n+1):
        for j in range(1, k+1): S[i][j] = max(S[i-1][j], S[i][j-1], S[i-1][j-1] + W[i-1][j-1] - .3)
    i, j, M = n, k, {}
    while i and j:
        if S[i][j] == S[i-1][j]: i -= 1
        elif S[i][j] == S[i][j-1]: j -= 1
        else: M[i-1] = (j-1, W[i-1][j-1]); i -= 1; j -= 1
    return M

KRS = [(a+"000", n) for a, n in (x.split(" ", 1) for x in """05154 Kleve, Kreis|05158 Mettmann, Kreis|05162 Neuss, Kreis|05166 Viersen, Kreis|05170 Wesel, Kreis|05354 Aachen, Kreis|05358 Düren, Kreis|05362 Erftkreis|05366 Euskirchen, Kreis|05370 Heinsberg, Kreis|05374 Oberbergischer Kreis|05378 Rheinisch-Bergischer Kreis|05382 Rhein-Sieg-Kreis|05554 Borken, Kreis|05558 Coesfeld, Kreis|05562 Recklinghausen, Kreis|05566 Steinfurt, Kreis|05570 Warendorf, Kreis|05754 Gütersloh, Kreis|05758 Herford, Kreis|05762 Höxter, Kreis|05766 Lippe, Kreis|05770 Minden-Lübbecke, Kreis|05774 Paderborn, Kreis|05954 Ennepe-Ruhr-Kreis|05958 Hochsauerlandkreis|05962 Märkischer Kreis|05966 Olpe, Kreis|05970 Siegen, Kreis|05974 Soest, Kreis|05978 Unna, Kreis""".split("|"))]
U54 = sorted([(a, n) for a, n in AGS if a[5:] == "000"] + KRS); assert len(U54) == 54      # the order of the volumes
PAGES = {"1975": (16, 48), "1979": (16, 56), "1984": (26, 84), "1989": (18, 48)}              # first page of the municipal vote / seat tables
TOT = re.compile(r"Reg.{0,3}Bez|REGIERUN|EGIERUN|Regierungsb|Nordrhein-W|NORDRHEIN|INSGESAMT|insgesamt|INSCESAMT|eisf\w+ St[aä]\w+te|^Kreise\b")
CODE = {}
for r in csv.DictReader(open(B+"small_party_codes.csv")): CODE[r["table"], int(r["page"]), int(r["y"]), r["col"]] = r["party"]
WOM = collections.defaultdict(dict)
for r in csv.DictReader(open(B+"corrections.csv")):
    if r["col"].startswith("w_"): WOM[int(r["page"]), r["nr_or_y"]][r["col"][2:]] = int(r["value"])
def clean(d): return {k: v for k, v in (d or {}).items() if k[0] != "_" and v}
used = set()
def vrow(y, r):
    P = {}
    for k, v in clean(r["parts"]).items():
        if re.fullmatch(r"U\d", k):
            c = [q for q in CODE if q[0] == y and q[1] == r["page"] and abs(q[2]-r["y"]) < 12 and q[3] == k]; assert len(c) == 1, (y, r["page"], r["y"], k, c)
            used.add(c[0]); k = CODE[c[0]]
        P[k] = P.get(k, 0) + v
    return dict(page_votes=r["page"], y=r["y"], valid=r["total"], P=P, **{k: r["left"][k] for k in ("elig", "voters", "invalid", "elig_ohne", "elig_mit", "elig_p9", "postal")})
def women(r, S, seats):
    """1989 prints seats (Z), women (W) and men (M) below each other. A party's women are taken from W or from Z - M, so that the parties sum to the total."""
    def rd(d, k): return {int(v[0].replace(" ", "")) for v in (d or {}).get("s_"+k, []) if re.fullmatch(r"\d[\d ]*", v[0].strip())}
    def cand(k, s):
        c = collections.Counter(); w, m = rd(r["w"], k), rd(r["m"], k)
        for v in w:
            if v <= s: c[v] += 1
        for v in m:
            if v <= s: c[s-v] += 1
        if not w: c[0] += .6                                             # a dash is not read as a number
        if not m: c[s] += .5
        return c
    best_ = []
    for T, g in cand("total", seats).items():
        reach = {0: [(0, {})]}
        for k, s in S.items():
            n = collections.defaultdict(list)
            for x, L in reach.items():
                for v, p in cand(k, s).items():
                    if x+v <= T: n[x+v] += [(q+p, dict(d, **{k: v})) for q, d in L]
            reach = {x: sorted(L, key=lambda z: -z[0])[:3] for x, L in n.items()}
        best_ += [(g+q, T, d) for q, d in reach.get(T, [])]
    best_.sort(key=lambda z: -z[0])
    if not best_: return {"total": None}
    d = {k: v for k, v in best_[0][2].items() if v}; d["total"] = best_[0][1]
    if len(best_) > 1 and best_[0][0]-best_[1][0] < .3: d["total"] = None; d = {"total": None}
    return d
def srow(y, r):
    d = dict(page_seats=r["page"], seats=r["s_total"], S=clean(r["s_parts"]), W=None)
    if y == "1989":
        w = WOM.get((r["page"], f"y{round(r['y'])}"))
        if w is None: w = women(r, d["S"], d["seats"]) if r["w"] or r["m"] else None
        d["W"] = w
    return d
ROWS = []; flags = collections.defaultdict(list)
def add(y, level, ags, name, v, s, **k): ROWS.append(dict(year=int(y), level=level, ags=ags, name=name, **v, **s, **k))
def agg(R):
    c = collections.Counter()
    for r in R:
        for k in ("elig", "voters", "invalid", "valid", "seats"): c[k] += r.get(k) or 0
        for k, v in r["P"].items(): c["v_"+k] += v
        for k, v in r["S"].items(): c["s_"+k] += v
    return c
def diff(a, b): return {k: (a[k], b[k]) for k in sorted(set(a) | set(b)) if a[k] != b[k]}
def check(label, printed, R, skip=()):
    d = {k: v for k, v in diff(printed, agg(R)).items() if k not in skip}; say("  ", label, "OK" if not d else f"printed vs sum differ: {d}"); return not d

# ---- 1975-1989 -------------------------------------------------------------------------------------------------------------
for y, (pv, ps) in PAGES.items():
    say("\n==", y); nV, nS = J[y]["votes"], J[y]["seats"]; nm = lambda r: (r["name_v"] or "")+" | "+(r["name_t"] or "")
    kv = [r for r in nV if r["page"] < pv]; ks = [r for r in nS if r["page"] < ps]
    tv = [r for r in kv if TOT.search(nm(r)) or TOT.search(r["name_t"] or "")]; ts = [r for r in ks if TOT.search(nm(r)) or TOT.search(r["name_t"] or "")]
    kv = [r for r in kv if r not in tv]; ks = [r for r in ks if r not in ts]; assert len(kv) == len(ks) == 54, (y, len(kv), len(ks))
    for (a, n), r, q in zip(U54, kv, ks):
        short = re.sub(r", .*| an der Ruhr", "", n)
        for z in (q,) if y in ("1984", "1989") else (r, q):
            if max(sim(re.sub(r"(?i).?.?krfr. stadt|.?reis ", "", z["name_v"]), short), sim(re.sub(r"(?i).?.?krfr. stadt|.?reis ", "", z["name_t"]), short)) < .6: say("   check name", n, nm(z))
        add(y, "kreisfreie Stadt" if n.endswith("krfr. Stadt") else "Kreis", a, n, vrow(y, r), srow(y, q))
    gv = [r for r in nV if r["page"] >= pv]; gs = [r for r in nS if r["page"] >= ps]
    mt = [r for r in gv if r["total"] > 1e6]; ms = [r for r in gs if r["s_total"] > 5000]; gv = [r for r in gv if r not in mt]; gs = [r for r in gs if r not in ms]
    MV = {j: gv[i] for i, (j, w) in align(gv, GEM).items()}; MS = {j: gs[i] for i, (j, w) in align(gs, GEM).items()}; assert set(MV) == set(MS)
    say("   municipalities", len(MV), "| vote rows not used", [nm(r) for r in gv if r not in list(MV.values())], "| seat rows not used", [nm(r) for r in gs if r not in list(MS.values())], "| AGS without election", [n for j, (a, n) in enumerate(GEM) if j not in MV])
    for j, (a, n) in enumerate(GEM):
        if j in MV: add(y, "kreisangehörige Gemeinde", a, n, vrow(y, MV[j]), srow(y, MS[j]))
    R = [r for r in ROWS if r["year"] == int(y)]; K = [r for r in R if r["level"] != "kreisangehörige Gemeinde"]; G = [r for r in R if r["level"] == "kreisangehörige Gemeinde"]
    GRP = [("RB Düsseldorf", lambda a: a[2] == "1"), ("RB Köln", lambda a: a[2] == "3"), ("RB Münster", lambda a: a[2] == "5"), ("RB Detmold", lambda a: a[2] == "7"), ("RB Arnsberg", lambda a: a[2] == "9")]
    SEL = {k: [r for r in K if f(r["ags"])] for k, f in GRP}; SEL["Nordrhein-Westfalen"] = K; SEL["kreisfreie Städte"] = [r for r in K if r["level"] == "kreisfreie Stadt"]; SEL["Kreise"] = [r for r in K if r["level"] == "Kreis"]
    if tv:                                                     # 1979: total rows are in the same tables
        for lab, t in zip(list(SEL), tv): check(f"votes {lab} [{t['name_t']}]", agg([dict(vrow(y, t), S={}, seats=0)]), [dict(r, S={}, seats=0) for r in SEL[lab]])
    for lab, t in zip(list(SEL), ts): check(f"seats {lab} [{t['name_t']}]", agg([dict(P={}, **srow(y, t))]), [dict(P={}, S=r["S"], seats=r["seats"]) for r in SEL[lab]])
    for t in csv.DictReader(open(B+"printed_totals.csv")):
        if t["year"] != y: continue
        a = agg(SEL[t["unit"]]); big = {"SPD", "CDU", "GRUENE", "FDP", "DKP", "REP", "WG", "EB"}
        b = {k: int(t[k]) for k in ("elig", "voters", "invalid", "valid")} | {"v_"+k: int(t[k]) for k in big}; b["other"] = int(t["other_parties"])
        a2 = {k: a[k] for k in b}; a2["other"] = sum(v for k, v in a.items() if k[:2] == "v_" and k[2:] not in big)
        d = {k: (b[k], a2[k]) for k in b if b[k] != a2[k]}; say("   votes", t["unit"], "OK" if not d else f"printed vs sum differ: {d}")
    for t in mt: check("municipal votes, NRW row", agg([dict(vrow(y, t), S={}, seats=0)]), [dict(r, S={}, seats=0) for r in G])
    for t in ms: check("municipal seats, NRW row", agg([dict(P={}, **srow(y, t))]), [dict(P={}, S=r["S"], seats=r["seats"]) for r in G])
    for a, n in KRS:                                           # eligible voters: municipalities against the Kreis row
        k = [r for r in K if r["ags"] == a][0]; e = sum(r["elig"] for r in G if r["ags"][:5] == a[:5])
        if e != k["elig"]: say("   eligible", n, "Kreis row", k["elig"], "sum of municipalities", e, "difference", k["elig"]-e)
say("\nsmall party codes not used:", [c for c in CODE if c not in used])

# ---- 1969 ------------------------------------------------------------------------------------------------------------------
say("\n== 1969"); N = {(int(r["page"]), int(r["y"])): r for r in csv.DictReader(open(B+"names_1969.csv"))}
G9 = []; kr = []; amt = None; pend = []; bad = collections.Counter()
def close(label, head, mem):
    d = diff(agg([head]), agg(mem)); bad["not equal" if d else "equal"] += 1
    if d: say("   ", label, f"p.{head['page_votes']} printed vs sum of members differ: {d}")
K9 = {(i, r["page"]): r for i, r in enumerate(J["1969k"]["votes"])}; top = []; mem = []
for r in J["1969g"]["votes"]:
    q = N[r["page"], round(r["y"])]; x = dict(vrow("1969", r), page_seats=r["page_r"], seats=r["s_total"], S=clean(r["s_parts"]), W=None, name=q["name"], lev=q["level"], amt="", kreis="")
    if q["name"] == "Dülmen, Kirchspiel": x["S"]["ZENTRUM"] = x["S"].pop("FDP"); x["fix"] = "volume prints the 2 Zentrum seats in the FDP column; the Amt row counts them as Zentrum"
    G9.append(x)
def flush():
    global amt, mem
    if amt is not None: close("Amt", amt, mem)
    amt, mem = None, []
for x in G9:
    if x["lev"] == "city": continue
    if x["lev"] == "kreis":
        flush(); close("Kreis", x, top)
        for z in kr: z["kreis"] = x["name"]
        top, kr = [], []
    elif x["lev"] == "amt": flush(); amt = x; top.append(x); kr.append(x)
    else:
        kr.append(x)
        if amt is not None: x["amt"] = amt["name"][4:]; mem.append(x)
        else: top.append(x)
assert not kr; say("   sums of Amt and Kreis rows:", dict(bad))
kv = J["1969k"]["votes"]; ks = J["1969k"]["seats"]; R9 = []; grp = []; SEL9 = {"cities": [], "kreise": []}; gi = [x for x in G9 if x["lev"] in ("city", "kreis")]
for i, (v, s) in enumerate(zip(kv, ks)):
    t = TOT.search(v["name_t"] or "") or TOT.search(v["name_v"] or ""); d = dict(vrow("1969", v), **srow("1969", s))
    if i == 95: t = True
    if t:
        lab = (v["name_t"] or "").split(" ")[-1]; M = {96: R9, 97: SEL9["cities"], 98: SEL9["kreise"]}.get(i, grp)
        check(f"1969 {v['name_t']} ({len(M)} units)", agg([d]), M); grp = []; continue
    g = max(gi[:8], key=lambda x: best(v, x["name"]) + best(s, x["name"]) - gi.index(x)*.01 - abs((x["elig"]-d["elig"])/d["elig"])); gi.remove(g); city = g["lev"] == "city"; grp.append(d); R9.append(d); SEL9["cities" if city else "kreise"].append(d)
    if city:
        e = diff(agg([d]), agg([g]))
        if e: say("    city", g["name"], "Kreis table vs municipal table", e)
    elif d["elig"] != g["elig"]: say("    Kreis", g["name"], "eligible: Kreis table", d["elig"], "municipal table", g["elig"])
    add("1969", "kreisfreie Stadt" if city else "Kreis", "", g["name"] if city or "reis" in g["name"] else g["name"]+", Kreis", {k: w for k, w in d.items() if k in ("page_votes", "y", "valid", "P", "elig", "voters", "invalid", "elig_ohne", "elig_mit", "elig_p9", "postal")}, {k: d[k] for k in ("page_seats", "seats", "S", "W")})
for x in G9:
    if x["lev"] == "municipality": ROWS.append(dict(year=1969, level="kreisangehörige Gemeinde", ags="", **{k: v for k, v in x.items() if k != "lev"}))

# ---- corrections printed in the volumes, flags -------------------------------------------------------------------------------
for n, t in (("Dahlem", 21), ("Reichshof", 39), ("Hille", 33), ("Holzwickede", 39)):
    r, = [r for r in ROWS if r["year"] == 1984 and r["level"][:6] == "kreisa" and re.match(n+r"\b", r["name"])]
    assert r["seats"] == t-1 and "EB" not in r["S"]; r["seats"] = t; r["S"]["EB"] = 1; r["fix"] = "seats corrected by the errata on p. 5 of the volume (1 independent added)"
g84 = [r for r in ROWS if r["year"] == 1984 and r["level"][:6] == "kreisa"]; say("\n1984 municipal seats after the errata:", sum(r["seats"] for r in g84), "(errata: 14165); independents", sum(r["S"].get("EB", 0) for r in g84), "(errata: 4)")
W9 = [r for r in ROWS if r["year"] == 1989]
say("\n1989 women's seats, sums by unit level:", {l: (sum((r["W"] or {}).get("total") or 0 for r in W9 if r["level"] == l), sum(1 for r in W9 if r["level"] == l and (r["W"] or {}).get("total") is None)) for l in ("kreisfreie Stadt", "Kreis", "kreisangehörige Gemeinde")}, "(sum, rows without a value)")
r, = [r for r in ROWS if r["year"] == 1979 and r["name"].startswith("Wipperfürth")]
r["fix"] = "eligible voters and voters as printed, but about 3,000 eligible voters too low against the Kreis row and against 1975 and 1984; votes probably incomplete"
say("\n== checks of single rows")
for r in ROWS:
    f = [r["fix"]] if r.get("fix") else []
    if sum(r["P"].values()) != r["valid"]: f.append("party votes do not add up to valid votes")
    if sum(r["S"].values()) != r["seats"]: f.append("party seats do not add up to total seats")
    if r["invalid"] is not None and r["valid"]+r["invalid"] != r["voters"]: f.append("valid + invalid votes differ from voters as printed")
    if r["voters"] and r["elig"] and r["voters"] > r["elig"]: f.append("more voters than eligible voters")
    if r["elig_ohne"] and r["elig_mit"] and r["elig"] != r["elig_ohne"]+r["elig_mit"]+(r["elig_p9"] or 0): f.append("parts of eligible voters do not add up as printed")
    z = [p for p in r["S"] if p not in r["P"]]
    if z: f.append("seats without votes as printed: "+", ".join(z))
    if r["W"] and r["W"]["total"] is None: f.append("women's seats not readable"); r["W"] = None
    r["flag"] = "; ".join(f)
    if f: say("  ", r["year"], r["level"], r["name"], r.get("kreis", ""), "|", r["flag"], "|", {k: r[k] for k in ("elig", "elig_ohne", "elig_mit", "elig_p9", "voters", "valid", "invalid", "seats")}, r["P"] if "seats" in r["flag"] else "", r["S"] if "seats" in r["flag"] else "")

# ---- tidy table --------------------------------------------------------------------------------------------------------------
COL = {"CDU": "cdu_csu", "SPD": "spd", "FDP": "fdp", "GRUENE": "gruene", "ZENTRUM": "zentrum", "WG": "voter_groups", "EB": "independents"}
def parties(f): c = collections.Counter(k for r in ROWS for k in (r[f] or {}) if k != "total"); return list(COL) + sorted((k for k in c if k not in COL), key=lambda k: -c[k])
PV, PS, PW = parties("P"), parties("S"), [k for k in parties("W") if any(k in (r["W"] or {}) for r in ROWS)]
PS = [k for k in PS if any(k in r["S"] for r in ROWS)]; low = lambda k: COL.get(k, k.lower())
H = ["ags", "ags_name", "state", "state_name", "unit_level", "kreis_1969", "amt_1969", "election_year", "election_type", "eligible_voters", "eligible_without_w", "eligible_with_w", "eligible_p9", "number_voters", "postal_voters", "invalid_votes", "valid_votes"] \
    + [low(k) for k in PV] + ["seats_total"] + ["seats_"+low(k) for k in PS] + ["seats_women_total"] + ["seats_women_"+low(k) for k in PW] + ["pdf_page_votes", "pdf_page_seats", "flag_check"]
assert len(H) == len(set(H)); key = collections.Counter((r["year"], r["level"], r["ags"], r.get("kreis", ""), r.get("amt", ""), r["name"]) for r in ROWS); assert max(key.values()) == 1, [k for k, v in key.items() if v > 1]
order = {"kreisfreie Stadt": 0, "Kreis": 1, "kreisangehörige Gemeinde": 2}
with open("tidy/nrw_councils_1969_1989.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(H)
    for r in sorted(ROWS, key=lambda r: (r["year"], order[r["level"]])):          # stable: keeps the order of the volume
        W = r["W"] or {}; wz = lambda k: "" if not r["W"] else (W.get(k, 0) if k in r["S"] else "")
        w.writerow([r["ags"], r["name"], "05", "Nordrhein-Westfalen", r["level"], r.get("kreis", "").replace(", Kreis", ""), r.get("amt", ""), r["year"], "Kreistagswahl" if r["level"] == "Kreis" else "Gemeinderatswahl"]
            + [r.get(k) for k in ("elig", "elig_ohne", "elig_mit", "elig_p9", "voters", "postal", "invalid", "valid")] + [r["P"].get(k) for k in PV] + [r["seats"]] + [r["S"].get(k) for k in PS] + [W.get("total")] + [wz(k) for k in PW] + [r["page_votes"], r["page_seats"], r["flag"]])
say("\nrows written:", collections.Counter((r["year"], r["level"]) for r in ROWS))
