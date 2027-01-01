"""NRW municipalities of the 1969 council election (9 Nov 1969, boundaries of 1 Jan 1970): official code, 1975 municipality, population weight.
Source: state statistical office, "Die Wohnbevölkerung der Gemeinden Nordrhein-Westfalens" (Statistische Berichte A I 2), issues hj 2/69 to hj 2/75.
  codes        keys_1971.csv           table 2 of hj 1/71 and hj 2/71
  changes      SMALL (below)           single transfers 1970-1974, from the lists of changes in every issue
               changes_1972_1973.txt   rounds of 1 Jan 1972 and 1 Jan 1973 (typed from hj 2/71 and hj 2/72, checked against the printed totals here)
               changes_1975.csv        round of 1 Jan 1975 (hj 2/74, table 5, with the erratum in hj 2/75)
Weight of a 1969 unit for a 1975 municipality = share of its population that ended up there; with several changes in a row the shares are multiplied.
Output: tidy/nrw_crosswalk_1969_1975.csv, nrw_population_reports/crosswalk_checks.txt; fills ags for 1969 in tidy/nrw_councils_1969_1989.csv.
Run from the staging folder after scripts 20 and 22: python3 code/23_nrw_crosswalk_1969_1975.py"""
import re, difflib, collections
import numpy as np, pandas as pd
from scipy.optimize import linear_sum_assignment
P = "nrw_population_reports/"
OUT = open(P+"crosswalk_checks.txt", "w")
def say(*a): print(*a); print(*a, file=OUT)
def n(s):
    s = re.sub(r",.*$", "", str(s).lower()); s = re.sub(r"\(.*?\)", "", s); s = re.sub(r"^(bad|krfr\S*|st\.) ", "", s)
    for a, b in (("ä", "a"), ("ö", "o"), ("ü", "u"), ("ß", "ss"), ("ll", "l")): s = s.replace(a, b)
    return re.sub(r"[^a-z]", "", s)
sim = lambda a, b: difflib.SequenceMatcher(None, n(a), n(b)).ratio()

# ---- 1. units of 1969 and their official codes ------------------------------------------------
T = pd.read_csv("tidy/nrw_councils_1969_1989.csv", dtype=str, keep_default_na=False)
SPELL = {"Niederaußen": "Niederaußem", "Oberaußen-Fortuna": "Oberaußem-Fortuna", "Henricherburg": "Henrichenburg", "Dehne": "Dehme", "Wenigloh": "Wennigloh", "Altasterberg": "Altastenberg"}   # misread in our table
T["ags_name"] = T.ags_name.replace(SPELL)
KR = {"Aachen": "431", "Ahaus": "531", "Arnsberg": "832", "Beckum": "532", "Bergheim (Erft)": "331", "Bielefeld": "731", "Borken": "533", "Brilon": "833", "Büren": "732", "Coesfeld": "534", "Detmold": "733",
      "Dinslaken": "231", "Düren": "432", "Düsseldorf-Mettmann": "132 232", "Ennepe-Ruhr-Kreis": "934", "Erkelenz": "433", "Euskirchen": "333", "Geldern": "233", "Grevenbroich": "134", "Halle (Westf.)": "734",
      "Herford": "735", "Höxter": "736", "Iserlohn": "835 935", "Jülich": "434", "Kempen-Krefeld": "135", "Kleve": "136", "Köln": "334", "Lemgo": "737", "Lippstadt": "836", "Lübbecke": "738", "Lüdenscheid": "831",
      "Lüdinghausen": "535", "Meschede": "837", "Minden": "739", "Moers": "237", "Monschau": "435", "Münster": "536", "Oberbergischer Kreis": "335", "Olpe": "838", "Paderborn": "740", "Recklinghausen": "637",
      "Rees": "138 238", "Rhein-Sieg-Kreis": "337", "Rhein-Wupper-Kreis": "139", "Rheinisch-Bergischer Kreis": "336", "Schleiden": "436", "Selfkantkreis Geilenkirchen-Heinsberg": "437", "Siegen": "839",
      "Soest": "840", "Steinfurt": "538", "Tecklenburg": "539", "Unna": "941", "Warburg": "741", "Warendorf": "540", "Wiedenbrück": "742", "Wittgenstein": "842"}
K = pd.read_csv(P+"keys_1971.csv", dtype=str, keep_default_na=False)
# (key in the text layer, start of the name, right key); checked on the page images
for wrong, nm0, right in (("05741114", "Rheda", "05742114"),        # misprint in both issues: stands between 742 113 and 742 115
                          ("05138114", "Wesel", "05238114"),        # misprint in hj 2/71; 238 114 in hj 1/71, 1/73, 2/74
                          ("05832121", "Rumbeck", "05832321"), ("05351314", "Niederau", "05331314"), ("05535117", "Reichshof", "05335117")):   # misread digits
    q = (K.key == wrong) & K["name"].str.startswith(nm0); assert q.any(), wrong; K.loc[q, "key"] = right
K = K[K.key.str.endswith("000") | ~K.key.str[-2:].isin(["00", "50"])]     # without the Ämter
MIS = {"Reichshof": "05335117", "Homburg": "05335114"}  # Homburg was renamed Nümbrecht in 1970
g = T[(T.election_year == "1969") & (T.unit_level != "Kreis")]
link = {}; low = []
for k, q in g.groupby("kreis_1969"):
    c = K[K.key.str.endswith("000")] if k == "" else K[K.key.str[2:5].isin(KR[k].split()) & ~K.key.str.endswith("000")]
    keys = sorted(c.key.unique()); nm = {a: list(c.name[c.key == a]) for a in keys}
    S = np.array([[max(sim(x, r) for x in nm[a]) for a in keys] for r in q.ags_name])
    for i, name in enumerate(q.ags_name):
        if name in MIS and k == "Oberbergischer Kreis": S[i] = 0; S[i][keys.index(MIS[name])] = 2
    for i, j in zip(*linear_sum_assignment(-S)):
        link[q.index[i]] = keys[j]
        if S[i, j] < .75: low.append((k, q.ags_name.iloc[i], keys[j], nm[keys[j]], round(S[i, j], 2)))
assert len(link) == len(g) == 1274 and len(set(link.values())) == 1274
say("1969 units with an official code:", len(link)); say("weak name matches (text layer), all looked at:"); [say("  ", *x) for x in low]
NAME = {link[i]: T.ags_name[i] for i in link}; KREIS = {link[i]: T.kreis_1969[i] for i in link}
extra = {"05934121": "Waldbauer", "05741316": "Hampenhausen", "05842418": "Heiligenborn"}
say("municipalities of 1971 without a row in the 1969 volume:", extra)
ID = collections.defaultdict(list)
for a, x in list(NAME.items())+list(extra.items()): ID[n(x)].append(a)
AB = {"AC": "Aachen", "MO": "Monschau", "SL": "Schleiden", "JU": "Jülich", "DN": "Düren", "ER": "Erkelenz", "SK": "Selfkantkreis Geilenkirchen-Heinsberg", "GV": "Grevenbroich", "KK": "Kempen-Krefeld", "MS": "Moers",
      "EU": "Euskirchen", "CF": "", "BI": "Bielefeld", "HA": "Halle (Westf.)", "HF": "Herford", "LK": "Lübbecke", "MI": "Minden", "WB": "Wiedenbrück", "WF": "Warendorf"}
def unit(name, kr):
    c = [a for a in ID[n(name)] if KREIS.get(a) == AB[kr]]
    if len(c) > 1: c = [a for a in c if n(NAME[a]) == n(name) and NAME[a].split(",")[0] == name]
    assert len(c) == 1, (name, kr, c); return c[0]

# ---- 2. changes as tables source -> target -> population ---------------------------------------
steps = []                                               # (date, {source: {target: population}})
code = lambda name, kreis=None: [a for a in ID[n(name)] if kreis is None or KREIS.get(a) == kreis][0]
def move(date, *rows):                                   # (from, to, moved, population left behind)
    d = {}
    for f, t, m, stay in rows: d.setdefault(f, {f: stay})[t] = m
    steps.append((date, d))
c = {x: code(x, k) for x, k in (("Hagen", ""), ("Breckerfeld", "Ennepe-Ruhr-Kreis"), ("Bornheim", "Rhein-Sieg-Kreis"), ("Wesseling", "Köln"), ("Letmathe", "Iserlohn"), ("Iserlohn", ""), ("Pelkum", "Unna"), ("Bergkamen", "Unna"),
                              ("Heppendorf", "Bergheim (Erft)"), ("Bergheim", "Bergheim (Erft)"), ("Aachen", ""), ("Roetgen", "Monschau"), ("Düren", "Düren"), ("Hürtgen-Wald", "Düren"))}
# Waldbauer was dissolved on 1 Jan 1970 (1,131 to Hagen, 100 to Breckerfeld; hj 2/69) and restored in 1970; it is in the list for 30 June 1971
move("1970", (c["Hagen"], "05934121", 1131, 200861), (c["Breckerfeld"], "05934121", 100, 11165), (c["Bornheim"], c["Wesseling"], 125, 31145))
move("1971", (c["Letmathe"], c["Iserlohn"], 60, 26858), (c["Iserlohn"], c["Letmathe"], 7, 57321), (c["Pelkum"], c["Bergkamen"], 28, 25368), (c["Bergkamen"], c["Pelkum"], 2, 44914))
date, bad = None, 0
for l in open(P+"changes_1972_1973.txt"):
    l = l.strip()
    if not l or l[0] == "#": continue
    if l[0] == "@": date = l[1:]; d = collections.defaultdict(dict); steps.append((date, d)); continue
    name, kr, base, inn, out, total = l.split("|"); base = int(base or 0)
    t = unit(name, kr) if kr else name
    I = [x.strip().rsplit("=", 1) for x in inn.split(";") if x.strip()]; O = [x.strip().rsplit("=", 1) for x in out.split(";") if x.strip()]
    s = base+sum(int(v) for _, v in I)-sum(int(v) for _, v in O); bad += s != int(total)
    if kr: d[t][t] = base-sum(int(v) for _, v in O)
    for x, v in I: d[unit(*x.rsplit("/", 1))][t] = int(v)
say("blocks of 1972 and 1973 that miss their printed total:", bad); assert not bad
# taken back in 1972 with effect from 1 Jan 1972 (hj 1/72, p. 48): Heimbach out of Nideggen again (4,597), 139 inhabitants from Wegberg back to Niederkrüchten
d72 = dict(steps)["1972-01-01"]; hb, nk, wb, nd = unit("Heimbach", "SL"), unit("Niederkrüchten", "ER"), unit("Wegberg", "ER"), unit("Nideggen", "DN")
assert d72[hb].pop(nd) == 4597; d72[hb][hb] = 4597; d72[nk][wb] -= 139; d72[nk][nk] += 139
move("1972-11-01", (c["Heppendorf"], c["Bergheim"], 5, 8610)); move("1974-01-01", (c["Aachen"], c["Roetgen"], 68, 237126), (c["Düren"], c["Hürtgen-Wald"], 59, 88739))
# 1975: old codes of table 5 -> unit. In seven Kreise the codes were new in 1972 or 1973 and are matched by name
C = pd.read_csv(P+"changes_1975.csv", dtype=str, keep_default_na=False); C = C[C.type != "total"]; C["population"] = C.population.astype(int)
alive = set(NAME)|set(extra)
for dt, d in steps:
    for s in [s for s, q in d.items() if sum(q.values()) == 0]: del d[s]      # ceded land without inhabitants, the municipality itself goes on (Orsoy 1972)
    for s, q in d.items():
        if s not in q: alive.discard(s)
    alive |= {t for q in d.values() for t in q}
NEW = {"333": "333 436", "338": "431 435 437", "339": "432 434 436", "340": "433 437", "733": "734 742 540 731", "737": "733 737", "739": "738 739"}
SAME = {"05313000": "05411000", "05531412": "05533412", "05741526": "05741525", "05737117": "05733116"}     # Aachen renumbered in 1972; Meinberg-Horn renamed Horn-Bad Meinberg; Biemenhorst and Wormeln misprinted in table 5
HAND = {"05339113": "Hürtgen-Wald", "05339115": "Jülich", "05339116": "Kreuzau", "05739119": "Porta Westfalica", "05739122": "Stemwede"}
nm5 = C[C.name != ""].groupby("ags_1974").name.agg(lambda s: max(s, key=len)); cmap = {}
for a in sorted(C.ags_1974.unique()):
    nme = HAND.get(a, nm5.get(a, "")); p = a[2:5]
    if nme in alive: cmap[a] = nme; continue
    if a in SAME: cmap[a] = SAME[a]; continue
    if p in NEW:
        q = sorted(((sim(nme, NAME[u]), u) for u in alive if u in NAME and u[2:5] in NEW[p].split()), reverse=True); assert q[0][0] > .75 and q[0][0] > q[1][0]+.05, (a, nme, q[:2]); cmap[a] = q[0][1]; say("   1974 code", a, nme, "= 1969", q[0][1], NAME[q[0][1]])
    else:
        assert a in alive, (a, nme); cmap[a] = a
        if nme and a in NAME and sim(nme, NAME[a]) < .75: say("   code", a, "table 5:", nme, "| 1969:", NAME[a])
say("units on 31 Dec 1974:", len(cmap), "; units left over after the chain:", sorted((alive-set(cmap.values())))); assert len(set(cmap.values())) == len(cmap) == 984 and alive == set(cmap.values())
d = collections.defaultdict(lambda: collections.defaultdict(int))
for r in C.itertuples(): d[cmap[r.ags_1974]][r.ags_1975] += r.population
steps.append(("1975-01-01", d))
for dt, d in steps:
    z = [s for s in d if sum(d[s].values()) == 0]; assert not z, (dt, z)

# ---- 3. chain ----------------------------------------------------------------------------------
T75 = T[(T.election_year == "1975") & (T.unit_level != "Kreis")].set_index("ags")
label = lambda a: T75.ags_name[a].split(",")[0] if a in T75.index else NAME.get(a, extra.get(a, a)).split(",")[0]
BACK = {code("Monheim", "Rhein-Wupper-Kreis"): ("05111000", "05158026"), code("Gladbeck", ""): ("05512000", "05562014"), code("Wesseling", "Köln"): ("05315000", "05362040")}   # merged on 1 Jan 1975, independent again 1975/76
rows = []
for a in NAME:
    st = [(a, 1.0, [])]
    for dt, d in steps:
        nx = []
        for u, w, path in st:
            q = d.get(u)
            if not q: assert dt != "1975-01-01"; nx.append((u, w, path)); continue
            tot = sum(q.values())
            for t, v in q.items():
                if v: nx.append((t, w*v/tot, path+([f"{dt} {label(t)} ({v} of {tot} inh.)"] if len([x for x in q.values() if x]) > 1 else [f"{dt} {label(t)}"] if t != u and label(t) != label(u) else [])))
        st = nx
    agg = collections.OrderedDict()
    for t, w, path in st: agg.setdefault(t, [0, []]); agg[t][0] += w; agg[t][1].append("; ".join(path))
    for t, (w, ps) in agg.items(): rows.append(dict(ags_1969=a, ags_1975=t, weight=w, chain=" | ".join(x for x in ps if x)))
X = pd.DataFrame(rows)
i0 = pd.Series({v: k for k, v in link.items()}); r0 = T.loc[i0[X.ags_1969]]
for q, v in (("name_1969", "ags_name"), ("kreis_1969", "kreis_1969"), ("amt_1969", "amt_1969")): X[q] = r0[v].values
X["e"] = pd.to_numeric(r0.eligible_voters.where(r0.eligible_voters != "", r0.number_voters)).values
X["name_1975"] = X.ags_1975.map(T75.ags_name); X["n_successors"] = X.groupby("ags_1969").ags_1975.transform("size")
X["main_successor"] = (X.groupby("ags_1969").weight.rank(method="first", ascending=False) == 1).astype(int); X["ags_1979"] = X.ags_1975
for a, (t, b) in BACK.items(): q = (X.ags_1969 == a) & (X.ags_1975 == t); assert q.sum() == 1; X.loc[q, "ags_1979"] = b
assert np.allclose(X.groupby("ags_1969").weight.sum(), 1) and set(X.ags_1975) == set(T75.index) and X.ags_1969.nunique() == 1274
T79 = T[(T.election_year == "1979") & (T.unit_level != "Kreis")]; assert set(X.ags_1979) == set(T79.ags)
X["weight"] = X.weight.round(8)

# ---- 4. checks ---------------------------------------------------------------------------------
s = X.drop_duplicates("ags_1969"); sp = s[s.n_successors > 1]
say("\nrows", len(X), "; units", len(s), "; split units", len(sp), "with %.1f%% of the electorate" % (100*sp.e.sum()/s.e.sum()), "; split with a main weight under 0.95:", int((X[X.main_successor == 1].weight < .95).sum()))
say("population moved to a municipality other than the main successor: %.2f%% of the electorate" % (100*(X.e*X.weight)[X.main_successor == 0].sum()/s.e.sum()))
e75 = pd.to_numeric(T75.eligible_voters)
for lab, z in (("weights", (X.e*X.weight).groupby(X.ags_1975).sum()), ("main successor only", X[X.main_successor == 1].groupby("ags_1975").e.sum())):
    r = (e75/z).dropna(); say(f"electorate 1975 / 1969, {lab}: median {r.median():.3f}, 5th {r.quantile(.05):.3f}, 95th {r.quantile(.95):.3f} percentile; outside 0.93-1.35: {((r<.93)|(r>1.35)).sum()}", {label(a): round(v, 2) for a, v in r.items() if not .93 <= v <= 1.35})
X = X.sort_values(["ags_1969", "weight"], ascending=[True, False])
X[["ags_1969", "name_1969", "kreis_1969", "amt_1969", "ags_1975", "name_1975", "ags_1979", "weight", "n_successors", "main_successor", "chain"]].to_csv("tidy/nrw_crosswalk_1969_1975.csv", index=False)

# ---- 5. codes into the council table -----------------------------------------------------------
m69 = T.election_year == "1969"; T.loc[m69, "ags"] = ""
for i, a in link.items(): T.loc[i, "ags"] = a
for i, r in T[m69 & (T.unit_level == "Kreis")].iterrows():
    z = [k for k in KR if n(r.ags_name) == n(k) or n(re.sub("(?i)kreis", "", r.ags_name)) == n(k)]
    if len(z) == 1 and " " not in KR[z[0]]: T.loc[i, "ags"] = "05"+KR[z[0]]+"000"
say("Kreise of 1969 without a code (two code prefixes):", T[m69 & (T.unit_level == "Kreis") & (T.ags == "")].ags_name.tolist())
u = T[T.ags != ""]; assert not u.duplicated(["ags", "election_year", "election_type"]).any()
T.to_csv("tidy/nrw_councils_1969_1989.csv", index=False); say("council table rows without ags:", (T.ags == "").sum(), "of", len(T))
