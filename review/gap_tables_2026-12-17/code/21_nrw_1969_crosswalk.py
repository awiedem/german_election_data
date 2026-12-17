"""NRW municipalities of the 1969 council election (9 Nov 1969): official code in 1969 and successor municipality in 1975.
Source: German Wikipedia, "Liste aller Gemeinden Nordrhein-Westfalens" A-E, F-K, L-R, S-Z (wikitext and revision ids in nrw_councils/wikipedia/).
"grt" in the lists marks the municipality that received the larger part of a split municipality.
Output: tidy/nrw_crosswalk_1969_1975.csv, nrw_councils/events_wikipedia.csv, nrw_councils/crosswalk_checks.txt; fills ags in the 1969 rows of tidy/nrw_councils_1969_1989.csv.
Run from the staging folder after script 20: python3 code/21_nrw_1969_crosswalk.py"""
import re, csv, collections, difflib
import pandas as pd
D69, D75 = "1970-01-01", "1975-05-04"   # the volume reports the new municipalities of 1 Jan 1970 (Meerbusch, Nettetal, Viersen ...)
OUT = open("nrw_councils/crosswalk_checks.txt", "w")
def say(*a): print(*a); print(*a, file=OUT)

# ---- 1. wikitext -> events -------------------------------------------------------------------
def clean(s):
    s = re.sub(r"<ref[^>]*/>|<ref.*?</ref>", "", s, flags=re.S); s = re.sub(r"<br ?/?>|&nbsp;", " ", s)
    s = re.sub(r"<sup>(.*?)</sup>", r"^\1", s); s = re.sub(r"\[\[(?:[^\]|]*\|)?([^\]]*)\]\]", r"\1", s)
    return re.sub(r"\s+", " ", re.sub("'{2,}", "", s)).strip()
def iso(d):
    if d == "1969/70": return "1970-01-02"      # Homburg renamed Nümbrecht; the volume still prints Homburg
    m = re.match(r"^(\d+)\.(\d+)\. ?(\d{4})$", d)
    return f"{m[3]}-{int(m[2]):02d}-{int(m[1]):02d}" if m else d
EV = []
for f in range(1, 5):
    for tab in re.findall(r"\{\|.*?\n\|\}", open(f"nrw_councils/wikipedia/nrw{f}.txt").read(), re.S):
        span = [None]*4
        for row in re.split(r"\n\|-[^\n]*", tab)[1:]:
            row = re.sub(r"\n\|\}$", "", row.strip())
            if not row or row.startswith("|}"): continue
            cells = re.split(r"\n\||\|\|", "\n"+row)
            cells = cells[1:] if not cells[0].strip() else cells
            out, k = [], 0
            for col in range(4):
                if span[col] and span[col][0] > 0: out.append(span[col][1]); span[col][0] -= 1; continue
                c = cells[k] if k < len(cells) else ""; k += 1; n = 1
                m = re.match(r'^((?:\s*\w+\s*=\s*"[^"]*")+)\s*\|(?!\|)', c)
                if m:
                    r = re.search(r'rowspan\s*=\s*"(\d+)"', m[1]); n = int(r[1]) if r else 1; c = c[m.end():]
                out.append(clean(c)); span[col] = [n-1, out[-1]] if n > 1 else None
            a = re.search(r"(\d) ?(\d\d) ?(\d{3})(?!\d)", re.sub(r"\{\{.*?\}\}", "", out[1]))
            EV.append(dict(name=out[0], ags="05"+"".join(a.groups()) if a else "", date=iso(out[2]), text=out[3], raw_ags=out[1]))
# corrections to the lists
for e in EV:
    if e["name"] in ("Huchem-Stammeln", "Ellen", "Steinstraß") and e["text"].startswith("A > Niederzier"): e["date"] = "1972-01-01"  # so in the Niederzier entry; the three still voted in Nov 1969
    if e["name"] == "Stieldorf" and e["text"].startswith("TA >"): e["text"] = e["text"].replace("TA >", "A >")   # dissolved 1 Aug 1969, not in the volume
    if e["name"] == "Hagen^II" and e["date"] == "1946-08-23": e["text"] = "B; "+e["text"]
    if e["name"] == "Holzen^I": e["ags"] = "05832419"              # the list has the typo "8 32 4179"; 419 is the only free number between Hövel 418 and Langscheid 421
    if e["name"] == "Büren^I" and e["date"] == "1975-01-01": e["ags"] = "05774016"      # new code missing in the list; taken from the 1975 volume
    if e["name"] == "Meerhof" and e["text"].startswith("A >"): e["date"] = "1975-01-01" # the list has 1 Jul 1975, but Marsberg's entry and the 1975 volume have the merger before the election
    if e["name"] in ("Gemünd", "Harperscheid"): e["text"] = e["text"].replace("Schleiden^I (", "Schleiden^II (")   # Schleiden in the Eifel, not the one in Kreis Jülich
    if e["name"] == "Rheinkamp": e["text"] = e["text"].replace("Duisburg (Baerl)", "Duisburg")
    if e["name"] == "Rhynern": e["text"] = e["text"].replace("Werl (Hilbeck)", "Werl")
    if e["name"] == "Isingdorf": e["text"] = e["text"].replace("Werther (Westf.)", "Werther (Westfalen)")
    if e["name"] == "Uentrop^II": e["text"] = re.sub(r"Hamm(?!\^)\b", "Hamm^I", e["text"])
    if e["name"] == "Heimbach" and e["date"] in ("1972-01-01",): e["text"] = "(part of Nideggen until 4 Aug 1972, then refounded)"
    if e["name"] == "Oelde": e["text"] = e["text"].replace("; A > Wadersloh", "; TA > Wadersloh")     # typo in the list; Oelde has its own row in 1975
    if e["name"] == "Klüppelberg": e["text"] = e["text"].replace("Wipperfürth", "Wipperfürth (grt)")  # the list names no larger part; the 1975 electorates of Wipperfürth and Marienheide only fit this way
    e["text"] = re.sub(r"Meschede, Stadt|Stadt Meschede", "Meschede", e["text"])
ev = pd.DataFrame(EV); ev.to_csv("nrw_councils/events_wikipedia.csv", index=False)
UNITS = collections.OrderedDict()
for e in EV: UNITS.setdefault(e["name"], []).append(e)

# ---- 2. state of each unit at a date ---------------------------------------------------------
dated = lambda e: bool(re.match(r"\d{4}-", e["date"]))
def ends(e):      # targets if the unit ends (dissolution) or continues under another name
    m = re.search(r"(?:^|; ?)(A|NÄ) > ([^;]*)", e["text"])
    if not m: return None
    t = [x.strip() for x in re.split(r", | und ", m[2])]
    return m[1], [(re.sub(r" ?\((grt|aus [^)]*|als [^)]*)\)", "", x).strip(), "(grt)" in x) for x in t]
def ags_at(name, d):
    c = [e for e in UNITS.get(name, []) if dated(e) and e["date"] <= d and e["ags"]]
    return c[-1]["ags"] if c else next((e["ags"] for e in UNITS.get(name, []) if e["ags"]), "")
def alive(name, d):
    es = UNITS[name]; new = [i for i, e in enumerate(es) if re.match(r"(N|NÄ) <", e["text"]) and dated(e) and e["date"] <= d]
    if new: es = es[new[-1]:]            # a name can end and start again (Bönen, Nümbrecht)
    s = [e for e in es if re.match(r"(B\b|N\b|ÄL <|NÄ <|E <|TE <|ÄK|ÄNr|ÄB)", e["text"])]
    if not s or (dated(es[0]) and es[0]["date"] > d): return False
    for e in es:
        x = ends(e)
        if x and (not dated(e) or e["date"] <= d): return False
    return True
A69 = {n: ags_at(n, D69) for n in UNITS if alive(n, D69)}
say("units in the Wikipedia lists that exist on", D69, ":", len(A69))
def follow(name, d0, d1):
    """list of (final unit, chain, share) with share 'all', 'larger part', 'smaller part', 'part'"""
    for e in UNITS.get(name, []):
        x = ends(e)
        if x and dated(e) and d0 < e["date"] <= d1:
            t = x[1]; res = []
            for n, g in t:
                s = "all" if len(t) == 1 and not g else "larger part" if g else "smaller part" if any(q[1] for q in t) else "part"
                for f, ch, s2, lv in follow(n, e["date"], d1) if n in UNITS else [(n, [], "all", "")]:
                    res.append((f, [f"{e['date']} {n}"]+ch, s if s2 == "all" else s2 if s == "all" else s+" / "+s2, "own" if s != "all" else "later merged unit" if s2 != "all" else ""))
            return res
    return [(name, [], "all", "")]

# ---- 3. link the rows of the 1969 volume -----------------------------------------------------
T = pd.read_csv("tidy/nrw_councils_1969_1989.csv", dtype=str, keep_default_na=False)
def norm(s):
    s = re.sub(r"\^\w+", "", s).lower(); s = re.sub(r", ?(stadt|krfr\.? stadt|kreis)\b.*$", "", s); s = re.sub(r"\((.*?)\)", r" ", s)
    for a, b in (("ä","ae"),("ö","oe"),("ü","ue"),("ß","ss"),("st.","sankt")): s = s.replace(a, b)
    s = re.sub(r"\ba\. ?d\. ?", "an der ", s).replace("bez. koeln", "")
    return "".join(sorted(x for x in re.split(r"[^a-z]+", s) if x))      # "Honnef, Bad" = "Bad Honnef"
REG = {"1": "D", "2": "D", "3": "K", "4": "A", "5": "M", "6": "M", "7": "T", "8": "R", "9": "R"}   # Reg.-Bez.; 2, 6, 9 = parts in the Ruhr planning association
pre = lambda a: REG[a[2]]+a[3:5] if a else ""
g = T[(T.election_year == "1969") & (T.unit_level != "Kreis")]
by = collections.defaultdict(list)
for n, a in A69.items(): by[norm(n)].append(n)
# Kreis code of each 1969 Kreis: the code shared by most of its uniquely named municipalities
kc = {}
for k, q in g[g.kreis_1969 != ""].groupby("kreis_1969"):
    c = collections.Counter(pre(A69[by[norm(n)][0]]) for n in q.ags_name if len(by[norm(n)]) == 1); kc[k] = c.most_common(1)[0][0]
link, left = {}, []
for i, r in g.iterrows():
    p = kc.get(r.kreis_1969); c = by[norm(r.ags_name)]
    if r.unit_level == "kreisfreie Stadt": c = [n for n in c if A69[n].endswith("000")]
    elif len(c) > 1 or (c and pre(A69[c[0]]) != p): c = [n for n in c if pre(A69[n]) == p]
    if len(c) == 1: link[i] = c[0]
    else: left.append(i)
# names misread or shortened in our table, or longer in the lists
SPELL = {"Niederaußen": "Niederaußem", "Oberaußen-Fortuna": "Oberaußem-Fortuna", "Henricherburg": "Henrichenburg", "Dehne": "Dehme", "Wenigloh": "Wennigloh", "Altasterberg": "Altastenberg"}   # official spelling
MAN = {("Niederaußen", "Bergheim (Erft)"): "Niederaußem", ("Oberaußen-Fortuna", "Bergheim (Erft)"): "Oberaußem-Fortuna", ("Ottenstein, Dorf", "Ahaus"): "Ottenstein",
       ("Henricherburg", "Recklinghausen"): "Henrichenburg", ("Niederdornberg", "Bielefeld"): "Niederdornberg-Deppendorf", ("Dehne", "Minden"): "Dehme",
       ("Holzen", "Arnsberg"): "Holzen^I", ("Wenigloh", "Arnsberg"): "Wennigloh", ("Altasterberg", "Brilon"): "Altastenberg", ("Merklinghausen", "Lippstadt"): "Merklinghausen-Wiggeringhausen"}
for i in list(left):
    n = MAN.get((g.ags_name[i], g.kreis_1969[i])) or (g.ags_name[i] in SPELL.values() and g.ags_name[i])
    if n: assert n in A69; link[i] = n; left.remove(i)
used = set(link.values())
say("linked by name and Kreis:", len(link), "; not linked:", len(left))
free = [n for n in A69 if n not in used]
for i in left:
    r = g.loc[i]; p = kc.get(r.kreis_1969, ""); c = sorted(((difflib.SequenceMatcher(None, norm(n), norm(r.ags_name)).ratio(), n, A69[n]) for n in free if pre(A69[n]) == p), reverse=True)[:3]
    say("   open:", r.ags_name, "|", r.kreis_1969, p, "|", r.amt_1969, "->", [(round(a, 2), b, x) for a, b, x in c])
say("units of the lists without a row in the volume:", len(free)); say("  ", [(n, A69[n]) for n in free])
say("names linked twice:", [k for k, v in collections.Counter(link.values()).items() if v > 1])
say("Kreis codes:", kc)
assert not left and len(used) == len(link) == len(g)
# ---- 4. successor in 1975 --------------------------------------------------------------------
T75 = T[(T.election_year == "1975") & (T.unit_level != "Kreis")].set_index("ags")
rows = []
for i, n in link.items():
    r = g.loc[i]; f = follow(n, D69, D75)
    part = [e for e in UNITS[n] if dated(e) and D69 < e["date"] <= D75 and re.search(r"(^|; ?)TA >", e["text"])]
    for k, (t, ch, sh, lv) in enumerate(f):
        rows.append(dict(ags_1969=A69[n], name_1969=r.ags_name, kreis_1969=r.kreis_1969, amt_1969=r.amt_1969, name_list=n, n_successors=len(f), part=sh, split_of=lv, ags_1975=ags_at(t, D75), name_1975=t,
                         chain=" -> ".join(ch), other_losses=" | ".join(e["date"]+" "+x for e in part for x in re.findall(r"TA > [^;]*", e["text"])), eligible_1969=r.eligible_voters or r.number_voters))
X = pd.DataFrame(rows)
say("\n1969 units:", len(link), "; rows:", len(X), "; units with one successor:", (X.n_successors == 1).groupby(X.ags_1969+X.name_list).first().sum())
say("part:", X.part.value_counts().to_dict())
say("empty 1969 code:", X[X.ags_1969 == ""].name_list.unique().tolist(), "; 1969 codes used twice:", X.drop_duplicates(["ags_1969", "name_list"]).ags_1969.duplicated().sum())
bad = X[~X.ags_1975.isin(T75.index)]; say("successor codes not in the 1975 table:", len(bad)); say(bad[["name_1969", "name_1975", "ags_1975", "chain"]].drop_duplicates().to_string())
miss = T75[~T75.index.isin(X.ags_1975)]; say("1975 municipalities without a 1969 unit:", list(zip(miss.index, miss.ags_name)))

assert not len(bad) and not len(miss)
assert not (X.split_of == "later merged unit").any() and (X.ags_1969 != "").all()
X["main_successor"] = X.part.isin(["all", "larger part"]).astype(int)
say("units without a main successor:", sorted(set(X.name_1969)-set(X[X.main_successor == 1].name_1969)))
# Monheim, Gladbeck and Wesseling were merged on 1 Jan 1975 and became independent again in 1975/76
T79 = T[(T.election_year == "1979") & (T.unit_level != "Kreis")].set_index("ags")
X["ags_1979"] = X.ags_1975
back = {"Monheim": "05158026", "Gladbeck": "05562014", "Wesseling": "05362040"}
for n, a in back.items():
    q = X.name_list == n; assert q.any() and a in T79.index and n in T79.ags_name[a]; X.loc[q & (X.main_successor == 1), "ags_1979"] = a
assert set(X.ags_1979) == set(T79.index), set(X.ags_1979) ^ set(T79.index)
# electorates of 1969 on the map of 1975
X["e"] = pd.to_numeric(X.eligible_1969); e75 = pd.to_numeric(T75.eligible_voters)
m = X[X.main_successor == 1]; r = (e75/m.groupby("ags_1975").e.sum()).dropna(); n69 = X.drop_duplicates("ags_1969")
say("electorate 1969:", int(n69.e.sum()), "; in split units:", int(n69.e[n69.n_successors > 1].sum()), "; 1975:", int(e75.sum()))
say("1975 / 1969 electorate, 393 municipalities: median %.3f, 5th %.3f, 95th %.3f percentile" % (r.median(), r.quantile(.05), r.quantile(.95)))
say("outside 0.93-1.35:", {T75.ags_name[a]: round(v, 2) for a, v in r.items() if not .93 <= v <= 1.35})
X = X.sort_values(["ags_1969", "main_successor"], ascending=[True, False])
X[["ags_1969", "name_1969", "kreis_1969", "amt_1969", "ags_1975", "name_1975", "ags_1979", "n_successors", "part", "main_successor", "chain", "other_losses"]].assign(
    name_1969=lambda d: d.name_1969.replace(SPELL), name_1975=lambda d: d.ags_1975.map(T75.ags_name)).to_csv("tidy/nrw_crosswalk_1969_1975.csv", index=False)
# ---- 5. codes into the council table ---------------------------------------------------------
for i, n in link.items(): T.loc[i, "ags"] = A69[n]; T.loc[i, "ags_name"] = SPELL.get(T.ags_name[i], T.ags_name[i])
open_k = []
for i, r0 in T[(T.election_year == "1969") & (T.unit_level == "Kreis")].iterrows():
    c = {k for k in kc if norm(r0.ags_name) == norm(k) or norm(r0.ags_name.replace("kreis", "")) == norm(k)}
    p = {T.ags[j][:5] for j in g.index if g.kreis_1969[j] in c}
    if len(p) == 1: T.loc[i, "ags"] = p.pop()+"000"
    else: open_k.append((r0.ags_name, sorted(p)))
say("Kreise of 1969 left without a code (two code prefixes):", open_k)
u = T[T.ags != ""]; assert not u.duplicated(["ags", "election_year", "election_type"]).any()
T.to_csv("tidy/nrw_councils_1969_1989.csv", index=False); say("rows without ags:", (T.ags == "").sum(), "of", len(T))
