"""Schleswig-Holstein 1986 and 1990: choose one value per cell from up to three readings so that printed sums and percentages hold.
Usage: python3 26_sh_solve.py WORKDIR VOL ; reads blocks_VOL.json, re2_VOL.tsv (enlarged third reading), optional fixes in council_scans/sh_1986_1990_corrections.csv
Writes WORKDIR/solved_VOL.json and prints the rows that still fail a check."""
import json, re, sys, csv, collections, difflib, itertools, os
W, v = sys.argv[1:3]; B = os.path.dirname(os.path.dirname(os.path.abspath(__file__))) + "/"
ref = {r["ags"][3:]: r["ags_name"] for r in csv.DictReader(open(B + "tidy/sh_councils_1974_1982.csv")) if r["election_year"] == "1982"}
for r in csv.DictReader(open(B + "council_scans/names_1990.csv")):
    if r["ags"][:2] == "01": ref.setdefault(r["ags"][3:], r["ags_name"])
RE = {}
def rd(f):
    if os.path.exists(f):
        for l in open(f):
            q = l.rstrip("\n").split("\t")
            if len(q) > 4: RE[int(q[1]), int(q[2]), int(q[3]), q[4]] = q[5] if len(q) > 5 else ""
for f in (f"{W}/rc_{v}.tsv", f"{W}/re2_{v}.tsv"): rd(f)
FIX = collections.defaultdict(dict); fp = B + "council_scans/sh_1986_1990_corrections.csv"
if os.path.exists(fp):
    for r in csv.DictReader(open(fp)):
        if r["volume"] == v: FIX[r["code"]][int(r["line"]), r["column"]] = r["value"]
rows = json.load(open(f"{W}/blocks_{v}.json")); byp = collections.defaultdict(list)
for b in rows: b["i"] = len(byp[b["page"]]); byp[b["page"]].append(b)
PART = {"S86": ["CDU","SPD","GRUENE","FDP","SSW","DKP","OEDP","WG","EB"], "S90": ["SPD","CDU","FDP","GRUENE","SSW","NPD","REP","DKP","ANDERE","WG"]}[v]
tr = str.maketrans("oOQCcDlI|!SBZ", "0000001111582")
norm = lambda s: re.sub("[^a-z]", "", s.lower().replace("ä","ae").replace("ö","oe").replace("ü","ue").replace("ß","ss").split(",")[0])
def keyinfo(b):
    out = []
    for s in "tv":
        t = [k[2] for k in sorted(b["key"]) if k[3] == s]; j = "".join(t[:3]).translate(tr); m = re.match(r"\D*(\d{2})\W*(\d{3})", j)
        out.append((m.group(1)+m.group(2) if m else "", norm(" ".join(t[2:]))))
    return out
def haskey(b): return any(sum(ch.isdigit() for ch in k[2].translate(tr)) >= 2 for k in b["key"])
pairs = []
pg = sorted(byp)
for p in pg[::2]:
    L, R = [b for b in byp[p] if haskey(b)], [b for b in byp.get(p+1, []) if haskey(b)]
    if len(L) == len(R): pairs += list(zip(L, R)); continue
    # align on the codes
    print("page", p, "rows", len(L), len(R)); used = set()
    for a in L:
        ca = {c for c, _ in keyinfo(a) if c}; m = [b for b in R if id(b) not in used and ca & {c for c, _ in keyinfo(b)}]
        if not m: m = [b for b in R if id(b) not in used and abs((b["y"]-R[0]["y"]) - (a["y"]-L[0]["y"])) < 45]
        if m: used.add(id(m[0]))
        pairs.append((a, m[0] if m else None))
# codes: monotone alignment of the rows with the list of municipalities
def sim(pr, c):
    s = 0
    for b in pr:
        if b:
            for code, nm in keyinfo(b):
                s += sum(x == y for x, y in zip(code, c))/5
                if nm and b["side"] == "L": s += 2*difflib.SequenceMatcher(None, nm, norm(ref[c])).ratio()
    return s
keys = [[k for k in keyinfo(a) + (keyinfo(b) if b else [])] for a, b in pairs]
kr = collections.OrderedDict()
def krs(i):
    c = collections.Counter(k[0][:2] for k in keys[i] if k[0]); return c.most_common(1)[0][0] if c else None
K = [krs(i) for i in range(len(pairs))]
for i in range(1, len(K)-1):
    if K[i] != K[i-1] and K[i] != K[i+1] and K[i] not in ("01", "02", "03", "04"): K[i] = K[i-1]
code = {}
for k in dict.fromkeys(K):
    I = [i for i, x in enumerate(K) if x == k]; cs = sorted(c for c in ref if c[:2] == k); n, m = len(I), len(cs)
    S = [[0]*(m+1) for _ in range(n+1)]; P = {}
    for a in range(n+1):
        for b in range(m+1):
            if a == b == 0: continue
            o = []
            if a and b: o.append((S[a-1][b-1] + sim(pairs[I[a-1]], cs[b-1]) - 2.2, "m"))
            if a: o.append((S[a-1][b], "r"))
            if b: o.append((S[a][b-1], "c"))
            S[a][b], P[a, b] = max(o)
    a, b = n, m
    while a or b:
        q = P[a, b]
        if q == "m": code[I[a-1]] = cs[b-1]; a -= 1; b -= 1
        elif q == "r": print("row without code", k, pairs[I[a-1]][0]["page"], keys[I[a-1]]); a -= 1
        else: print("municipality not in volume", cs[b-1], ref[cs[b-1]]); b -= 1
D = lambda s: re.sub(r"\D", "", s.translate(str.maketrans("oOQCDlI|!SB", "00000111158")))
def readings(b, k, c):
    d = b["cells"][k].get(c) if k < len(b["cells"]) else None
    o = [] if d is None else [d["t"], d["v"]]
    r = RE.get((b["page"], b["i"], k, c)); return [x for x in o + ([r] if r else []) if x], d
def cand(b, k, c, kind):
    R, d = readings(b, k, c); n = collections.Counter()
    for s in R:
        if kind == "abs":
            x = D(s)
            if x: n[int(x)] += 1
        elif kind == "pct":
            x = D(s)
            if len(x) >= 2 and int(x) <= 10000: n[int(x)/10] += 1
        else:
            t = re.sub(r"[^\d/]", "", s.translate(str.maketrans("oOQIl|!", "0001111")))
            m = re.fullmatch(r"(\d{1,2})/(\d{0,2})", t)
            if m and int(m[1]) <= 60: n[int(m[1]), int(m[2] or 0)] += 1
            else:
                t = t.replace("/", "1")
                for i in range(1, len(t)):
                    if t[i] in "17" and len(t[:i]) <= 2 and len(t[i+1:]) <= 2 and int(t[:i]) and int(t[i+1:] or 0) <= int(t[:i]): n[int(t[:i]), int(t[i+1:] or 0)] += .5
    if kind == "abs" and d is not None and d["h"] < 12 and set(n) <= {0, 1}: n = collections.Counter()   # a dash read as 1
    printed = d is not None and (d["h"] >= 12 or bool(n))
    return n, printed
def solve(cells, total, pcts, base, free=3):
    """cells: {name: Counter}, total: Counter or fixed number; returns the best assignment with sum(cells) = total"""
    names = list(cells); opts = []
    for c in names + ["_t"]:
        n = cells[c] if c != "_t" else total
        o = []
        for x, w in n.items():
            s = w
            o.append((x, s))
        opts.append(sorted(o, key=lambda z: -z[1])[:4] or ([(None, -1), (0, -.8)] if c != "_t" else [(None, -1)]))
    def score(vals, w, b):
        s = w
        for c, x in zip(names, vals):
            for q, wq in pcts.get(c, {}).items():
                if x is not None and b: s += (1.5 if fits(100*x/b, q) else -1)*min(wq, 2)/1.0
        return s
    best = None
    for tv, tw in opts[-1]:
        sp = [o for o in opts[:-1]]; size = 1
        for o in sp: size *= len(o) + 1
        # prune: rank the readings of each cell by agreement with its percentage
        sp2 = []
        for c, o in zip(names, sp):
            b = base if base != "_t" else tv
            g = sorted(o, key=lambda z: -(z[1] + sum((1.5 if z[0] is not None and b and fits(100*z[0]/b, q) else -1)*wq for q, wq in pcts.get(c, {}).items())))
            sp2.append(g[:3 if size < 5e5 else 2])
        for combo in itertools.islice(itertools.product(*sp2), 60000):
            vals = [x for x, _ in combo]; w = sum(y for _, y in combo) + tw
            miss = [i for i, x in enumerate(vals) if x is None]
            b = base if base != "_t" else tv
            tries = [(vals, tv, 0)]
            if tv is not None and len(miss) <= 1:
                if miss: r = tv - sum(x for x in vals if x is not None); tries = [(vals[:miss[0]] + [r] + vals[miss[0]+1:], tv, 0)] if r > 0 else []
                elif sum(vals) != tv:
                    for i in range(len(vals)):             # one misread cell replaced by the difference
                        r = tv - sum(vals) + vals[i]
                        if r > 0: tries.append((vals[:i] + [r] + vals[i+1:], tv, -1 - combo[i][1]))
            if tv is None and not miss: tries = [(vals, sum(vals), -1)]
            if tv is not None and not miss and sum(vals) != tv: tries.append((vals, sum(vals), -1 - tw))
            for vv, t, pen in tries:
                ok = None not in vv and sum(vv) == t
                s = score(vv, w + pen, b if base != "_t" else t) + (4 if ok else -4)
                if best is None or s > best[0]: best = (s, ok, dict(zip(names, vv)), t)
    return best or (-9, False, {c: None for c in names}, None)
def fits(p, q):
    z = str(round(q*10)); return abs(p - q) <= .0501 or (len(z) >= 3 and abs(p - int(z[:-2] + z[-1])/10) <= .0501)
out = []
for i, (a, b) in enumerate(pairs):
    c = code.get(i); o = dict(code=c, name=ref.get(c), pages=[a["page"], b["page"] if b else None], y=[a["y"], b["y"] if b else None], flags=[]); F = FIX.get(c, {}); out.append(o)
    if b is None: o["flags"].append("no right page row"); continue
    def get(bb, k, col, kind):
        if (k, col) in F:
            x = F[k, col]
            if x == "": return collections.Counter(), False
            val = tuple(int(z or 0) for z in x.split("/")) if "/" in x else (float(x.replace(",", ".")) if kind == "pct" else int(x)); return collections.Counter({val: 50}), True
        return cand(bb, k, col, kind)
    A = {x: get(a, 0, x, "abs") for x in ["elig","elig_ohne","elig_mit","voters","urn_ohne","urn_mit","postal","invalid"]}
    P = {x: get(a, 1, x, "pct")[0] for x in A}
    V = {x: get(b, 0, x, "abs") for x in ["valid"] + PART}; Q = {x: get(b, 1, x, "pct")[0] for x in V}
    def grp(names, tot, pc, base): return solve({n: s[n][0] for s in (A, V) for n in names if n in s and s[n][1]}, tot, pc, base)
    g1 = grp(["elig_ohne","elig_mit"], A["elig"][0], P, "_t"); elig = g1[3]
    g2 = grp(["urn_ohne","urn_mit","postal"], A["voters"][0], P, "_t"); vo = g2[3]
    g3 = grp(PART, V["valid"][0], Q, "_t"); g4v = g3[3]
    u = dict(elig=elig, **g1[2], voters=vo, **g2[2], valid=g4v, **g3[2])
    inv = A["invalid"]; u["invalid"] = 0 if not inv[1] else (max(inv[0], key=inv[0].get) if inv[0] else None)
    for nm, g in (("eligible", g1), ("voters", g2), ("parties", g3)):
        if not g[1]: o["flags"].append(nm + " sum")
    if vo is not None and g4v is not None:
        if u["invalid"] is None: u["invalid"] = vo - g4v
        if vo - g4v != u["invalid"]:
            if vo - g4v in inv[0] or any(fits(100*(vo-g4v)/vo, q) for q in P["invalid"]): u["invalid"] = vo - g4v
            else: o["flags"].append("voters != valid + invalid")
    for q, w in P["voters"].items():
        if w >= 2 and elig and vo and not fits(100*vo/elig, q): o["flags"].append("turnout %")
    for cols, pc, base in ((["elig_ohne","elig_mit"], P, elig), (["urn_ohne","urn_mit","postal","invalid"], P, vo), (PART, Q, g4v)):
        for x in cols:
            for q, w in pc[x].items():
                if w >= 2 and base and not fits(100*(u.get(x) or 0)/base, q): o["flags"].append(f"{x} {u.get(x)} != {q}%")
    o["votes"] = u; o["support"] = {x: max([s[x][0].get(u.get(x), 0) for s in (A, V) if x in s] or [0]) for x in u}
    for x in u:      # a cell with print in it must not end up as zero
        s_ = A.get(x) or V.get(x)
        if u[x] == 0 and s_ and s_[1] and x != "invalid" and (s_[0] or (P.get(x) or Q.get(x))): o["flags"].append(f"{x} printed but 0")
    for x in u:
        pc = P.get(x) or Q.get(x) or {}; ba = elig if x in ("elig_ohne", "elig_mit", "voters") else vo if x in A else g4v
        if u[x] and x not in ("elig",) and o["support"][x] < 1 and not any(ba and fits(100*u[x]/ba, q) for q in pc): o["flags"].append(f"{x} {u[x]} from the sum only")
    def weak(x):
        pc = P.get(x) or Q.get(x) or {}; ba = elig if x in ("elig_ohne", "elig_mit") else vo if x in A else g4v
        return (u.get(x) or 0) > 0 and o["support"][x] < 2 and not any(ba and fits(100*u[x]/ba, q) for q in pc)
    for cs in (["elig_ohne", "elig_mit"], ["urn_ohne", "urn_mit", "postal"], PART):
        wk = [x for x in cs if weak(x)]
        if len(wk) > 1: o["flags"].append("weak pair " + " ".join(wk))
    for k, nm in ((2, "seats"), (3, "women"))[:1 if v == "S86" else 2]:
        T = {x: get(b, k, x, "seat") for x in ["valid"] + PART}; tot = T["valid"]; pr = [x for x in PART if T[x][1]]
        if not tot[1] and not pr: o[nm] = None; continue
        cap = o["seats"] if nm == "women" and o["seats"] else None
        okc = lambda x, z: max(T.get(x, (0, 0))[0].values(), default=0) >= 50 if x in T and max(T[x][0].values(), default=0) >= 50 else not cap or (cap.get(x) and z[0] <= cap[x][0] and z[1] <= cap[x][1]) if cap and all(y is not None for y in cap.values()) else True
        op = [[(z, w) for z, w in T[x][0].most_common(4) if okc(x, z)] + [((0, 0), -.8 if T[x][0] else -.3)] + ([] if T[x][0] else [(None, -1)]) for x in pr]; tt = [(z, w) for z, w in tot[0].most_common(5) if okc("total", z)] or [(None, -1)]; best = None
        for combo in itertools.product(*op):
            for t, tw in tt:
                vals = [z for z, _ in combo]; w = sum(y for _, y in combo) + tw; miss = [j for j, z in enumerate(vals) if z is None]
                if t is not None and len(miss) == 1:
                    r = tuple(t[h] - sum(z[h] for z in vals if z) for h in (0, 1))
                    if r[0] > 0 and 0 <= r[1] <= r[0] and okc(pr[miss[0]], r): vals[miss[0]] = r
                tv = t if t is not None or None in vals else tuple(sum(z[h] for z in vals) for h in (0, 1))
                ok = None not in vals and tv is not None and all(sum(z[h] for z in vals) == tv[h] for h in (0, 1))
                ok0 = None not in vals and tv is not None and sum(z[0] for z in vals) == tv[0]
                s = w + (6 if ok else 3 if ok0 else -3)
                if best is None or s > best[0]: best = (s, ok, dict(zip(pr, vals)), tv, ok0)
        for x, z in best[2].items():
            if z == (0, 0) and T[x][0] and max(T[x][0].values()) >= 1: o["flags"].append(f"{nm} {x} read {dict(T[x][0])} but 0")
        o[nm] = dict(total=best[3], **{x: z for x, z in best[2].items() if z != (0, 0)})
        if not best[1]: o["flags"].append(f"{nm} sum" + (" (direct only)" if best[4] else ""))
    if o.get("seats") and o.get("women"):
        for x, z in o["women"].items():
            s = o["seats"].get(x)
            if z and (not s or z[0] > s[0] or z[1] > s[1]): o["flags"].append(f"women {x} > seats")
# rows the row reader missed, entered in full from the page image in the corrections file
have = {o["code"] for o in out}
for c in sorted(set(FIX) - have):
    F = FIX[c]; sv = lambda z: tuple(int(x) if x else 0 for x in z.split("/")) if z else None
    o = dict(code=c, name=ref.get(c), pages=None, y=None, flags=["entered by hand"], votes={x: int(z) for (ln, x), z in F.items() if ln == 0 and z},
             support={x: 9 for (ln, x), z in F.items() if ln == 0 and z})
    for ln, nm in ((2, "seats"), (3, "women")):
        T = {x: sv(z) for (l2, x), z in F.items() if l2 == ln and z}
        o[nm] = dict(total=T.pop("valid"), **T) if "valid" in T else None
    out.append(o); print("row entered by hand", c, ref.get(c))
out.sort(key=lambda o: o["code"] or "")
json.dump(out, open(f"{W}/solved_{v}.json", "w"), ensure_ascii=False)
n = collections.Counter(o["code"] for o in out); print(v, "rows", len(out), "flagged", sum(bool(o["flags"]) for o in out), "dup codes", [c for c, x in n.items() if x > 1])
if "-q" not in sys.argv:
    for o in out:
        if o["flags"]: print(o["code"], o["name"], o["pages"], o["flags"])
