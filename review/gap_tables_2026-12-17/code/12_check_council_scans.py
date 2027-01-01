"""Checks the model readings of the council tables. Two independent checks:
(1) arithmetic: votes, seats and percentages printed in the table must fit together (uses facing pages jointly);
(2) position: each number must stand where its column stands on the page (number positions from tesseract, column positions learned from all pages).
With several readings of a page (first Haiku, second Haiku, Sonnet) each row takes the reading, or the cell-by-cell combination of readings, that passes all tests.
Usage: python3 code/12_check_council_scans.py DIR [MODELDIR ...]   Writes checks.pkl, flagged_pages.csv."""
import collections, glob, itertools, json, os, pickle, re, sys
import numpy as np
DIR, MODELS = sys.argv[1], sys.argv[2:] or ["haiku"]
H = os.path.dirname(os.path.abspath(__file__)); s7 = open(f"{H}/07_vision_pilot.py").read(); s8 = open(f"{H}/08_score_vision_pilot.py").read()
ns = {"re": re, "collections": collections}; exec(s7[s7.index("COL = {"):s7.index("PAGES = [")], ns); COL = ns["COL"]
exec(s8[s8.index("def parse(d):"):s8.index("D = [json.load")], ns); exec(s8[s8.index("ID = {"):s8.index("res = collections")], ns); parse, ID, PCT = ns["parse"], ns["ID"], ns["PCT"]
dig = lambda s: re.sub(r"\D", "", s); num = lambda s: int(re.sub(r"\D.*", "", s) or 0) if s else 0
P = {}
for m in MODELS:
    for f in glob.glob(f"{DIR}/{m}/*.json"):
        d = json.load(open(f)); d["text"] = re.sub(r"(?m)^(\d{3})\|(abs|pct|seats)\|(\d{3})\|", r"\1\3|\2||", d["text"]); P[d["file"], d["page"], m] = (d["layout"], parse(d)[0], d)
# codes: SH 1978/82 sometimes printed with a leading zero; BW 1980/84 pages where the model left out the district prefix take it from the neighbouring pages
pre = collections.defaultdict(collections.Counter)
for (f, p, m), (lay, R, _) in P.items(): pre[f, p].update(c[:3] if "_bw_" in f else c[-5:-3] for c, l, k in R if len(c) == 9 or "_sh_" in f and len(c) in (5, 6) and c[-3:] != "000")
def code(f, p, c):
    if f == "C19_sh_kw_1974":      # key numbers restart in every Kreis, in the fixed order 51, 53 ... 62; page -> first page with the new Kreis
        KR = {15: 51, 23: 53, 32: 54, 42: 55, 45: 56, 48: 57, 54: 58, 65: 59, 75: 60, 81: 61, 89: 62}; n = int(c or 0); b = max(q for q in KR if q <= p)
        if p == 15 and c[:1] == "0": return f"0{n}000"
        return f"{KR[b] if p != b or p == 15 or n < 44 else {53: 51}.get(KR[b], KR[b] - 1)}{n:03d}"
    if "_sh_" in f:
        if len(c) == 6 and c[0] == "0": return c[1:]
        if len(c) == 3 and not re.fullmatch(r"0(01|02|03|04|5\d|6[0-2])", c) or len(c) == 3 and len({x[0] for m in MODELS if (f, p, m) in P for x in P[f, p, m][1] if len(x[0]) == 3}) > 8:
            n = sum((pre[f, q] for q in (p, p - 1, p + 1)), collections.Counter()).most_common(1)
            if n: return n[0][0] + c
        return c
    if ("1980" in f or "1984" in f) and len(c) == 6 and not (c + "000") in {x[0] for m in MODELS if (f, p, m) in P for x in P[f, p, m][1]}:
        n = sum((pre[f, q] for q in (p, p - 1, p + 1)), collections.Counter()).most_common(1)
        if n: return c + "000" if c[:3] == n[0][0] else n[0][0] + c
    return c
P = {k: (lay, {(code(k[0], k[1], c), l, x): v for (c, l, x), v in R.items() if re.search(r"\d", v) and not ("_bw_" in k[0] and len(c) == 9 and c[0] == "0")}, d) for k, (lay, R, d) in P.items()}
for k, (lay, R, _) in P.items():      # SH 1974: some readings glue the seats to the percentage printed above them (98,0 and 9 -> 98,09)
    if lay != "sh74": continue
    for (c, l, x), v in list(R.items()):
        g = re.fullmatch(r"(\d{1,3},\d)(\d{1,2})", v)
        if l == "pct" and g: R[c, l, x] = g[1]; R.setdefault((c, "seats", x), g[2])
# ---- number positions ----
def tokens(f, p):
    fn = f"{DIR}/tsv/{f}_{p}.tsv"
    if not os.path.exists(fn): return []
    W = [l.split("\t") for l in open(fn).read().splitlines()[1:]]; W = [(int(w[6]), int(w[7]) + int(w[9]) / 2, int(w[6]) + int(w[8]), w[11]) for w in W if len(w) > 11 and dig(w[11])]
    W.sort(key=lambda w: w[0]); out = [(r, y, dig(s)) for l, y, r, s in W]
    for i, a in enumerate(W):        # thousands printed with a space: also offer the joined number
        for b in W[i + 1:]:
            if abs(a[1] - b[1]) < 8 and 4 < b[0] - a[2] < 26: out.append((b[2], b[1], dig(a[3]) + dig(b[3])))
    return out
_t = {k[:2]: None for k in P}; _t = {k: tokens(*k) for k in _t}; TK = {k: _t[k[:2]] for k in P}
def unique(k):
    lay, R, _ = P[k]; c = collections.Counter(dig(v) for v in R.values()); t = collections.defaultdict(list); [t[w[2]].append(w) for w in TK[k]]
    return [(key, *t[dig(v)][0][:2]) for key, v in R.items() if len(dig(v)) >= 3 and c[dig(v)] == 1 and len(t[dig(v)]) == 1]
UQ = {k: unique(k) for k in P}; T = {}
for lay in {v[0] for v in P.values()}:
    X = collections.defaultdict(list); [X[key[2]].append(x) for k in P if P[k][0] == lay for key, x, y in UQ[k]]
    T[lay] = {c: float(np.median(x)) for c, x in X.items() if len(x) > 4}
def fit(k, pts):
    t = T[P[k][0]]; A = [(1, t[key[2]], y, x) for key, x, y in pts if key[2] in t]
    if len(A) < 6: return None
    A = np.array(A); b = np.array([np.median(A[:, 3] - A[:, 1]), 1, 0.0])
    for lim in (60, 40, 25, 18):
        r = np.abs(A[:, :3] @ b - A[:, 3]); g = A[r < lim]
        if len(g) < 6: return None
        # ridge towards scale 1 and no tilt, so that a few numbers cannot bend the fit
        D = np.diag([0, 3e5, 3e6]); b = np.linalg.solve(g[:, :3].T @ g[:, :3] + D, g[:, :3].T @ g[:, 3] + D @ np.array([0, 1, 0]))
    return b
def rows(k):
    """y position of every printed line (code, line), corrected for page tilt."""
    pts = UQ[k]; by = collections.defaultdict(list); [by[key[:2]].append((x, y)) for key, x, y in pts]
    s = [(a[1] - b[1]) / (a[0] - b[0]) for v in by.values() for a in v for b in v if a[0] - b[0] > 300 and abs(a[1] - b[1]) < 40]; s = float(np.median(s)) if s else 0
    return {r: float(np.median([y - s * x for x, y in v])) for r, v in by.items()}, s
RW = {k: rows(k) for k in P}; F = {}
for it in range(3):
    S = collections.defaultdict(lambda: collections.defaultdict(list))
    for k, (lay, R, _) in P.items():
        b = F[k] = fit(k, UQ[k])
        if b is None: continue
        for key, x, y in UQ[k]: S[lay][key[2]].append((x - b[0] - b[2] * y) / b[1])
        Y, s = RW[k]; per = collections.defaultdict(dict); [per[key[:2]].__setitem__(key[2], dig(v)) for key, v in R.items()]
        for r, y in Y.items():       # short numbers (seats): use those that occur once in the printed line
            band = [w for w in TK[k] if abs(w[1] - s * w[0] - y) < 11]; n = collections.Counter(w[2] for w in band); m = collections.Counter(per[r].values())
            for c, v in per[r].items():
                if len(v) < 3 and m[v] == 1 and n[v] == 1: x = next(w[0] for w in band if w[2] == v); S[lay][c].append((x - b[0] - b[2] * y) / b[1])
    for lay in S: T[lay] = {c: float(np.median(x)) for c, x in S[lay].items() if len(x) > 4}
    # columns the models mislabel too often to learn from them; set from the evenly spaced printed headings
    if "bw84R" in T: T["bw84R"]["22"] = (T["bw84R"]["21"] + T["bw84R"]["23"]) / 2
    if "sh74" in T: T["sh74"].update(GPD=(T["sh74"]["DKP"] + T["sh74"]["Waehlergruppen"]) / 2, Einzelbewerber=T["sh74"]["Waehlergruppen"] + 120)
bad = collections.defaultdict(list); chk = collections.Counter(); OK = set(); extra = collections.defaultdict(list)
for k, (lay, R, _) in P.items():
    b = F[k]
    if b is None: chk[lay, "page not fitted"] += 1; continue
    t = T[lay]; cs = list(t); cx = np.array([t[c] for c in cs]); Y, s = RW[k]; col = lambda x, y: cs[int(np.abs((x - b[0] - b[2] * y) / b[1] - cx).argmin())]; off = lambda x, y: float(np.abs((x - b[0] - b[2] * y) / b[1] - cx).min())
    per = collections.defaultdict(dict); [per[key[:2]].__setitem__(key[2], v) for key, v in R.items()]
    for r, cells in per.items():
        y = Y.get(r); chk[lay, "cells"] += len(cells)
        if y is None: continue
        band = [w for w in TK[k] if abs(w[1] - s * w[0] - y) < 11]; have = collections.defaultdict(set); [have[w[2]].add(col(w[0], w[1])) for w in band if off(w[0], w[1]) < 30]
        for c, v in cells.items():
            h = have.get(dig(v))
            if not h: continue
            chk[lay, "compared"] += 1
            if c in h: OK.add((*k, *r, c)); continue
            free = {x for x in h if dig(cells.get(x, "")) != dig(v)}
            here = any(col(w[0], w[1]) == c and off(w[0], w[1]) < 20 for w in band)   # something else is read at the claimed place: OCR slip, the sums decide
            if free and not here: bad[k].append((*r, c, v, sorted(free)))
        for w in band:               # printed numbers the model left out
            c = col(w[0], w[1])
            if off(w[0], w[1]) < 15 and c not in cells and len(w[2]) >= 2 and not any(w[2] in dig(v) for v in cells.values()): extra[k].append((*r, c, w[2]))
# ---- arithmetic, facing pages joined ----
def test(f, u):
    v = lambda c, l="abs": num(u.get((l, c), "")); tests = []
    if "_bw_" in f:
        yr = f.split("_")[3][2:]
        full = {"75": "1 2 3 7 16", "80": "1 2 3 4 6 15", "84": "1 2 3 5 15"}[yr].split()      # cells every municipality row has; mandatory only when both pages are there
        if ("abs", full[0]) in u and ("abs", full[-1]) in u: tests.append(("complete", all(v(x) for x in full)))
        for a, b in ID[yr]:
            b = b.split()
            if v(a) or any(v(x) for x in b): tests.append((f"{a} = {'+'.join(b)}", v(a) == sum(v(x) for x in b)))
        for a, b in PCT[yr]:
            p = u.get(("pct", a), "")
            if re.fullmatch(r"\d+,\d", p) and v(b): tests.append((f"pct {a}/{b}", abs(v(a) / v(b) * 100 - float(p.replace(",", "."))) <= .0501))
    else:
        noc = v("eligible") < 70 and not any(l == "seats" for l, c in u)      # no seats and a few dozen voters: citizens' assembly instead of a council
        tests.append(("complete", bool(v("eligible") and v("voters") and v("valid") and (v("valid", "seats") or noc))))
        yr = f[-2:]; par = [c for c in COL[{"74": "sh74", "78": "sh78R", "82": "sh82R"}[yr]][0] if c not in ("eligible", "voters", "invalid", "valid")]
        if any(("abs", p) in u for p in par):
            tests += [("valid = parties", v("valid") == sum(v(p) for p in par)), ("seats", v("valid", "seats") == sum(v(p, "seats") for p in par))]
            for p in par:
                q = u.get(("pct", p), "")
                if re.fullmatch(r"\d+,\d", q) and v("valid"): tests.append((f"pct {p}", abs(v(p) / v("valid") * 100 - float(q.replace(",", "."))) <= .0501))
        if ("abs", "voters") in u and ("abs", "valid") in u: tests.append(("voters = valid+invalid", v("voters") == v("valid") + v("invalid")))
        if ("abs", "ohne_Wahlschein") in u: tests.append(("eligible = ohne+mit", v("eligible") == v("ohne_Wahlschein") + v("mit_Wahlschein")))
    return tests
CD = collections.defaultdict(lambda: collections.defaultdict(list)); side = collections.defaultdict(set)   # row -> page -> [(reading, cells)]
for k, (lay, R, _) in P.items():
    f, p, m = k; pair = p if lay.endswith(("L", "74")) else p - 1; side[f, pair].add(p); per = collections.defaultdict(dict); [per[key[0]].__setitem__(key[1:], x) for key, x in R.items()]
    for code, c in per.items(): CD[f, pair, code][p].append((m, c))
RES = {}; MAXC = 3000
for (f, pair, code), pg in CD.items():
    best = None
    for combo in itertools.product(*[pg[p] for p in sorted(pg)]):
        u = {}; [u.update(c) for m, c in combo]; t = test(f, u)
        pb = [b for p, (m, c) in zip(sorted(pg), combo) for b in bad.get((f, p, m), []) if b[0] == code]
        conf = sum((f, p, m, code, *x) in OK for p, (m, c) in zip(sorted(pg), combo) for x in c)      # cells confirmed by their place on the page
        votes = sum(sum(c2.get(x) == y for m2, c2 in pg[p]) for p, (m, c) in zip(sorted(pg), combo) for x, y in c.items())
        sc = (bool([n for n, o in t if not o]) or bool(pb), sum(not o for n, o in t) + len(pb), -conf, -votes)
        if best is None or sc < best[0]: best = (sc, u, t, pb, "+".join(m for m, c in combo))
    sc, u, t, pb, how = best
    if sc[0] and max(len(x) for x in pg.values()) > 1:      # combine single cells of the readings
        opt = collections.defaultdict(list); wrong = {(p, m): {b[1:3] for b in bad.get((f, p, m), []) if b[0] == code} for p in pg for m, c in pg[p]}
        for p in pg:
            for key in {x for m, c in pg[p] for x in c}:
                for m, c in pg[p]:
                    x = c.get(key, "") if key not in wrong[p, m] else ""
                    if x not in opt[key]: opt[key].append(x)
        pg_of = {x: p for p in pg for m, c in pg[p] for x in c}
        var = [k for k in opt if len(opt[k]) > 1]; n = int(np.prod([len(opt[k]) for k in var], dtype=float)) if var else 0; good = []
        if 0 < n <= MAXC:
            for ch in itertools.product(*[opt[k] for k in var]):
                w = {k: v[0] for k, v in opt.items() if v[0]}; [w.__setitem__(k, x) if x else w.pop(k, None) for k, x in zip(var, ch)]
                tt = test(f, w)
                if all(o for _, o in tt): good.append((sum((f, pg_of[k], m, code, *k) in OK and x == dict(c2).get(k) for k, x in w.items() for m, c2 in pg[pg_of[k]]), w, tt))
        if good: _, u, t = max(good, key=lambda g: g[0]); pb = []; how = "combined cells" if len(good) == 1 else f"combined cells, {len(good)} solutions"
    need = len(code) == 6 if "_bw_gr_1975" in f else len(code) == 5 if "_sh_" in f else len(code) == 9 and code.endswith("000")
    alt = []          # other complete readings that also pass but differ
    for combo in itertools.product(*[pg[p] for p in sorted(pg)]):
        w = {}; [w.update(c) for m, c in combo]
        if w != u and all(o for _, o in test(f, w)) and not any(b[0] == code for p, (m, c) in zip(sorted(pg), combo) for b in bad.get((f, p, m), [])): alt.append({k: (u.get(k), w.get(k)) for k in set(u) | set(w) if u.get(k) != w.get(k)})
    RES[f, pair, code] = dict(u=u, fail=[n for n, o in t if not o], n=len(t), pos=pb, need=need, pages=sorted(pg), both=len(pg) == len(side[f, pair]), how=how, alt=alt, nread=max(len(x) for x in pg.values()))
pickle.dump((dict(RES), dict(bad), dict(extra), T, {k: (v if v is None else list(v)) for k, v in F.items()}, {k: (v[0], v[1]) for k, v in RW.items()}), open(f"{DIR}/checks.pkl", "wb"))
for lay in sorted(T): print(lay, "cells", chk[lay, "cells"], "position compared", chk[lay, "compared"], "pages not fitted", chk[lay, "page not fitted"], "wrong column", sum(len(b) for k, b in bad.items() if P[k][0] == lay))
fl = collections.defaultdict(set); G = collections.defaultdict(collections.Counter)
for (f, pair, code), r in RES.items():
    g = G[f]
    if not r["need"]: g["other rows"] += 1; g["other rows failing"] += bool(r["fail"] or r["pos"]); continue
    g["rows needed"] += 1; g["sum fails"] += bool(r["fail"]); g["position only"] += bool(r["pos"] and not r["fail"]); g["no test"] += r["n"] == 0; g["combined cells"] += r["how"].startswith("combined"); g["two readings pass but differ"] += bool(r["alt"]) and not r["fail"] and not r["pos"]; g["one side only"] += not r["both"]
    if r["fail"] or r["pos"] or not r["both"]:
        for p in (side[f, pair] if r["fail"] or not r["both"] else set(r["pages"])): fl[f, p].add(code)
for f in sorted(G): print(f, dict(G[f]))
for k, (lay, R, d) in P.items():
    if d["finish"] != "stop" or len(R) < 5: print("short or cut page", k, d["finish"], len(R))
open(f"{DIR}/flagged_pages.csv", "w").writelines(f"{f},{p},{len(c)}\n" for (f, p), c in sorted(fl.items())); print("flagged pages", len(fl), "of", len(_t))
