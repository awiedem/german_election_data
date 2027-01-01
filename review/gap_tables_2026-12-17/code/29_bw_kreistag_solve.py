"""Baden-Wuerttemberg Kreistag election 1984: choose one value per cell from up to six readings (two scans x text layer, page OCR, enlarged cell OCR) so that the printed sums and percentages hold.
Usage: python3 29_bw_kreistag_solve.py WORKDIR ; reads rows_A.json, rows_B.json, optional re_A.tsv, re_B.tsv, optional fixes council_scans/bw_kreistag_1984_corrections.csv (row_id, line, column, value).
Writes WORKDIR/bw_solved.json and prints every check that still fails."""
import json, re, sys, os, csv, collections
W = sys.argv[1]; B = os.path.dirname(os.path.dirname(os.path.abspath(__file__))) + "/"
LC = ["pop", "elig", "voters", "invalid", "valid", "v_maj", "v_prop", "CDU", "SPD"]
RC = ["FDP", "GRUENE", "ANDERE", "GEM", "WG", "s_total", "s_maj", "s_prop", "s_CDU", "s_SPD", "s_FDP", "s_GRUENE", "s_ANDERE", "s_GEM", "s_WG"]
PARTY = ["CDU", "SPD", "FDP", "GRUENE", "ANDERE", "GEM", "WG"]; SP = ["s_" + p for p in PARTY]
LK = "115 116 117 118 119 125 126 127 128 135 136 215 216 225 226 235 236 237 315 316 317 325 326 327 335 336 337 415 416 417 425 426 435 436 437".split()
REG = {"11": "115 116 117 118 119", "12": "125 126 127 128", "13": "135 136", "21": "215 216", "22": "225 226", "23": "235 236 237",
       "31": "315 316 317", "32": "325 326 327", "33": "335 336 337", "41": "415 416 417", "42": "425 426", "43": "435 436 437"}
RE = {}
for v in "AB":
    f = f"{W}/re_{v}.tsv"
    if os.path.exists(f):
        for l in open(f):
            q = l.rstrip("\n").split("\t")
            if len(q) > 4: RE[v, int(q[1]), int(q[2]), int(q[3]), q[4]] = q[5] if len(q) > 5 else ""
rows = {v: json.load(open(f"{W}/rows_{v}.json")) for v in "AB"}
def spreads(v):
    by = collections.defaultdict(list)
    for r in rows[v]: by[r["page"]].append(r)
    ps = sorted(p for p in by if by[p][0]["side"] == "L"); out = []
    for p in ps:
        L, R = by[p], by[p+1]; assert len(L) == len(R), (v, p)
        out += list(zip(L, R))
    return out
SA, SB = spreads("A"), spreads("B"); assert len(SA) == len(SB)
tr = str.maketrans("oOQDlI|!SBZ", "00001111582")
def toks(s): return [re.sub(r"\D", "", t.translate(tr)) for t in s.split()] if s else []
def cand(pairs, line, col):
    """pairs = [(scan, row_dict)]; returns Counter value->support and whether any scan saw ink"""
    c = collections.Counter(); ink = 0
    for v, r in pairs:
        d = r["cells"][line].get(col)
        if d is None: continue
        ink += 1
        for s in (d["t"], d["v"], RE.get((v, r["page"], r["n"], line, col))):
            t = [x for x in toks(s) if x]
            if not t: continue
            if len(t) > 1: t = [max(t, key=len)]
            c[int(t[0])] += 1
    return c, ink
rx = lambda r: " ".join(r["label"]) 
G = lambda a, b: bool(re.search(r"leic|ertig|uertig|Stin|Stia", rx(a) + " " + rx(b)))
# row types: G = Gleichwertige Stimmen, T = a total row (followed by a G row), W = Wahlkreis
N = len(SA); isg = [G(SA[i][0], SB[i][0]) for i in range(N)]
typ = ["G" if isg[i] else ("T" if i+1 < N and isg[i+1] else "W") for i in range(N)]
# codes
code = [None]*N; lk = iter(LK); cur = None; wk = 0; tot_run = []
regs = iter(REG); rbs = iter("1234"); pend_reg = None
lk_done = []; reg_done = []
for i in range(N):
    if typ[i] == "W":
        if cur is None or (i and typ[i-1] != "W" and code[i-1] != None and code[i-1][:3] == cur and len(code[i-1]) == 3 and False): pass
        if i == 0 or typ[i-1] == "G": cur = next(lk); wk = 0
        wk += 1; code[i] = f"{cur}{200+wk}"
    elif typ[i] == "T":
        prev = [c for c in code[:i] if c and typ[code.index(c)] == "T"]
        if typ[i-1] == "W": code[i] = cur; lk_done.append(cur)
        else:
            last = code[i-2]
            if len(last) == 3 and last != "000":
                r = [k for k, s in REG.items() if last in s.split()][0]; code[i] = r
            elif len(last) == 2:
                code[i] = {"13": "1", "23": "2", "33": "3", "43": "4"}.get(last)
            elif len(last) == 1: code[i] = "000" if last == "4" else None
    else: code[i] = code[i-1] + "G" if code[i-1] else None
print("rows", N, collections.Counter(typ), "Landkreise", len(lk_done), "unassigned", [i for i in range(N) if code[i] is None])
# keys printed on the right page, as a check of the assignment
bad = []
for i in range(N):
    if typ[i] == "G": continue
    k = "".join(SA[i][1]["key"][:2] + SB[i][1]["key"][:2]); c = code[i]
    if c and len(c) == 6 and (c[:3] not in k and c[3:] not in k): bad.append((c, SA[i][1]["key"], SB[i][1]["key"]))
print("code vs printed key disagreements", len(bad), bad[:12])
# variables
V = {}
for i in range(N):
    for line in (0, 1):
        for side, cols in ((0, LC), (1, RC)):
            for c in cols:
                cc, ink = cand([("A", SA[i][side]), ("B", SB[i][side])], line, c)
                V[i, line, c] = dict(c=cc, ink=ink)
FIX = {}; fp = B + "council_scans/bw_kreistag_1984_corrections.csv"
if os.path.exists(fp):
    for r in csv.DictReader(open(fp)): FIX[r["row_id"], int(r["line"]), r["column"]] = int(r["value"]) if r["value"] != "" else 0
val = {}
for k, d in V.items():
    if (code[k[0]], k[1], k[2]) in FIX: val[k] = FIX[code[k[0]], k[1], k[2]]; d["fixed"] = 1
    elif d["c"]: val[k] = d["c"].most_common(1)[0][0]
    else: val[k] = 0
# equations: (name, lhs key, [rhs keys]) meaning lhs == sum(rhs)
EQ = []
def add(nm, l, r): EQ.append((nm, l, r))
for i in range(N):
    if typ[i] == "G":
        add("G parties", (i, 0, "valid"), [(i, 0, p) for p in PARTY]); continue
    add("valid=maj+prop", (i, 0, "valid"), [(i, 0, "v_maj"), (i, 0, "v_prop")])
    add("prop=parties", (i, 0, "v_prop"), [(i, 0, p) for p in PARTY])
    for ln in (0, 1):
        add(f"seats total L{ln}", (i, ln, "s_total"), [(i, ln, "s_maj"), (i, ln, "s_prop")])
        add(f"seats parties L{ln}", (i, ln, "s_prop"), [(i, ln, s) for s in SP])
idx = {c: i for i, c in enumerate(code) if c}
COLS = ["valid", "v_maj", "v_prop"] + PARTY
for c in lk_done:
    ws = [i for i in range(N) if typ[i] == "W" and code[i][:3] == c]
    for col in COLS + ["s_total", "s_maj", "s_prop"] + SP:
        for ln in ((0, 1) if col.startswith("s_") else (0,)):
            add(f"LK sum {col} L{ln}", (idx[c], ln, col), [(w, ln, col) for w in ws])
up = dict(REG); up.update({"1": "11 12 13", "2": "21 22 23", "3": "31 32 33", "4": "41 42 43", "000": "1 2 3 4"})
for c, s in up.items():
    if c not in idx: print("missing total row", c); continue
    ch = [idx[x] for x in s.split() if x in idx]
    for col in ["pop", "elig", "voters", "invalid"] + COLS + ["s_total", "s_maj", "s_prop"] + SP:
        for ln in ((0, 1) if col.startswith("s_") else (0,)):
            add(f"sum {col} L{ln}", (idx[c], ln, col), [(x, ln, col) for x in ch])
    if c + "G" in idx:
        for col in ["valid"] + PARTY: add(f"G sum {col}", (idx[c+"G"], 0, col), [(idx[x+"G"], 0, col) for x in s.split()])
# percentage checks: (votes key, pct key, base key)
PC = []
for i in range(N):
    for p in PARTY: PC.append(((i, 0, p), (i, 1, p), (i, 0, "valid")))
    if typ[i] == "T": PC += [((i, 0, "voters"), (i, 1, "voters"), (i, 0, "elig")), ((i, 0, "invalid"), (i, 1, "invalid"), (i, 0, "voters"))]
def pct_ok(pc):
    a, p, b = (val[k] for k in pc)
    if not V[pc[1]]["ink"] and not V[pc[1]]["c"]: return None
    if not b: return None
    return abs(round(1000*a/b) - p) <= 1
def eq_ok(e, tol=0): return abs(val[e[1]] - sum(val[k] for k in e[2])) <= tol
def tolf(e): return 2 if e[0].startswith("G sum") else 0
inv = collections.defaultdict(list)
for j, e in enumerate(EQ):
    for k in [e[1]] + e[2]: inv[k].append(("e", j))
for j, pc in enumerate(PC):
    for k in pc: inv[k].append(("p", j))
def local(k):
    s = 0
    for t, j in inv[k]:
        if t == "e": s += 3*(not eq_ok(EQ[j], tolf(EQ[j])))
        else: s += 1*(pct_ok(PC[j]) is False)
    return s
derived = {}
def score(k, x):
    d = V[k]; return d["c"].get(x, 0) + (0.3 if x == 0 and not d["ink"] else 0)
for it in range(30):
    ch = 0
    bad = [e for e in EQ if not eq_ok(e, tolf(e))]
    for e in bad:
        if eq_ok(e, tolf(e)): continue
        best = None
        for k in [e[1]] + e[2]:
            if V[k].get("fixed"): continue
            need = sum(val[q] for q in e[2]) if k == e[1] else val[e[1]] - sum(val[q] for q in e[2] if q != k)
            opts = set(V[k]["c"]) | ({need} if need >= 0 else set())
            old = val[k]; b0 = local(k); s0 = score(k, old)
            for x in opts:
                if x == old: continue
                val[k] = x; b1 = local(k); gain = (b0 - b1)*10 + score(k, x) - s0 - (1.5 if x not in V[k]["c"] else 0)
                if b1 < b0 and (best is None or gain > best[0]): best = (gain, k, x)
            val[k] = old
        if best: val[best[1]] = best[2]; ch += 1; derived[best[1]] = best[2] not in V[best[1]]["c"]
    # percentages: a party vote with no fitting reading but a printed percentage
    if not ch: break
fails = [e for e in EQ if not eq_ok(e, tolf(e))]; pf = [pc for pc in PC if pct_ok(pc) is False]
print("iterations", it, "equations", len(EQ), "failing", len(fails), "pct checks", len(PC), "failing", len(pf), "values from a sum only", sum(derived.values()))
for e in fails[:60]: print("EQ", code[e[1][0]], e[0], val[e[1]], "vs", sum(val[k] for k in e[2]), [val[k] for k in e[2]])
for pc in pf[:40]: print("PCT", code[pc[0][0]], pc[0][2], val[pc[0]], val[pc[1]], val[pc[2]], dict(V[pc[0]]["c"]))
weak = [k for k, d in V.items() if val[k] and sum(d["c"].values()) and d["c"].get(val[k], 0) < 2 and not derived.get(k)]
print("cells resting on one reading", len(weak))
out = []
for i in range(N):
    nm = [" ".join(SA[i][0]["name"]), " ".join(SB[i][0]["name"])] if typ[i] == "W" else [" ".join(SA[i][0]["label"]), " ".join(SB[i][0]["label"])]
    out.append(dict(row_id=code[i], type=typ[i], page_A=SA[i][0]["page"], n=SA[i][0]["n"], name_ocr=nm,
                    values={c: val[i, 0, c] for c in LC + RC}, line1={c: val[i, 1, c] for c in LC + RC},
                    from_sum=[k[2] + f"L{k[1]}" for k in derived if k[0] == i and derived[k]],
                    weak=[k[2] + f"L{k[1]}" for k in weak if k[0] == i]))
json.dump(out, open(f"{W}/bw_solved.json", "w"), ensure_ascii=False, indent=0)
