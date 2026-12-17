"""Scores the vision pilot: arithmetic identities per unit, pct vs counts, agreement with the other models per cell."""
import collections, glob, importlib.util, json, re, sys
OUT = sys.argv[1]; src = open("code/07_vision_pilot.py").read(); ns = {}
exec(src[src.index("COL = {"):src.index("PAGES = [")], ns); COL = ns["COL"]
def parse(d):
    """Reads code|line|name|label=value;... Repairs two format slips, same rule for every model:
    a missing line label (decimals or parentheses = pct) and, for 1980/84, a code without district prefix or 000 suffix."""
    cols = COL[d["layout"]][0]; rows = []; bad = 0
    for l in d["text"].splitlines():
        l = re.sub(r"\b(code|line|name)=", "", l); c = [x.strip() for x in l.strip().strip("|").split("|")]
        cells = [x.split("=", 1) for x in ";".join(c[1:]).split(";") if "=" in x]
        cells = [(k.strip(), re.sub(r"[ *]", "", v).replace(".", ",")) for k, v in cells]
        if not cells: continue
        bad += sum(k not in cols for k, v in cells)
        cells = [(k, v) for k, v in cells if k in cols and v not in ("", "-", "–") and len(re.sub(r"\D", "", v)) < 9]
        line = next((x for x in c if x in ("abs", "pct", "seats")), None)
        if line is None: line = "pct" if any(re.search(r"[,(]", v) for k, v in cells) else "abs"; bad += 1
        rows.append((re.sub(r"\D", "", c[0]), line, cells))
    if d["layout"][:4] in ("bw80", "bw84"):
        pre = collections.Counter(r[0][:3] for r in rows if len(r[0]) == 9).most_common(1); pre = pre[0][0] if pre else ""
        full = {r[0] for r in rows}
        fix = lambda c: c if len(c) != 6 else c + "000" if c[:3] == pre else pre + c
        rows = [(fix(c), l, v) for c, l, v in rows if not (len(c) == 6 and c + "000" in full)]
    return {(c, l, k): v for c, l, cells in rows for k, v in cells}, bad
D = [json.load(open(f)) for f in glob.glob(OUT + "/*.json")]; P = {}; B = collections.Counter()
for d in D: r, b = parse(d); P[d["model"], d["file"], d["page"]] = (d["layout"], r); B[d["model"]] += b
models = sorted(m for m, n in collections.Counter(d["model"] for d in D).items() if n == 20); pages = sorted({(d["file"], d["page"]) for d in D})
num = lambda x: int(re.sub(r"\D.*", "", x) or 0) if x else 0
ID = {"75": [("2", "3 4"), ("3", "5 6"), ("7", "8 9"), ("9", "10 11 12 13 14 15"), ("16", "17 18"), ("18", "19 20 21 22 23 24")],
      "80": [("6", "7 8"), ("8", "9 10 11 12 13 14"), ("15", "16 17"), ("17", "18 19 20 21 22 23")],
      "84": [("5", "6 7"), ("7", "8 9 10 11 12 13 14"), ("15", "16 17"), ("17", "18 19 20 21 22 23 24")]}
PCT = {"75": [(c, "9") for c in "10 11 12 13 14 15".split()] + [("2", "1"), ("3", "2"), ("4", "2"), ("5", "3"), ("6", "3")],
       "80": [(c, "8") for c in "9 10 11 12 13 14".split()] + [("4", "3"), ("5", "4")], "84": [(c, "7") for c in "8 9 10 11 12 13 14".split()] + [("3", "2"), ("4", "3")]}
res = collections.defaultdict(collections.Counter); ex = collections.defaultdict(list)
vote = {}; UN = collections.defaultdict(dict)
for pg in pages:
    keys = set().union(*[P[m, *pg][1] for m in models if (m, *pg) in P])
    for k in keys:
        c = collections.Counter(P[m, *pg][1].get(k, "") for m in models if (m, *pg) in P); vote[pg, k] = c
for m in models:
    for pg in pages:
        lay, R = P[m, *pg]; g = lay[:2] if lay[:2] == "sh" else lay[2:4]
        for (pp, k), c in vote.items():
            if pp != pg: continue
            mine = R.get(k, ""); oth = c.copy(); oth[mine] -= 1; top, n = oth.most_common(1)[0]
            if n >= 4 and (top or mine):
                res[m]["cells"] += 1; res[m]["agree"] += mine == top; res[m, lay]["cells"] += 1; res[m, lay]["agree"] += mine == top
                if mine != top: ex[m].append((pg, k, mine, top))
    U = collections.defaultdict(dict)   # (file, pair, code) -> merged cells of both facing pages
    for pg in pages:
        lay, R = P[m, *pg]; pair = pg[1] if lay.endswith(("L", "4")) else pg[1] - 1
        for (code, line, col), x in R.items(): U[pg[0], pair, code, lay[:4]][line, col] = x
    for (f, pair, code, lay), u in U.items():
        v = lambda c, l="abs": num(u.get((l, c), "")); tests = []
        if lay[:2] == "bw":
            for a, b in ID[lay[2:]]: 
                if v(a) or any(v(x) for x in b.split()): tests.append(v(a) == sum(v(x) for x in b.split()))
            for a, b in PCT[lay[2:]]:
                p = u.get(("pct", a), "")
                if re.fullmatch(r"\d+,\d", p) and v(b): tests.append(abs(v(a) / v(b) * 100 - float(p.replace(",", "."))) <= .0501)
        else:
            par = [c for c in {"sh74": COL["sh74"][0], "sh78": COL["sh78R"][0], "sh82": COL["sh82R"][0]}[lay] if c not in ("eligible", "voters", "invalid", "valid")]
            if any(("abs", p) in u for p in par):
                tests.append(v("valid") == sum(v(p) for p in par)); tests.append(v("valid", "seats") == sum(v(p, "seats") for p in par))
                for p in par:
                    q = u.get(("pct", p), "")
                    if re.fullmatch(r"\d+,\d", q) and v("valid"): tests.append(abs(v(p) / v("valid") * 100 - float(q.replace(",", "."))) <= .0501)
            if ("abs", "voters") in u and ("abs", "valid") in u: tests.append(v("voters") == v("valid") + v("invalid"))
            if ("abs", "ohne_Wahlschein") in u: tests.append(v("eligible") == v("ohne_Wahlschein") + v("mit_Wahlschein"))
        if tests: UN[m][f, pair, code] = (all(tests), {k: x for k, x in u.items() if x})
        if tests: res[m]["units"] += 1; res[m]["units_ok"] += all(tests); res[m]["tests"] += len(tests); res[m]["tests_ok"] += sum(tests)
        if tests and not all(tests): res[m, "fail"][f, pair] += 1
cost = collections.Counter(); [cost.update({d["model"]: d["cost"]}) for d in D]
print(f"{'model':32s} cells agree | units all-checks-ok | single tests ok | malformed | $/page | $ for 1,521 pages")
for m in sorted(models, key=lambda m: -res[m]["units_ok"] / res[m]["units"]):
    r = res[m]; print(f"{m:32s} {r['agree']/r['cells']:.4f} ({r['cells']}) | {r['units_ok']}/{r['units']} = {r['units_ok']/r['units']:.3f} | {r['tests_ok']/r['tests']:.4f} | {B[m]} | {cost[m]/20:.4f} | {cost[m]/20*1521:.0f}")
    print("    by layout:", {l: round(res[m, l]['agree'] / res[m, l]['cells'], 3) for l in COL if res[m, l]['cells']}); print("    failing units:", dict(res[m, "fail"]))
    for e in ex[m][:6]: print("       ", e)

A, H = UN["anthropic/claude-sonnet-5.5"], UN["anthropic/claude-haiku-5.5"]
gerda = lambda k: not re.search("198[04]", k[0]) or k[2].endswith("000")   # rows GERDA needs: no Wohnbezirke, no Ortschaftsraete
for lab, keep in (("all units", lambda k: True), ("units GERDA needs", gerda)):
    K = [k for k in set(A) | set(H) if keep(k)]; t = collections.Counter()
    for k in K:
        a, h = A.get(k), H.get(k); t["n"] += 1; t["missing in one"] += not (a and h)
        if a and h: t["identical"] += a[1] == h[1]; t["both pass"] += a[0] and h[0]; t["both pass, differ"] += a[0] and h[0] and a[1] != h[1]; t["one passes"] += a[0] != h[0]; t["neither passes"] += not a[0] and not h[0]
    print("Sonnet vs Haiku,", lab, dict(t))
for k in sorted(set(A) | set(H)):
    a, h = A.get(k), H.get(k)
    if not a or not h: print("MISSING", k, bool(a), bool(h)); continue
    df = {c: (a[1].get(c), h[1].get(c)) for c in set(a[1]) | set(h[1]) if a[1].get(c) != h[1].get(c)}
    if df or not a[0] or not h[0]: print(k, "sonnet ok" if a[0] else "sonnet FAIL", "haiku ok" if h[0] else "haiku FAIL", dict(list(df.items())[:6]))
for m in models: g = [v[0] for k, v in UN[m].items() if gerda(k)]; print(m, "GERDA rows passing", sum(g), "of", len(g))
