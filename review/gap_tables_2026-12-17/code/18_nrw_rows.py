"""NRW council volumes 1969-1989: build table rows and choose, per cell, the reading that satisfies the printed sums and percentages.
Input: nrw_councils/cells_<year>.json (script 17). Output: nrw_councils/rows_<table>_<votes|seats>.json and a list of unresolved rows.
Run from the staging folder: python3 code/18_nrw_rows.py"""
import json, re, statistics as st, sys, collections, itertools, os, csv
B = "nrw_councils/"; FN = {"1969g","1969k","1975","1979"}
PARTY = "SPD CDU FDP ZENTRUM DFU UAP DKP EP FSU NPD KPDML KPD EAP GRUENE REP U1 U2 U3 LD OEDP WG EB".split()
def ints(raw, fn):
    """possible whole numbers behind a raw string"""
    s = raw.replace(" ", ""); out = []
    m = re.match(r"^(\D*)([\d.,]*\d)(\D*)$", s)
    d = re.sub(r"\D", "", s)
    if not d: return out
    if re.fullmatch(r"\d{1,2}[)\]}]", s): return [(int(d[:-1]), .2)] if len(d) == 2 and fn else []      # a footnote mark on its own
    if fn and (")" in s or "]" in s or "}" in s or "°" in s or "*" in s or len(d) > 1):
        mark = bool(re.search(r"[)\]}°*'`]", s))
        if mark:
            for k in (1, 2):
                if len(d) > k: out.append((int(d[:-k]), 0.9))
            out.append((int(d), 0.3))
        else:
            out.append((int(d), 1)); 
            for k in (1, 2, 3):
                if len(d) > k: out.append((int(d[:-k]), 0.2))
    else: out.append((int(d), 1))
    return out
def pct(raw):
    s = raw.replace(" ", ""); m = re.match(r"^\D*(\d{1,2})\D+(\d)\D*$", s)
    if m: return [(float(m[1] + "." + m[2]), 1)]
    d = re.sub(r"\D", "", s)
    if d in ("100", "1000"): return [(100., 1)]
    if d == "0": return [(0., 1)]
    if 2 <= len(d) <= 3: return [(int(d)/10, .6)]
    if len(d) == 4: return [(int(d[:3])/10, .2)]
    return []
def ispct(L, tot):
    """percentage line: most entries have a decimal comma; lines with a running number or a total other than 100 are count lines"""
    o = [x for x in L["c"] if x[0] not in ("nr", tot) and x[1] != "100"]; t = [re.sub(r"\D", "", x[1]) for x in L["c"] if x[0] == tot]
    k = sum(bool(re.search(r"\d\D+\d\W*$", x[1])) and " " not in x[1] for x in o)
    if o and k > .6*len(o): return not (t and all(v != "100" for v in t) and len(o) < 2)
    if any(x[0] == "nr" and re.fullmatch(r"\d{1,3}", x[1]) for x in L["c"]): return False
    if t and any(v != "100" for v in t) and not k: return False
    return "100" in t or (len(o) >= 2 and k > .6*len(o))
def footnote(L, side, P):
    """lines below the table: explanations of the footnote marks"""
    if L["y"] < 2600: return False
    t = " ".join(x[2] for x in sorted((x for x in P["names"] if abs(x[1]-L["y"]) < 14), key=lambda x: x[0]))
    if re.match(r"^\W*1\)", t) or (side == "S" and P["page"] and L["y"] > 3190 and not re.search(r"[a-zäöü]{4}", t)): return True
    nr = [x for x in L["c"] if x[0] == "nr" and re.fullmatch(r"\d{1,3}", x[1])]
    return L["y"] > 3180 and side in "LR" and not nr and sum(bool(re.search(r"\d\)$", x[1])) for x in L["c"]) >= 1
def add(dst, L):
    for col, raw, src, off in L["c"]: dst.setdefault(col, []).append((raw, src, off))
def pagerows(P, key, tot, need, side):
    """rows of one page: count line plus the percentage line below it"""
    L = P["lines"]; rows = []; i = 0
    while i < len(L):
        l = L[i]; cols = {c[0] for c in l["c"]}
        if l["y"] < (520 if key == "1989" and side == "S" else 560) or ispct(l, tot) or footnote(l, side, P) or (len(cols & need) < min(2, len(need)) and not {"nr", tot} <= cols) or not (tot in cols or len(cols) >= 4): i += 1; continue
        r = dict(page=P["page"], y=l["y"], n={}, p={}); add(r["n"], l); j = i + 1
        while j < len(L) and L[j]["y"] - l["y"] < 92:
            if ispct(L[j], tot): add(r["p"], L[j]); r["yp"] = L[j]["y"]; break
            j += 1
        for kind, col, raw in X3.get((key, P["page"], r["y"]), []):
            if kind == "n" or r.get("yp"): r[kind].setdefault(col, []).append((raw, "x", 0))
        rows.append(r); i += 1
    return rows
def nrs(r): return [int(re.sub(r"\D", "", x[0])) for x in r["n"].get("nr", []) if re.sub(r"\D", "", x[0])]
JUNK = re.compile(r"^(a|b|e|o|Anzahl|ANZAHL|%|0/0|Z|W|M|[-.,:;|_'\"•·*°/\\]+|\d+|[.…]+.*|X|x)$")
def names(P, rows, ncol):
    """name text beside each row, taken separately from both readings; headings are name lines without numbers"""
    out = []; heads = []; taken = set()
    for r in rows:
        for src in "tv":
            w = [(i, x) for i, x in enumerate(P["names"]) if x[3] == src and (abs(x[1]-r["y"]) < 15 or (r.get("yp") and P.get("wrap") and abs(x[1]-r["yp"]) < 13))]
            taken |= {i for i, _ in w}
            w = sorted((x for _, x in w), key=lambda x: (round((x[1]-r["y"])/25), x[0]))
            r["name_"+src] = re.sub(r"[ .…]+$", "", " ".join(x[2] for x in w if not JUNK.match(x[2])))
            r["x_"+src] = min([x[0] for x in w if not JUNK.match(x[2])] or [None], key=lambda z: z if z is not None else 0)
    rest = [x for i, x in enumerate(P["names"]) if i not in taken and 540 < x[1] < 3300]
    for src in "tv":
        H = {}
        for x in sorted((x for x in rest if x[3] == src), key=lambda x: x[1]):
            k = next((k for k in H if abs(k-x[1]) < 14), x[1]); H.setdefault(k, []).append(x)
        heads += [(P["page"], k, src, " ".join(q[2] for q in sorted(v))) for k, v in H.items()]
    return heads

def solve(n, p, tot, cols, fn, tol=.051):
    """choose counts so that the parts add up to the total and fit the percentages"""
    Tc = collections.Counter()
    for raw, src, off in n.get(tot, []):
        for v, w in ints(raw, False): Tc[v] += w
    best = None; info = {}
    for Tt, tw in list(Tc.items()) + ([(None, 0)] if not Tc else []):
        C = {}; un = []
        for c in cols:
            pc = collections.Counter()
            for raw, src, off in p.get(c, []):
                for v, w in pct(raw): pc[v] += w
            cc = collections.Counter()
            for raw, src, off in n.get(c, []):
                for v, w in ints(raw, fn): cc[v] += w
            if not cc and not pc: continue
            o = {}
            for v, w in cc.items():
                s = w; hit = None
                if pc and Tt: hit = any(abs(100*v/Tt - q) <= tol for q in pc); s += 2 if hit else (1 if any(abs(100*v/Tt - q) <= .16 for q in pc) else -2)
                o[v] = (s, hit)
            o = dict(sorted(o.items(), key=lambda z: -z[1][0])[:6]); C[c] = (o, pc)
            if pc: un.append(c)
        if Tt is None: continue
        names_ = list(C); sols = []
        def rec(i, s, acc, score):
            if len(sols) > 4000: return
            if i == len(names_):
                if s == Tt: sols.append((score, dict(acc)))
                return
            o, pc = C[names_[i]]
            for v, (w, h) in o.items():
                if s + v <= Tt: acc[names_[i]] = v; rec(i+1, s+v, acc, score+w); acc.pop(names_[i])
            if not pc or not o: rec(i+1, s, acc, score-1.5)          # stray mark or missing count
        rec(0, 0, {}, tw)
        if not sols:                                                  # one cell from the remainder, confirmed by its percentage
            for u in un:
                o, pc = C[u]; base = [x for x in names_ if x != u]
                pick = {x: max(C[x][0].items(), key=lambda z: z[1][0]) for x in base if C[x][0]}
                if any(not C[x][0] for x in base): continue
                r = Tt - sum(v[0] for v in pick.values())
                if r > 0 and any(abs(100*r/Tt - q) <= tol for q in pc) and all(v[1][1] is not False for v in pick.values()):
                    sols.append((tw + sum(v[1][0] for v in pick.values()) - 1, {**{x: v[0] for x, v in pick.items()}, u: r, "_derived": u}))
        for sc, a in sols:
            bad = [c for c in names_ if C[c][1] and (a.get(c) is None or not any(abs(100*a[c]/Tt - q) <= .16 for q in C[c][1])) and not (a.get(c) is None and not n.get(c) and len(p[c]) == 1)]
            nop = [c for c in a if c in C and not C[c][1]]
            sc2 = sc - 2*len(bad)
            if best is None or sc2 > best[0]: best = (sc2, Tt, a, bad, nop)
    if best is None:
        return None, {c: max(collections.Counter({v: w for raw, *_ in n[c] for v, w in ints(raw, fn)}).items(), key=lambda z: z[1])[0] for c in [tot]+cols if n.get(c) and any(ints(q[0], fn) for q in n[c])}, "nosum"
    return best[1], best[2], "ok" if not best[3] else "pct:" + ",".join(best[3])
def simple(n, c, fn=False):
    k = collections.Counter()
    for raw, src, off in n.get(c, []):
        for v, w in ints(raw, fn): k[v] += w + (.01 if src == "t" else 0)
    return [v for v, _ in k.most_common()]

def left(key, r):
    """eligible voters, voters, invalid votes: the combination that fits the parts, the turnout rate and valid + invalid = voters"""
    h = fixed(key, r, ""); n = r["n"]; C = {}
    for c in ("elig_ohne", "elig_mit", "elig_p9", "elig", "voters", "postal", "invalid"):
        k = collections.Counter()
        for raw, src, off in n.get(c, []):
            for v, w in ints(raw, False): k[v] += w + (.01 if src == "t" else 0)
        C[c] = {h[c]: 9} if c in h else dict(k)
    pc = lambda c: [q for raw, *_ in r["p"].get(c, []) + (n.get("turnout", []) if c == "voters" else []) for q, _ in pct(raw)]
    tp = pc("voters"); V = r["total"]; best = None
    inv = C["invalid"] or {None: 0}
    for e, we in (C["elig"] or {None: 0}).items():
        for v, wv in (C["voters"] or {None: 0}).items():
            t = bool(e and v and any(abs(100*v/e-q) <= .06 for q in tp)); s0 = we + wv + 3*t
            for i, wi in inv.items():
                b = None if key in ("1969g", "1969k") or v is None or V is None else v - (i or 0) == V
                s1 = s0 + wi + (3 if b else 0)
                for x, wx in (C["elig_ohne"] or {None: 0}).items():
                    for y, wy in (C["elig_mit"] or {None: 0}).items():
                        for z, wz in list(C["elig_p9"].items()) + [(None, 0)]:
                            a = None if key == "1969g" else e is not None and (x or 0) + (y or 0) + (z or 0) == e
                            s2 = s1 + wx + wy + wz + (3 if a else 0)
                            if best is None or s2 > best[0]: best = (s2, dict(elig=e, voters=v, invalid=i, elig_ohne=x, elig_mit=y, elig_p9=z), dict(turnout=t, votes=b, parts=a))
    out = best[1]; p = C["postal"]; out["postal"] = max(p, key=p.get) if p else None
    return out, [k for k, x in best[2].items() if x is False]
TAB = {"1969g": ("voters", "s_total"), "1969k": ("elig", "valid"), "1975": ("elig", "valid"), "1979": ("elig", "valid"), "1984": ("elig", "valid"), "1989": ("elig", "valid")}
SKIP = {("1984", 20), ("1984", 21), ("1989", 12), ("1989", 13)}          # state totals, typed by hand into printed_totals.csv
X3 = collections.defaultdict(list)
if os.path.exists(B+"recheck.tsv"):
    for l in open(B+"recheck.tsv"):
        q = l.rstrip("\n").split("\t")
        if len(q) > 5 and re.search(r"\d", q[5]): X3[q[0], int(q[1]), float(q[2])].append((q[3], q[4], q[5]))
FIX = collections.defaultdict(dict)                                   # cells read by eye from the page image
if os.path.exists(B+"corrections.csv"):
    for q in csv.DictReader(open(B+"corrections.csv")): FIX[q["table"], int(q["page"]), q["nr_or_y"]][q["col"]] = q["value"]
def fixed(key, r, pre):
    """cells read by eye replace the machine readings"""
    ks = [(key, pg, t) for pg in (r["page"], r.get("page_r")) if pg for t in [f"y{round(r['y'])}"] + [str(v) for v in nrs(r)]]
    h = {}
    for k in ks: h.update(FIX.get(k, {}))
    return {c[len(pre):]: int(v) for c, v in h.items() if c.startswith(pre) and (pre or not c.startswith("s_"))}
def finish(key, r, pre, tot, tol):
    a = {k[len(pre):]: v for k, v in r["n"].items() if k.startswith(pre) and (pre or not k.startswith("s_"))}
    q = {k[len(pre):]: v for k, v in r["p"].items() if k.startswith(pre) and (pre or not k.startswith("s_"))}
    h = fixed(key, r, pre); fn = key in FN
    for c, v in h.items():
        if v: a[c] = [(str(v), "e", 0)]
        else: a.pop(c, None)
        q.pop(c, None)
    T, A, st_ = solve(a, q, tot, PARTY, fn and not h, tol)
    if st_.startswith("pct"):                                          # the sum holds: are all counts confirmed by two readings?
        two = lambda c, v: c in h or len({src for raw, src, _ in a.get(c, []) if v in [z for z, _ in ints(raw, fn)]}) > 1
        if "," not in st_: st_ = "ok:printed_percentage_differs_or_illegible"      # the sum holds exactly, so one deviating percentage cannot come from a wrong count
        elif two(tot, T) and all(two(c, A[c]) for c in st_[4:].split(",") if c in A) and all(c in A for c in st_[4:].split(",")): st_ = "ok:printed_percentage_differs_or_illegible"
    return T, A, st_
def main(key):
    P = json.load(open(f"{B}cells_{key}.json")); P = [p for p in P if (key, p["page"]) not in SKIP]; fn = key in FN; votes = []; seats = []; heads = []; log = []
    i = 0
    while i < len(P):
        a = P[i]; a["wrap"] = key == "1969g" or key == "1969k"
        if a["side"] == "S":
            r = pagerows(a, key, "s_total", {"s_total", "s_SPD", "s_CDU"}, "S"); heads += names(a, r, None)
            if key == "1989":
                z = []; k = 0
                while k < len(r):
                    f = lambda q: simple(r[q]["n"], "s_total") if q < len(r) else []
                    if any(x == y + w for x in f(k) for y in f(k+1) for w in f(k+2)) and r[min(k+2, len(r)-1)]["y"] - r[k]["y"] < 140: r[k]["w"], r[k]["m"] = r[k+1]["n"], r[k+2]["n"]; z.append(r[k]); k += 3
                    else:
                        nm = r[k]["name_v"] or r[k]["name_t"]
                        if len(nm) > 3: r[k]["note"] = "no W/M"; z.append(r[k])
                        k += 1
                r = z
            for x in r: seats.append(x)
            i += 1; continue
        b = P[i+1]; i += 2
        rl = pagerows(a, key, TAB[key][0], {"elig", "voters"}, "L"); rr = pagerows(b, key, TAB[key][1], {TAB[key][1], "SPD", "CDU", "s_SPD", "s_CDU"} if key != "1969g" else {"s_total", "s_SPD", "s_CDU"}, "R")
        heads += names(a, rl, None)
        if len(rl) != len(rr): log.append((a["page"], len(rl), len(rr), [nrs(x)[:1] for x in rl], [nrs(x)[:1] for x in rr]))
        # join by running number where both sides have it, else by position on the page
        off = [x["y"] - y["y"] for x, y in zip(rl, rr)]; used = set()
        yo = st.median([x["y"]-y["y"] for x in rl for y in rr if set(nrs(x)) & set(nrs(y))] or off or [0])
        for x in rl:
            c = [y for k, y in enumerate(rr) if k not in used and abs(x["y"]-yo-y["y"]) < 38]
            if c:
                y = min(c, key=lambda y: abs(x["y"]-yo-y["y"])); used.add(rr.index(y))
                for q in ("n", "p"):
                    for col, v in y[q].items(): x[q].setdefault(col, []).extend(v)
                x["page_r"] = b["page"]; x["y_r"] = y["y"]; x["yp_r"] = y.get("yp")
            else:                                                     # take whatever stands at that height on the right page
                want = x["y"] - yo; got = [l for l in b["lines"] if abs(l["y"]-want) < 14]; low = [l for l in b["lines"] if 18 < l["y"]-want < 46]
                for l in got: add(x["n"], l)
                for l in low: add(x["p"], l)
                if got: x["page_r"] = b["page"]; x["y_r"] = got[0]["y"]; x["yp_r"] = low[0]["y"] if low else None; used |= {k for k, y in enumerate(rr) if k not in used and abs(y["y"]-want) < 46}
                else: x["note"] = "no right side"
            votes.append(x)
        for k, y in enumerate(rr):
            if k not in used and any(0 < y["y"]-rr[q]["y"] < 46 for q in used): log.append(("percentage line dropped", b["page"], round(y["y"]))); continue
            if k not in used and set(nrs(y)) & {v for x in rl for v in nrs(x)}: log.append(("second part of a split line dropped", b["page"], round(y["y"]))); continue
            if k not in used: y["note"] = "no left side"; y["name_t"] = y["name_v"] = ""; votes.append(y)
    votes = [r for r in votes if not (r["page"] == 96 and r["y"] > 3300)]                           # explanation text below the table
    return votes, seats, heads, log
if __name__ == "__main__":
    for key in TAB:
        votes, seats, heads, log = main(key)
        print("==", key, "vote rows", len(votes), "seat rows", len(seats), "notes", collections.Counter(r.get("note") for r in votes+seats), "\n  page mismatches", log[:8], len(log))
        stat = collections.Counter(); ex = []
        fn = key in FN
        for r in votes:
            r["total"], r["parts"], r["status"] = finish(key, r, "", "valid", .051); stat["votes "+r["status"].split(":")[0]] += 1
            r["left"], r["left_bad"] = left(key, r); stat["left "+("ok" if not r["left_bad"] else "check")] += 1
            if key == "1969g": r["s_total"], r["s_parts"], r["s_status"] = finish(key, r, "s_", "total", .11); stat["seats "+r["s_status"].split(":")[0]] += 1
        for r in seats:
            r["s_total"], r["s_parts"], r["s_status"] = finish(key, r, "s_", "total", .11); stat["seats "+r["s_status"].split(":")[0]] += 1
        print("  ", dict(stat))
        json.dump(dict(votes=votes, seats=seats, heads=heads), open(f"{B}rows_{key}.json", "w"), ensure_ascii=False)
