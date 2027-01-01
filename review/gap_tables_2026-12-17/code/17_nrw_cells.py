"""NRW council volumes 1969-1989: assign every printed number to a table row and column.
Input: two independent readings per page with word positions (text layer of the PDF, Apple Vision OCR).
Output: nrw_councils/cells_<year>.json, one entry per table row with all candidate readings per cell.
Run from the staging folder: python3 code/17_nrw_cells.py"""
import gzip, re, json, os, html, math, statistics as st
B = "nrw_councils/"
# right edges of the columns in pixels at 300 dpi; each page is fitted to them by shift and scale
T = {
 ("1969g","L"): dict(nr=342,elig=1020,voters=1212,valid=1400,SPD=1566,CDU=1722,FDP=1890,ZENTRUM=2010,DFU=2105,UAP=2205,DKP=2346),
 ("1969g","R"): dict(EP=231,FSU=335,NPD=444,WG=620,s_total=792,s_SPD=978,s_CDU=1114,s_FDP=1248,s_ZENTRUM=1352,s_DFU=1461,s_UAP=1568,s_DKP=1669,s_EP=1789,s_FSU=1877,s_NPD=1975,s_WG=2100,nr=2215),
 ("1969k","L"): dict(nr=320,elig_ohne=1172,elig_mit=1363,elig_p9=1513,elig=1779,voters=1990,postal=2172,turnout=2284),
 ("1969k","R"): dict(valid=341,SPD=546,CDU=734,FDP=921,ZENTRUM=1092,DFU=1215,UAP=1354,DKP=1513,EP=1640,FSU=1750,NPD=1938,WG=2088,nr=2212),
 ("1969k","S"): dict(s_total=970,s_SPD=1100,s_CDU=1210,s_FDP=1326,s_ZENTRUM=1444,s_DFU=1570,s_UAP=1690,s_DKP=1805,s_EP=1915,s_FSU=2036,s_NPD=2149,s_WG=2316),
 ("1975","L"): dict(nr=360,elig=1212,elig_ohne=1416,elig_mit=1600,elig_p9=1740,voters=1956,postal=2142,turnout=2328),
 ("1975","R"): dict(invalid=324,valid=504,CDU=672,SPD=840,FDP=996,NPD=1110,DKP=1242,ZENTRUM=1360,UAP=1472,KPDML=1583,KPD=1700,EAP=1815,EB=1935,WG=2064,nr=2196),
 ("1975","S"): dict(s_total=882,s_CDU=1032,s_SPD=1170,s_FDP=1290,s_NPD=1385,s_DKP=1481,s_ZENTRUM=1586,s_UAP=1691,s_KPDML=1811,s_KPD=1931,s_EAP=2030,s_EB=2150,s_WG=2304),
 ("1979","L"): dict(nr=336,elig=1104,elig_ohne=1308,elig_mit=1500,elig_p9=1680,voters=1908,postal=2112,turnout=2292),
 ("1979","R"): dict(invalid=300,valid=516,CDU=720,SPD=900,FDP=1070,DKP=1250,ZENTRUM=1423,UAP=1600,EAP=1773,WG=1944,EB=2115,nr=2244),
 ("1979","S"): dict(s_total=948,s_CDU=1100,s_SPD=1250,s_FDP=1395,s_DKP=1545,s_ZENTRUM=1695,s_UAP=1845,s_EAP=1995,s_WG=2148,s_EB=2300),
 ("1984","L"): dict(nr=160,elig_ohne=1036,elig_mit=1236,elig_p9=1368,elig=1696,voters=1970,postal=2176,invalid=2390),
 ("1984","R"): dict(valid=288,SPD=490,CDU=708,GRUENE=888,FDP=1068,DKP=1230,U1=1370,U2=1588,U3=1804,WG=2048,EB=2306,nr=2407),
 ("1984","S"): dict(s_total=1000,s_SPD=1200,s_CDU=1418,s_GRUENE=1596,s_FDP=1776,s_DKP=1920,s_ZENTRUM=2064,s_LD=2210,s_WG=2352),
 ("1989","L"): dict(nr=188,elig_ohne=1008,elig_mit=1200,elig_p9=1397,elig=1580,voters=1776,postal=1946,invalid=2140),
 ("1989","R"): dict(valid=396,SPD=566,CDU=746,GRUENE=882,FDP=1040,REP=1158,DKP=1287,U1=1415,U2=1614,U3=1816,WG=1992,EB=2159,nr=2246),
 ("1989","S"): dict(s_total=936,s_SPD=1080,s_CDU=1200,s_GRUENE=1320,s_FDP=1455,s_REP=1555,s_DKP=1638,s_OEDP=1743,s_NPD=1839,s_ZENTRUM=1923,s_WG=2004,s_EB=2148),
}
LR = lambda a, b: [(p, "L" if p % 2 == 0 else "R") for p in range(a, b + 1)]
SS = lambda a, b: [(p, "S") for p in range(a, b + 1)]
PAGES = {"1969g": LR(16,127), "1969k": LR(128,135)+SS(136,139), "1975": LR(6,11)+SS(12,14)+LR(16,47)+SS(48,63),
 "1979": LR(6,11)+SS(12,14)+LR(16,55)+SS(56,75), "1984": LR(10,21)+SS(22,25)+LR(26,83)+SS(84,103), "1989": LR(8,13)+SS(14,17)+LR(18,47)+SS(48,71)}

def textlayer(y):
    out = {}
    for i, p in enumerate(gzip.open(f"{B}bbox/{y}.html.gz", "rt").read().split("<page")[1:], 1):
        out[i] = [[float(a)*300/72, float(b)*300/72, float(c)*300/72, float(d)*300/72, html.unescape(t)] for a, b, c, d, t in
                  re.findall(r'xMin="([\d.-]+)" yMin="([\d.-]+)" xMax="([\d.-]+)" yMax="([\d.-]+)">(.*?)</word>', p)]
    return out
def vision(y, p):
    f = next(f for f in (f"{B}vision/{y}-{p:03d}.tsv", f"{B}vision/{y}-{p:02d}.tsv") if os.path.exists(f))
    W = [[*map(float, l.split("\t")[:4]), l.split("\t")[6]] for l in open(f).read().splitlines() if l.count("\t") == 6]
    out = []                                      # bands overlap: drop the second reading of the same word
    for w in W:
        if not any(abs(w[0]-o[0]) < 12 and abs(w[1]-o[1]) < 12 and abs(w[2]-o[2]) < 12 for o in out[-400:]): out.append(w)
    return out
fix = str.maketrans("oOQlI|", "000111")
def isnum(t): return bool(re.fullmatch(r"[\d.,;:+•'`°*)(\]}]*\d[\d.,;:+•'`°*)(\]}]*", t.translate(fix))) and sum(c.isdigit() for c in t.translate(fix)) > 0

def skew(W):
    P = [((w[0]+w[2])/2, (w[1]+w[3])/2) for w in W if isnum(w[4]) and w[1] > 500]
    best = (0, 0)
    for k in range(-30, 31):
        s = k/2000; H = {}
        for x, y in P: b = round((y - s*x)/6); H[b] = H.get(b, 0) + 1
        best = max(best, (sum(v*v for v in H.values()), -abs(s), s)[0::2])
    return best[1]
def groups(W):
    """join thousands groups ('12 345') on one line into one number; returns x0, right edge, y, raw string"""
    N = sorted([w for w in W if isnum(w[4])], key=lambda w: w[0]); out = []; used = set()
    for i, w in enumerate(N):
        if i in used: continue
        cur = list(w); s = w[4].translate(fix); k = i
        while re.fullmatch(r"\d{1,3}", s.split(" ")[-1]):
            nx = [j for j in range(k+1, len(N)) if j not in used and -4 <= N[j][0]-cur[2] <= 30 and abs((N[j][1]+N[j][3])/2-(cur[1]+cur[3])/2) < 11
                  and re.fullmatch(r"\d{3}(\D{0,2}|\d{1,2}\))", N[j][4].translate(fix))]
            if not nx: break
            j = nx[0]; used.add(j); s += " " + N[j][4].translate(fix); cur[2] = N[j][2]; k = j
        out.append((cur[0], cur[2], (cur[1]+cur[3])/2, s))
    return out
def fit(G, cols):
    X = [g[1] for g in G]; t = list(cols.values()); best = (-1, 1, 0)
    if not X: return best
    for k in range(-8, 13):
        sc = 1 + k*0.005
        for d in range(-160, 161, 4):
            s = sum(math.exp(-(min(abs(x - (c*sc + d)) for c in t)/9)**2) for x in X) - abs(d)/400
            if s > best[0]: best = (s, sc, d)
    return best

def page(key, y, p, side, TL):
    cols = T[key, side]; A, V = [list(w) for w in TL[p]], vision(y, p)
    # put the two readings on the same position
    D = []
    for a in A:
        if len(a[4]) >= 3 and isnum(a[4]):
            m = [v for v in V if v[4] == a[4] and abs(v[0]-a[0]) < 45 and abs(v[1]-a[1]) < 45]
            if len(m) == 1: D.append((a[2]-m[0][2], (a[1]+a[3]-m[0][1]-m[0][3])/2))
    dx, dy = (st.median(d[0] for d in D), st.median(d[1] for d in D)) if len(D) > 5 else (0, 0)
    for v in V: v[0] += dx; v[2] += dx; v[1] += dy; v[3] += dy
    s = skew(V if len(V) > 60 else A)
    for W in (A, V):
        for w in W: d = s*(w[0]+w[2])/2; w[1] -= d; w[3] -= d
    GA, GV = groups(A), groups(V)
    body = [g for g in GA + GV if g[2] > 560]
    _, sc, sh = fit(body, cols); pos = {c: x*sc + sh for c, x in cols.items()}
    first = min(pos.values()) if side == "R" else [v for k, v in sorted(pos.items(), key=lambda z: z[1]) if k != "nr"][0]
    cells = []
    for src, G in (("t", GA), ("v", GV)):
        for x0, x1, yy, raw in G:
            r = x1
            if re.search(r"\d\)$", raw): r -= 25 if y in (1969, 1975, 1979) else 0
            c, d = min(((c, abs(r - q)) for c, q in pos.items()), key=lambda z: z[1])
            if d < 45: cells.append((yy, c, raw, src, round(r - pos[c])))
    # text lines: cluster by height
    cells.sort(); lines = []
    for c in cells:
        if lines and c[0] - lines[-1]["y"] < 13: L = lines[-1]; L["c"].append(c); L["y"] = st.mean(q[0] for q in L["c"])
        else: lines.append(dict(y=c[0], c=[c]))
    names = [(w[0], (w[1]+w[3])/2, w[4], src) for src, W in (("t", A), ("v", V)) for w in W
             if side != "R" and w[2] < first + 10 and not re.fullmatch(r"[.\-–—_ ,•·…'\"]+", w[4])]
    return dict(page=p, side=side, skew=s, scale=sc, shift=sh, dx=dx, dy=dy, pos={c: round(q) for c, q in pos.items()}, lines=[dict(y=round(L["y"], 1), c=[(c[1], c[2], c[3], c[4]) for c in L["c"]]) for L in lines if len({c[1] for c in L["c"]}) >= 1], names=names,
                foot=[w for w in A if w[1] > 2900])
if __name__ == "__main__":
    import concurrent.futures as cf
    for key in PAGES:
        y = int(key[:4]); TL = textlayer(y)
        with cf.ProcessPoolExecutor() as ex: R = list(ex.map(page, [key]*len(PAGES[key]), [y]*len(PAGES[key]), [p for p, _ in PAGES[key]], [s for _, s in PAGES[key]], [{p: TL[p]} for p, _ in PAGES[key]]))
        json.dump(R, open(f"{B}cells_{key}.json", "w"), ensure_ascii=False)
        print(key, len(R), "pages; shift", sorted({r["shift"] for r in R}), "scale", sorted({round(r["scale"],3) for r in R}))
