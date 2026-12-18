"""Locate the table grid on every page of three scanned volumes with a fixed layout and list all printed cells.
S86, S90: Schleswig-Holstein Kreis- und Gemeindewahl 1986 and 1990, results per municipality. A, B: two scans of Baden-Wuerttemberg 1984, Kreistag pages.
Usage: python3 24_grid.py WORKDIR VOL ; WORKDIR has img/VOL-ppp.png (300 dpi), tsv/ (16_ocr_vision.swift), bbox/VOL.html (pdftotext -bbox).
Writes WORKDIR/grid_VOL.json: per page the blocks (one per table row), their printed lines, and per cell box, ink, text layer and page OCR readings."""
import re, html, json, math, os, sys, statistics as st, concurrent.futures as cf
import numpy as np
from PIL import Image
C = {  # right edge of each column in pixels at 300 dpi
 ("S86","L"): dict(elig=1020,elig_ohne=1179,elig_mit=1341,voters=1659,urn_ohne=1818,urn_mit=1980,postal=2139,invalid=2298),
 ("S86","R"): dict(valid=399,CDU=585,SPD=759,GRUENE=936,FDP=1116,SSW=1293,DKP=1473,OEDP=1653,WG=1830,EB=2010),
 ("S90","L"): dict(elig=963,elig_ohne=1122,elig_mit=1281,voters=1593,urn_ohne=1752,urn_mit=1911,postal=2070,invalid=2229),
 ("S90","R"): dict(valid=489,SPD=666,CDU=843,FDP=1020,GRUENE=1197,SSW=1374,NPD=1554,REP=1731,DKP=1908,ANDERE=2085,WG=2259),
 ("BW","L"): dict(pop=1062,elig=1208,voters=1354,invalid=1483,valid=1679,v_maj=1838,v_prop=2000,CDU=2172,SPD=2331),
 ("BW","R"): dict(FDP=279,GRUENE=439,ANDERE=602,GEM=754,WG=921,s_total=1050,s_maj=1150,s_prop=1258,s_CDU=1371,s_SPD=1487,s_FDP=1602,s_GRUENE=1712,s_ANDERE=1848,s_GEM=1952,s_WG=2053),
}
PP = {"S86": range(26,154), "S90": range(30,194), "A": range(294,328), "B": range(275,309)}
fix = str.maketrans("oOQlI|", "000111")
num = lambda t: bool(re.search(r"\d", t.translate(fix))) and bool(re.fullmatch(r"[\d.,;:*•'()/\- ]+", t.translate(fix)))
def load_text(W, v):
    out = {}
    for i, p in enumerate(open(f"{W}/bbox/{v}.html", errors="replace").read().split("<page")[1:], 1):
        out[i] = [[float(a)*300/72, float(b)*300/72, float(c)*300/72, float(d)*300/72, html.unescape(t)] for a, b, c, d, t in re.findall(r'xMin="([\d.-]+)" yMin="([\d.-]+)" xMax="([\d.-]+)" yMax="([\d.-]+)">(.*?)</word>', p)]
    return out
def vis(W, v, p):
    out = []
    for l in open(f"{W}/tsv/{v}-{p:03d}.tsv").read().splitlines():
        q = l.split("\t")
        if len(q) == 7:
            w = [*map(float, q[:4]), q[6]]
            if not any(abs(w[0]-o[0]) < 12 and abs(w[1]-o[1]) < 12 for o in out[-300:]): out.append(w)
    return out
KEY = {("S86","L"): 154, ("S86","R"): 83, ("S90","L"): 112, ("S90","R"): 172}   # left edge of the municipality code at shift 0
def fit(X, cols, at=None):
    best = (-9, 1, 0); cols = list(cols); lo, hi = (-110, 111) if at is None else (round(at)-45, round(at)+46)
    for k in range(-6, 7):
        for d in range(lo, hi, 3):
            s = sum(math.exp(-(min(abs(x-(c*(1+k*.005)+d)) for c in cols)/9)**2) for x in X) - abs(d)/300
            if s > best[0]: best = (s, 1+k*.005, d)
    return best
def page(a):
    W, v, p, T = a; side = "L" if p % 2 == 0 else "R"
    if v == "B": side = "R" if p % 2 == 0 else "L"
    sh = v[0] == "S"; cols = C["BW" if not sh else v, side]
    im = 255 - np.asarray(Image.open(f"{W}/img/{v}-{p:03d}.png").convert("L")).astype(int); ink = im > max(90, 0)
    V = vis(W, v, p)
    # skew from the ink: the angle with the sharpest horizontal text lines
    h, w = ink.shape; y0, y1 = int(h*.1), int(h*.95); sub = ink[y0:y1, int(w*.06):int(w*.95)]; ys, xs = np.nonzero(sub)
    if len(ys) > 400000: s_ = np.random.default_rng(1).choice(len(ys), 400000, False); ys, xs = ys[s_], xs[s_]
    best = max(((np.histogram(ys - k/2000*xs, bins=h//3)[0].astype(float)**2).sum(), k/2000) for k in range(-64, 65)); sk = best[1]
    Y = lambda x, y: y - sk*x
    ws = [(w_[0], w_[2], Y((w_[0]+w_[2])/2, (w_[1]+w_[3])/2), w_[4], src) for src, S in (("t", T), ("v", V)) for w_ in S]
    top = 400 if sh else 520
    body = [q for q in ws if q[2] > top and num(q[3]) and q[1]-q[0] < 260]
    ks = [q[0] for q in ws if re.fullmatch(r"\d\d", q[3]) and q[0] < 330 and q[2] > top] if sh else []
    _, sc, d = fit([q[1] for q in body], cols.values(), st.median(ks) - KEY[v, side] if len(ks) > 8 else None); pos = {c: x*sc+d for c, x in cols.items()}; first = list(pos.values())[0]
    # text lines from the ink inside the numeric columns, after removing the skew
    dsk = np.zeros((h, w), bool); sh_ = np.round(sk*np.arange(w)).astype(int)
    yy, xx = np.nonzero(ink); ny = yy - sh_[xx]; ok = (ny >= 0) & (ny < h); dsk[ny[ok], xx[ok]] = True
    return dict(page=p, side=side, skew=sk, scale=sc, shift=d, score=best[0], pos=pos, words=[q for q in ws if q[2] > 200], size=[w, h], lines=lines(dsk, pos, sh, side, ws, top))
def lines(dsk, pos, sh, side, ws, top):
    """printed lines = heights where numeric words of either reading, or ink runs of digit height, cluster"""
    f = list(pos.values())[0]
    ys = sorted(q[2] for q in ws if q[2] > top and num(q[3]) and any(-70 < q[1]-c < 25 for c in pos.values()))
    out = []
    for y in ys:
        if out and y - out[-1][-1] < 9 and y - out[-1][0] < 18: out[-1].append(y)
        else: out.append([y])
    L = [st.median(o) for o in out if len(o) >= 1]; res = []
    for y in L:
        cells = {}
        for c, x in pos.items():
            a, b = int(max(0, x-118)), int(x+16); box = dsk[int(y)-15:int(y)+16, a:b]
            if box.size and box.sum() > 60: cells[c] = int(box.sum())
        res.append(dict(y=round(y, 1), ink=cells, rd={c: [(q[4], q[3]) for q in ws if abs(q[2]-y) < 12 and num(q[3]) and abs(q[1]-x) < 45] for c, x in pos.items()}))
    return res
if __name__ == "__main__":
    W, v = sys.argv[1:3]; T = load_text(W, v)
    with cf.ProcessPoolExecutor(8) as ex: R = list(ex.map(page, [(W, v, p, T[p]) for p in PP[v]]))
    json.dump(R, open(f"{W}/grid_{v}.json", "w"), default=float)
    print(v, "shift", sorted({round(r["shift"]) for r in R}), "scale", sorted({round(r["scale"], 3) for r in R}), "skew", min(r["skew"] for r in R), max(r["skew"] for r in R))
