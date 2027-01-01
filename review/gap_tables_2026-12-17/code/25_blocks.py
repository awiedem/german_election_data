"""Group the printed lines of 24_grid.py into table rows and collect all readings per cell; list cells for a third, enlarged reading.
Usage: python3 25_blocks.py WORKDIR VOL -> WORKDIR/blocks_VOL.json, WORKDIR/alljobs_VOL.tsv (all cells, input of 19_recheck_crops.swift)"""
import json, re, sys, statistics as st
import numpy as np
from PIL import Image
W, v = sys.argv[1:3]; R = json.load(open(f"{W}/grid_{v}.json")); S = v[0] == "S"
PITCH = {"S86": 33.5, "S90": 35}.get(v, 27.3); GAP = 50 if S else 42; NL = {"S86": 3, "S90": 4}.get(v, 2)
tr = str.maketrans("oOQlI|", "000111"); num = lambda t: bool(re.search(r"\d", t.translate(tr))) and bool(re.fullmatch(r"[\d.,;:*•'()/\- ]+", t.translate(tr)))
out, jobs = [], []
for r in R:
    pos = r["pos"]; sk = r["skew"]; im = 255 - np.asarray(Image.open(f"{W}/img/{v}-{r['page']:03d}.png").convert("L")).astype(int); ink = im > 90
    strong = [l["y"] for l in r["lines"] if sum(bool(x) for x in l["rd"].values()) >= 2 or (l["rd"].get("valid") or l["rd"].get("elig"))]
    blocks = []
    for y in strong:
        if blocks and y - blocks[-1][-1] < GAP: blocks[-1].append(y)
        else: blocks.append([y])
    for b in blocks:
        near = [l["y"] for l in r["lines"] if abs(l["y"]-b[0]) < 12]; y0 = st.median(near); key = [[q[0], q[1], q[3], q[4]] for q in r["words"] if abs(q[2]-y0) < 16 and (q[1] < min(pos.values())-110 if r["side"] == "L" or S else q[0] > max(pos.values())+40)]
        name2 = [[q[0], q[1], q[3], q[4]] for q in r["words"] if 16 <= abs(q[2]-y0-PITCH) + 16 < 32 and q[1] < min(pos.values())-90] if not S and r["side"] == "L" else []
        row = dict(page=r["page"], side=r["side"], y=y0, span=b[-1]-b[0], key=sorted(key), name2=sorted(name2), cells=[])
        cl = list(pos.items())
        for k in range(NL):
            y = y0 + k*PITCH; D = {}
            for i, (c, x) in enumerate(cl):
                wd = min(118, x - cl[i-1][1] - 22) if i else 118
                W_ = [q for q in r["words"] if abs(q[2]-y) < 14 and x-wd-4 < (q[0]+q[1])/2 < x+20 and num(q[3])]
                rd = {s: " ".join(q[3] for q in sorted(W_) if q[4] == s) for s in "tv"}
                a, e = int(max(0, x-wd)), int(x+18); yc = y + sk*(a+e)/2; bx = ink[int(yc)-16:int(yc)+17, a:e]
                rows = np.nonzero(bx.sum(1) >= 2)[0]; hgt = int(rows[-1]-rows[0]+1) if len(rows) else 0
                mid = bx[6:27]; n = int(mid.sum()); hh = np.nonzero(mid.sum(1) >= 2)[0]; hm = int(hh[-1]-hh[0]+1) if len(hh) else 0
                if n < 45 and not any(rd.values()): continue
                D[c] = dict(t=rd["t"], v=rd["v"], ink=n, h=hm)
                f = [re.sub(r"\D", "", z) for z in rd.values()]
                if (hm >= 12 or any(f)):
                    jobs.append([v, r["page"], len([o for o in out if o["page"] == r["page"]]), k, c, f"{v}-{r['page']:03d}.png", a-4, int(yc)-19, e+6, int(yc)+20])
            row["cells"].append(D)
        out.append(row)
json.dump(out, open(f"{W}/blocks_{v}.json", "w"), ensure_ascii=False)
open(f"{W}/alljobs_{v}.tsv", "w").write("\n".join("\t".join(map(str, j)) for j in jobs))
import collections
n = collections.Counter(b["page"] for b in out); pg = sorted(n); print(v, "rows", len(out), "cells", len(jobs))
bad = [(a, n[a], n.get(a+1, 0)) for a in pg[::2] if n[a] != n.get(a+1, 0)]; print("page pairs with unequal rows", bad)
