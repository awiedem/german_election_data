"""Baden-Wuerttemberg, Kreistag election 1984: find the table rows and cells on the pages of one scan (A or B).
Usage: python3 28_bw_kreistag_rows.py WORKDIR VOL ; needs grid_VOL.json (24_grid.py). Every row has a line of counts and, 27 px below, a line of percentages or Ausgleichssitze.
Writes rows_VOL.json (rows with text-layer and page-OCR readings per cell) and alljobs_VOL.tsv (cells for the enlarged reading, 19_recheck_crops.swift)."""
import json, re, sys
import numpy as np
from PIL import Image
W, v = sys.argv[1:3]; R = json.load(open(f"{W}/grid_{v}.json")); out, jobs = [], []
num = lambda t: bool(re.search(r"\d", t)) or t in "oOlI|"
for r in R:
    pos, sk = r["pos"], r["skew"]; im = 255 - np.asarray(Image.open(f"{W}/img/{v}-{r['page']:03d}.png").convert("L")).astype(int); ink = im > 90; h, w = ink.shape
    yy, xx = np.nonzero(ink); ny = yy - np.round(sk*xx).astype(int); ok = (ny >= 0) & (ny < h); d = np.zeros((h, w), bool); d[ny[ok], xx[ok]] = True
    cols = list(pos.items()); band = ["valid"] if r["side"] == "L" else ["FDP", "GRUENE", "ANDERE", "GEM", "WG", "s_total"]
    prof = np.zeros(h)
    for c in band: prof += d[:, int(pos[c]-100):int(pos[c]+10)].sum(1)
    on = prof >= 4; ys = []; y = 560
    while y < int(h*.93):
        if on[y]:
            e = y
            while e < h and on[e:e+3].any(): e += 1
            if 12 <= e-y <= 26 and prof[y:e].sum() > 90: ys.append((y+e)/2)
            elif e-y > 26: ys.append((y+e)/2); print(v, r["page"], "tall line", y, e)
            y = e
        y += 1
    if r["side"] == "R": ys = [a for i, a in enumerate(ys) if i == 0 or a - ys[i-1] > 42]
    for n, y in enumerate(ys):
        row = dict(page=r["page"], side=r["side"], n=n, y=y, cells=[{}, {}], key=[q[3] for q in sorted(r["words"]) if abs(q[2]-y) < 14 and (q[1] < 420 if r["side"] == "L" else q[0] > max(pos.values())+30)])
        row["label"] = [q[3] for q in sorted(r["words"]) if abs(q[2]-y) < 14 and q[4] == "v" and r["side"] == "L" and 380 < q[0] < 830]; row["name"] = [q[3] for q in sorted(r["words"]) if abs(q[2]-y-27) < 13 and q[4] == "v" and r["side"] == "L" and 380 < q[0] < 830]
        for k in (0, 1):
            yk = y + 27*k
            for i, (c, x) in enumerate(cols):
                wd = min(122 if c[:2] != "s_" else 68, x - cols[i-1][1] - 14) if i else 122
                a, b = int(max(0, x-wd)), int(x+16); box = d[int(yk)-9:int(yk)+10, a:b]; hh = np.nonzero(box.sum(1) >= 2)[0]; hgt = int(hh[-1]-hh[0]+1) if len(hh) else 0
                ws = [q for q in r["words"] if abs(q[2]-yk) < 12 and x-wd-4 < (q[0]+q[1])/2 < x+14 and num(q[3])]
                if hgt < 12 or box.sum() < 45: continue
                yc = yk + sk*(a+b)/2; row["cells"][k][c] = {s: " ".join(q[3] for q in sorted(ws) if q[4] == s) for s in "tv"}
                jobs.append([v, r["page"], n, k, c, f"{v}-{r['page']:03d}.png", a-4, int(yc)-16, b+6, int(yc)+17])
        out.append(row)
json.dump(out, open(f"{W}/rows_{v}.json", "w"), ensure_ascii=False)
open(f"{W}/alljobs_{v}.tsv", "w").write("".join("\t".join(map(str, j))+"\n" for j in jobs))
import collections
n = collections.Counter(o["page"] for o in out); p = sorted(n); print(v, "rows", len(out), "cells", len(jobs), [(a, n[a], n.get(a+1)) for a in p[::2]])
