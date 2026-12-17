"""List the cells of all rows that failed the checks (input for 19_recheck_crops.swift, run where the page images are)."""
import json, importlib, sys, os
sys.path.insert(0, "code"); m17 = importlib.import_module("17_nrw_cells"); B = "nrw_councils/"
out = []
for key in ("1969g","1969k","1975","1979","1984","1989"):
    P = {p["page"]: p for p in json.load(open(f"{B}cells_{key}.json"))}; D = json.load(open(f"{B}rows_{key}.json")); y4 = key[:4]
    n = 3 if any(p >= 100 for p in P) or key in ("1979","1984","1989","1969g","1969k") else 2
    for r in D["votes"] + D["seats"]:
        bad = r.get("note") or r.get("status", "ok") != "ok" or r.get("s_status", "ok") != "ok" or r.get("l_status", "ok") != "ok"
        if not bad: continue
        for pg, y, yp in ((r["page"], r["y"], r.get("yp")), (r.get("page_r"), r.get("y_r"), r.get("yp_r"))):
            if pg is None: continue
            p = P[pg]; pos = sorted(p["pos"].items(), key=lambda z: z[1])
            for i, (c, x) in enumerate(pos):
                if c == "nr": continue
                left = max(pos[i-1][1] + 22 if i else x - 190, x - 190); right = x + (60 if c.endswith("WG") and y4 in ("1969","1975","1979") else 16)
                for kind, yy in (("n", y), ("p", yp)):
                    if yy is None: continue
                    ix = lambda v: v - p["dx"]; cy = yy + p["skew"]*x - p["dy"]
                    out.append((key, pg, y, kind, c, f"{y4}-{pg:0{n}d}.png", round(ix(left)), round(cy-21), round(ix(right)), round(cy+19)))
open(B+"recheck_jobs.tsv", "w").write("\n".join("\t".join(map(str, o)) for o in out) + "\n"); print(len(out), "cells")
