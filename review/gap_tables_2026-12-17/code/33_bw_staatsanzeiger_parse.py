"""Parse Staatsanzeiger election pages (pages/*.html.gz) into one row per round. Usage: python3 parse_sa.py PAGEDIR OUTCSV"""
import csv, glob, gzip, html, os, re, sys
def txt(x): return " ".join(html.unescape(re.sub(r"<[^>]+>", " ", x)).split())
def num(x):
    x = re.findall(r"[\d.,]+", x)[-1].strip(".")
    return float(x.replace(".", "").replace(",", ".")) if "," in x else float(x)
rows = []; bad = []
for f in sorted(glob.glob(sys.argv[1] + "/*.html.gz")):
    slug = os.path.basename(f)[:-8]; s = gzip.open(f).read().decode("utf-8", "replace")
    m = re.search(r"<h1[^>]*>(.*?)</h1>", s, re.S); title = txt(m.group(1)) if m else ""
    boxes = re.findall(r'<div class="election-(?:box[ "]|run").*?</ul>', s, re.S)
    if not boxes: bad.append(slug); continue
    terms = re.findall(r"Gewählt für die Amtszeit von (\d{4}) bis (\d{4})", s)
    for b in boxes:
        F = dict(zip([txt(x).rstrip(":") for x in re.findall(r"<dt>(.*?)</dt>", b, re.S)], [txt(x) for x in re.findall(r"<dd>(.*?)</dd>", b, re.S)]))
        F = {k.rstrip(":"): v for k, v in F.items()}
        hl = re.search(r'election-(?:box|run)__headline">(.*?)</h2>', b, re.S); hl = txt(hl.group(1)) if hl else ""
        sub = re.search(r'election-box__subline[^>]*>(.*?)<', b, re.S)
        C = []; inv = None; oth = None
        for li in re.findall(r'<li class="percentage">(.*?)</li>', b, re.S):
            cls = re.search(r'class="percentage__row([^"]*)"', li); cls = cls.group(1) if cls else ""
            fig = re.search(r'percentage__figure">(.*?)</span>', li, re.S)
            if not fig: continue
            if "invalid" in cls: inv = num(txt(fig.group(1))); continue
            if "Sonstige" in txt(li): oth = num(txt(fig.group(1))); continue
            pm = re.search(r'person__election-result-party">\((.*?)\)</span>', li, re.S)
            nm = re.search(r'<span>(.*?)(?:<span class="person__election-result-party"|</span>)', li, re.S)
            C.append(("winner" in cls, nm.group(1) if nm else "", pm.group(1) if pm else "", fig.group(1)))
        if not C: bad.append(slug + " (box without candidates)"); continue
        d = F.get("Datum", "")
        if not d:
            m = re.search(r"vom\s+(\d{1,2})\.\s*(\w+)\s+(\d{4})", txt(b)); 
            MON = dict(Januar=1, Februar=2, März=3, April=4, Mai=5, Juni=6, Juli=7, August=8, September=9, Oktober=10, November=11, Dezember=12)
            d = f"{int(m.group(1)):02d}.{MON.get(m.group(2), 0):02d}.{m.group(3)}" if m else ""
        r = dict(slug=slug, page_title=title, box_title=hl, municipality=F.get("Kommune"), landkreis=F.get("Landkreis"),
                 date="-".join(reversed(d.split("."))) if d else None, eligible_voters=int(re.sub(r"\D","",F["Wahlberechtigte"]) or 0) or None if F.get("Wahlberechtigte") and "," not in F["Wahlberechtigte"] else None, invalid_pct=inv, other_pct=oth, eligible_raw=F.get("Wahlberechtigte"),
                 turnout_pct=num(F["Wahlbeteiligung"]) if F.get("Wahlbeteiligung") else None, n_candidates=len(C),
                 subhead=(txt(re.search(r'subheadline">(.*?)</span>', b, re.S).group(1)) if 'subheadline">' in b else None))
        sh = [(bool(w), txt(n), txt(p), num(x)) for w, n, p, x in C]
        r["share_sum"] = round(sum(x[3] for x in sh), 2)
        win = [x for x in sh if x[0]]; r["winner_marked"] = len(win)
        top = max(sh, key=lambda x: x[3])
        r.update(top_party=top[2], top_share=top[3], top_name=top[1], second_share=sorted([x[3] for x in sh])[-2] if len(sh) > 1 else None)
        r["_cands"] = sh; r["term"] = "-".join(terms[0]) if terms else None
        rows.append(r)
# round numbers by date within page
from collections import defaultdict
g = defaultdict(list)
for r in rows: g[r["slug"]].append(r)
for k, L in g.items():
    seen = {}; keep = []
    for r in L:
        key = (r['date'], tuple(sorted(x[3] for x in r['_cands'])))
        if key in seen: seen[key]['_dup'] = 1; continue
        seen[key] = r; keep.append(r)
    L[:] = keep
    L.sort(key=lambda r: r["date"] or "")
    for i, r in enumerate(L, 1): r["round"] = i; r["n_rounds"] = len(L)
rows = [r for L in g.values() for r in L]
cols = [c for c in rows[0] if not c.startswith("_")] + ["round", "n_rounds"]
cols = list(dict.fromkeys(cols))
with open(sys.argv[2], "w", newline="") as h:
    w = csv.DictWriter(h, cols, extrasaction="ignore"); w.writeheader(); w.writerows(rows)
import json; json.dump([{**{k: v for k, v in r.items() if not k.startswith("_")}, "cands": r["_cands"]} for r in rows], open(sys.argv[2] + ".json", "w"), ensure_ascii=False)
print(len(g), "pages with results,", len(rows), "rounds; no results:", len(bad), bad[:10])
