"""Baden-Wuerttemberg council scans: apply council_scans/corrections.csv, drop rows with a misread code, and compare the sum of the
municipalities with the printed Kreis total, column by column. Columns that no row sum covers (population, eligible, seats to elect, votes under
Mehrheitswahl) are tested only here. Usage: python3 code/13_kreis_totals.py   Writes council_scans/kreis_differences.csv."""
import collections, csv, glob, json, os, pickle, re
B = os.path.dirname(os.path.dirname(os.path.abspath(__file__))) + "/"
RES = pickle.load(open(B + "council_scans/checks.pkl", "rb"))[0]
num = lambda s: int(re.sub(r"\D.*", "", s) or 0) if s else 0
def load():
    """(volume year, code) -> row; rows with misread codes removed, corrections applied."""
    OUT, why = {}, []
    by = collections.defaultdict(list); [by[k[0], k[2]].append(k) for k in RES]
    fix = collections.defaultdict(list); [fix[r["file"], r["code"]].append(r) for r in csv.DictReader(open(B + "council_scans/corrections.csv"))]
    # 1984, page 52/53: Burgstetten (119018) is read as 119013 on the left page; the two halves belong together
    l, r_ = ("C17_bw_gr_1984_A", 52, "119013000"), ("C17_bw_gr_1984_A", 52, "119018000")
    if l in RES: RES[r_]["u"].update(RES.pop(l)["u"]); RES[r_].update(both=True, pages=[52, 53], fail=[]); by.pop((l[0], l[2]))
    by.pop(("C17_bw_gr_1980_A", "119000000"), None)          # total row of the Rems-Murr-Kreis
    # 1974, page 45: number 43 (Wangels, first row of the page) is read as 01; values checked on the scan and against the Kreis total
    w = ("C19_sh_kw_1974", 45, "55043"); RES[w] = dict(both=True, pages=[45], fail=[], u={("abs", "eligible"): "1751", ("abs", "voters"): "1587", ("abs", "invalid"): "41", ("abs", "valid"): "1546", ("abs", "CDU"): "662",
        ("abs", "SPD"): "849", ("abs", "FDP"): "35", ("seats", "valid"): "17", ("seats", "CDU"): "8", ("seats", "SPD"): "9"}); by[w[0], w[2]] = [w]
    for (f, code), ks in by.items():
        ks = sorted(ks, key=lambda k: (not RES[k]["both"], len(RES[k]["fail"]), -len(RES[k]["u"])))
        for k in ks[1:]: why.append((f, code, k[1], "same code read twice; the complete row is kept"))
        r = RES[ks[0]]; u = dict(r["u"])
        if not r["both"] and r["need"] and "_bw_" in f:      # half rows: the code is a misreading of another code on the same pages
            tw = [k2 for k2 in RES if k2[:2] == ks[0][:2] and k2[2] != code and RES[k2]["both"] and sum(RES[k2]["u"].get(c) == v for c, v in u.items()) >= .8 * len(u)]
            if tw: why.append((f, code, ks[0][1], f"misread code of {tw[0][2]}")); continue
        for c in fix.get((f, code), []): u.pop((c["line"], c["column"]), None); u.update({(c["line"], c["column"]): c["value"]} if c["value"] else {})
        OUT[f, code] = dict(r, u=u, pair=ks[0][1])
    return OUT, why
def totals():
    """(year, Kreis, column) -> all printed values in the Kreis row: each Kreis has a row with votes and one with 'gleichwertige Stimmen' (ballot equivalents)."""
    T = collections.defaultdict(set)
    for p in glob.glob(B + "council_scans/*/C17_bw_gr_*.json"):
        d = json.load(open(p))
        if "1975" in d["file"] and d["page"] > 99: continue      # later tables of the volume
        yr = re.search(r"gr_(\d{4})", d["file"])[1]
        for l in d["text"].splitlines():
            m = re.match(r"(\d{3})\|abs\|[^|]*\|(.*)$", l)
            if m: [T[yr, m[1], c.strip()].add(num(re.sub(r"[ .]", "", v))) for c, _, v in (x.partition("=") for x in m[2].split(";")) if v]
    # totals the models misread, read by eye on the scan (empty cell = 0)
    for r in csv.DictReader(open(B + "council_scans/bw_kreis_totals_seen.csv")): T[r["year"], r["kreis"], r["column"]] = {int(r["printed_total"])}
    return T
if __name__ == "__main__":
    R, why = load(); print(len(why), "rows dropped"); [print(" ", *w) for w in why if "misread" in w[3]]
    out = []; TOT = totals()
    for yr, files in {"1975": ["C17_bw_gr_1975"], "1980": ["C17_bw_gr_1980_A", "C17_bw_gr_1980_B"], "1984": ["C17_bw_gr_1984_A", "C17_bw_gr_1984_B"]}.items():
        n = 6 if yr == "1975" else 9; M = {c: r["u"] for (f, c), r in R.items() if f in files and len(c) == n and (n == 6 or c.endswith("000"))}
        kr = sorted({c[:3] for c in M}); print(yr, "municipalities", len(M), "Kreise", len(kr)); good = tot = 0
        for k in kr:
            mine = [u for m, u in M.items() if m[:3] == k]
            if len(mine) == 1: continue                  # Stadtkreise: one municipality, no total
            for c in map(str, range(1, 25 if yr != "1980" else 24)):
                s, t = sum(num(u.get(("abs", c))) for u in mine), TOT.get((yr, k, c), set()) - {0}
                if not s and not t: continue
                tot += 1; good += s in t
                if s not in t: n = min(t, key=lambda x: abs(x - s), default=0); out.append((yr, k, c, s, n, s - n))
        print("  column totals equal", good, "of", tot)
    csv.writer(open(B + "council_scans/kreis_differences.csv", "w")).writerows([("year", "kreis", "column", "sum_of_municipalities", "printed_total", "difference"), *out])
    for yr in ("1975", "1980", "1984"):
        g = collections.defaultdict(list); [g[o[1]].append(f"{o[2]}:{o[5]:+d}") for o in out if o[0] == yr]; print(yr, *[f"{k} {' '.join(v)}" for k, v in g.items()], sep="\n  ")
