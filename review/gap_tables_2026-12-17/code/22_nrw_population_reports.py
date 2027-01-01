"""Boundary changes to 1 Jan 1975 from "Die Wohnbevölkerung der Gemeinden Nordrhein-Westfalens am 31. Dez. 1974" (Statistische Berichte A I 2), table 5.
For every municipality of 1 Jan 1975: new code, the old units and ceded parts it consists of, their population and area, old code.
Also the official keys and populations of all municipalities in mid and end 1971 (boundaries of 1970/71), table 2 of issues hj 1/71 and hj 2/71.
Output: nrw_population_reports/changes_1975.csv, nrw_population_reports/keys_1971.csv. Run from the staging folder: python3 code/22_nrw_population_reports.py"""
import re, html, subprocess, collections
import pandas as pd
P = "nrw_population_reports/"
def num(s): return int(re.sub(r"\D", "", s)) if s and re.search(r"\d", s) else None
def ar(s): s = re.sub(r"\s", "", s or "").replace(".", ","); return float(s.replace(",", ".")) if re.fullmatch(r"\d+(,\d+)?", s) else None
rows, cur, kind, skipped = [], None, None, []
TLW = re.compile(r"[\(\{\[lh\\]{0,2}\s?t?[l!1]?[tl!]?w[.,]?\s?[\)l\}1!\]]?\.?(?=\s|$)|\(ttw.*?(?=\s{2}|$)")
SKIP = re.compile(r"bevöl ?kerung|Schl.sselz|nderungen|Verwaltungsbezirk|Anmerkung|^\s*Gemeinde +\w?\)|bevölkerung|Art der|Eingliederung, Z|denen Teil|schl.ssel")
for p in range(29, 66):
    L = subprocess.run(["pdftotext", "-layout", "-f", str(p), "-l", str(p), P+"1974_02.pdf", "-"], capture_output=True, text=True).stdout.splitlines()
    ends = sorted(len(l.rstrip()) for l in L if re.search(r"\d[.,]\s?\d\d\s+\d{3} ?\d{3}\s*$", l)); col = ends[len(ends)//2]   # right edge of the old code on this page
    for l in L:
        if not l.strip() or SKIP.search(l) or re.fullmatch(r"\s*\d{1,2}\s*", l) or re.fullmatch(r"\s*\W+\s*", l): continue
        l = re.sub(r"^(\s*)noch: .*?(\s{3,}|$)", lambda m: " "*len(m[0]), l)
        if not l.strip(): continue
        m = re.match(r"^\s{0,9}(\d{3}) ?(\d{3})(?=\s|$)(.*)$", l)
        if m: cur = "05"+m[1]+m[2]; kind = None; l = " "*9+m[3]
        if not l.strip(): continue
        rest, code, area, pop = l.rstrip(), None, None, None
        x = re.search(r"\s(\d{3}) ?(\d{3})$", rest)
        if x and len(rest) > col-5: code = "05"+x[1]+x[2]; rest = rest[:x.start()].rstrip()
        x = re.search(r"\s(\d{1,3}(?: \d{3})?[.,]\s?\d\d)$", rest)
        if x and x.start() > col-35: area = ar(x[1]); rest = rest[:x.start()].rstrip()
        x = re.search(r"\s(\d{1,3}(?:[ .]\d{3})+|\d{1,7})$", rest)
        if x and x.start() > col-48: pop = num(x[1]); rest = rest[:x.start()].rstrip()
        t = TLW.search(rest, 45); tlw = bool(t)
        if t: rest = rest[:t.start()].rstrip()
        k = re.match(r"^\s*(?:\S\s+)?(?:der|des|dar|del-) ?(Teil)?[Gg]emeinden?$", rest)
        if k: kind = "part" if k[1] else "whole"; continue
        base = re.match(r"^(.*?)\s+([KO0])(?:\s+\S{1,2})?$", rest) if not re.match(r"^\s{30,}\w{2}", rest) else None
        name = (base[1] if base else rest).strip()
        if re.match(r"(Reg\.|Kreis |.*[Kk]reis$|Nordrhein|Selfkant)", name) and not code: skipped.append((p, name, pop, area)); continue
        if not base and name and not code and pop is None and area is None and len(l)-len(l.lstrip()) < 25: continue   # name of the new municipality on its own line
        typ = "base" if base else "total" if not name else kind or "?"
        rows.append(dict(page=p, ags_1975=cur, type=typ, name=name, tlw=tlw, pop=pop, area=area, old=code))
R = pd.DataFrame(rows)
# rows the text layer misplaces or garbles; read off the page. (ags_1975, name, population, area, old code, type, ceded a part)
FIX = {"05358052": [("Erftstadt, Stadt", 1361, 12.87, "05333111", "part", 0)], "05170016": [("Voerde (Ndrh.)", 0, .40, "05231113", "part", 0)],
 "05362032": "from 05362028", "05366036": [("Heimbach, Stadt", 0, .05, "05339126", "part", 0)], "05374052": [("Wipperfürth, Stadt", 13747, 44.64, "05336114", "base", 0)],
 "05378004": [("Bergisch Gladbach, Stadt", 51708, 31.95, "05336112", "base", 1), ("Bensberg, Stadt", 42627, 49.25, "05336111", "whole", 1)],
 "05378008": [("Burscheid, Stadt", 15854, 27.29, "05139113", "base", 1)],
 "05378012": [("Kürten", 7525, 27.23, "05336312", "base", 0), ("Bechen", 2714, 15.26, "05336311", "whole", 1), ("Olpe", 2235, 19.89, "05336313", "whole", 1)],
 "05378016": [("Leichlingen, Stadt", 20272, 25.40, "05139116", "base", 1)], "05566004": [("Altenberge", 6479, 62.57, "05538115", "base", 0)],
 "05554008": [("Liedern", 958, 10.62, "05533416", "whole", 0)], "05554028": [("Borken, Stadt", 237, .68, "05533112", "part", 0)],
 "05974040": [("Soest, Stadt", 40501, 85.85, "05840115", "base", 0)],
 "05958044": [("Sundern (Sauerland), Stadt", 9970, 13.14, "05832516", "base", 0)]}
i = R.index[(R.ags_1975 == "05362028") & (R.page == 38)]; R.loc[i, "ags_1975"] = "05362032"     # printed code begins with a lost digit
R = R[~(R.old.isna() & (R.type != "total"))]
R = R[~((R.type == "total") & (R["pop"].isna() | R.area.isna() | ((R.ags_1975 == "05378012") & (R["pop"] < 14340)) | ((R.ags_1975 == "05958044") & (R["pop"] == 9970)) | R["pop"].isin([406339, 242174, 431868])))]
R.loc[(R.type == "total") & (R.ags_1975 == "05558036"), "pop"] = 7420
R = pd.concat([R, pd.DataFrame([dict(page=0, ags_1975=k, type=t, name=n, tlw=bool(c), pop=q, area=a, old=o) for k, v in FIX.items() if isinstance(v, list) for n, q, a, o, t, c in v])])
def put(new, code, **k):
    q = (R.ags_1975 == new) & (R.old == code); assert q.sum() == 1, (new, code, q.sum())
    for c, v in k.items(): R.loc[q, c] = v
R = R.reset_index(drop=True)
R = R[~(R["name"].fillna("").str.contains("95B|237  "))]
put("05154044", "05138113", pop=7579, area=44.70); put("05958044", "05832517", pop=1147, area=9.38, name="Westenfeld")
put("05958032", "05837514", pop=1688); put("05378016", "05139115", pop=2, area=.11)
# misprinted or misread old codes, settled with the population list of the same report (table 2)
for new, wrong, right in (("05158032", "05132122", "05132121"), ("05554064", "05533112", "05533312"), ("05758028", "05736117", "05735117"), ("05958012", "05832219", "05833219")): put(new, wrong, old=right)
R.loc[(R.ags_1975 == "05958032") & R["name"].str.startswith("Freienohl", na=False), ["old", "name", "tlw"]] = ["05832313", "Freienohl (Sauerland)", True]
R["name"] = R["name"].fillna("").str.replace(r"\s{2,}.*$", "", regex=True)
R["pop"] = R["pop"].fillna(0)
# erratum to table 5, issue hj 2/75, p. 31: a part of Meerbusch with 34 inhabitants went to Neuss
put("05162022", "05134131", pop=50597, area=65.00)
R = pd.concat([R, pd.DataFrame([dict(page=0, ags_1975="05162024", type="part", name="Meerbusch, Stadt", tlw=False, pop=34, area=.62, old="05134131")])], ignore_index=True)
R.loc[(R.ags_1975 == "05162024") & (R.type == "total"), ["pop", "area"]] = [147867, 99.38]
D = R[R.type != "total"].groupby("ags_1975")["pop"].sum() - R[R.type == "total"].groupby("ags_1975")["pop"].sum()
print("table 5: rows", len(R), "; municipalities", R.ags_1975.nunique(), "; old units", R[R.type != "total"].old.nunique(), "; blocks that miss their printed population total:", D[D.abs() > 0].to_dict())
R.assign(type=R.type.replace("?", "")).rename(columns=dict(old="ags_1974", tlw="ceded_parts", pop="population", area="area_km2", page="pdf_page")).astype({"population": int}).to_csv(P+"changes_1975.csv", index=False)

# ---- keys of 1970/71 ---------------------------------------------------------------------------
TR = str.maketrans("lIi|![]oO}{SBJ", "11111110031583")   # letters the text layer has for digits
def lines(f, p, tol=4.5):
    t = subprocess.run(["pdftotext", "-bbox", "-f", str(p), "-l", str(p), f, "-"], capture_output=True, text=True).stdout
    W = sorted(((float(a), (float(b)+float(d))/2, html.unescape(w)) for a, b, c, d, w in re.findall(r'<word xMin="([\d.]+)" yMin="([\d.]+)" xMax="([\d.]+)" yMax="([\d.]+)">(.*?)</word>', t)), key=lambda w: w[1])
    L = []
    for x, y, w in W:
        if L and abs(y-L[-1][0]) < tol: L[-1][1].append((x, w)); L[-1][0] += (y-L[-1][0])/len(L[-1][1])
        else: L.append([y, [(x, w)]])
    return [(y, sorted(ws)) for y, ws in L]
K = []
for f, pages, issue in (("1970_1971_01.pdf", range(10, 43), "hj 1/71"), ("1971_02.pdf", range(8, 44), "hj 2/71")):
    for p in pages:
        for y, ws in lines(P+f, p):
            if y < 150: continue
            t = [w for _, w in ws]; one = re.sub(r"\W", "", t[0].translate(TR)); two = re.sub(r"\W", "", "".join(t[:2]).translate(TR))
            key, rest = (one, t[1:]) if re.fullmatch(r"\d{6}", one) else (two, t[2:]) if re.fullmatch(r"\d{3}", one) and re.fullmatch(r"\d{6}", two) else (None, t)
            if ws[0][0] > 140: key = None
            i = next((i for i, w in enumerate(rest) if re.search(r"\d[,.]\d|^\d+,$", w.translate(TR))), len(rest))
            name = re.sub(r"[\s.•,·]+$", "", re.sub(r"(\s[.•,·]+)+", " ", " "+" ".join(rest[:i])+" ")).strip(); nums = " ".join(rest[i:])
            if key: K.append(dict(issue=issue, pdf_page=p, key="05"+key, name=name, figures=nums))
            elif K and K[-1]["pdf_page"] == p and nums and not K[-1]["figures"]: K[-1]["name"] += " "+name; K[-1]["figures"] = nums
K = pd.DataFrame(K); K.to_csv(P+"keys_1971.csv", index=False); print("keys 1971:", len(K), K.issue.value_counts().to_dict())
