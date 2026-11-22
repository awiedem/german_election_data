"""BB, MV, ST, SH, TH council sizes: contributed files + GERDA's own raw files."""
import os, re, sys, html as htmlmod
from collections import defaultdict
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pandas as pd
from common import CONTRIB, REPO, write_rows, pad_ags

RAW = os.path.join(REPO, "data/municipal_elections/raw")


def num(x):
    if x is None:
        return None
    if isinstance(x, float) and pd.isna(x):
        return None
    s = str(x).strip().replace("\xa0", "").replace(" ", "")
    if s in ("", "-", ".", "x", "X", "…", "nan", "[n]"):
        return None
    s = s.replace(",", ".")
    return int(round(float(s)))


def row(state, ags, name, year, date, total, kind, f, loc, stat="", lsum="", mv="", note=""):
    return dict(state=state, ags=ags, ags_name=name, election_year=year, election_date=date,
                seats_total=total, seats_statutory=stat, seats_list_sum=lsum, majority_vote=mv,
                source_kind=kind, source_file=f, source_locator=loc, note=note)


# ---------------------------------------------------------------- Brandenburg
BB_DATES = {2008: "2008-09-28", 2014: "2014-05-25", 2019: "2019-05-26", 2024: "2024-06-09"}
BB_FILES = {2008: "DL_BB_GV2008.xlsx", 2014: "DL_BB_GV2014.xlsx", 2019: "DL_BB_GV2019.xlsx",
            2024: "DL_BB_GVW2024.xlsx"}


def bb():
    out = []
    for y, fn in BB_FILES.items():
        p = os.path.join(CONTRIB, "Brandenburg", fn)
        xl = pd.ExcelFile(p)
        sheet = [s for s in xl.sheet_names if s not in ("Impressum", "Erläuterungen")]
        main = sheet[0]
        df = xl.parse(main, dtype=str)
        df.columns = [re.sub(r"\s+", " ", str(c)).strip() for c in df.columns]
        key = "ARS" if "ARS" in df.columns else "AGS"
        df = df[df["Stimmart"].str.strip() == "Gemeindevertretung"]
        if y in (2008, 2014):
            g = df.groupby(key)
            for ags, d in g:
                s = [num(v) for v in d["Sitze"]]
                out.append(row("12", pad_ags(ags), d["Gemeindename"].iloc[0].strip(), y, BB_DATES[y],
                               sum(v for v in s if v is not None), "contributed",
                               f"Brandenburg/{fn}", f"sheet {main}, sum of Sitze over all Wahlvorschläge",
                               lsum=sum(v for v in s if v is not None),
                               note="total = sum of seats of all lists"))
        else:
            mk = "Merkmal Kurzname"
            for ags, d in df.groupby(key):
                a = pad_ags(ags)
                if key == "ARS":
                    a = str(ags)[:5] + str(ags)[9:12]
                elif len(str(ags).strip()) == 10:  # 2019: AGS + 2-digit Amt suffix
                    a = str(ags).strip()[:8]
                if y == 2019:
                    tot = [num(v) for v in d.loc[d[mk].str.strip() == "Sitze", "Anzahl"]]
                else:
                    tot = [num(v) for v in d.loc[d[mk].str.strip() == "Sitze", "Sitze"]]
                    if not tot:  # one Gemeinde carries the total on the 'Gültig' row
                        tot = [num(v) for v in d.loc[d[mk].str.strip() == "Gültig", "Sitze"]]
                lists = d[d["Art des Wahl-vorschlags"].notna() & (d["Art des Wahl-vorschlags"].str.strip() != "")]
                ls = sum(v for v in (num(x) for x in lists["Sitze"]) if v is not None)
                assert len(tot) == 1, (y, ags, tot)
                out.append(row("12", a, d["Gemeindename"].iloc[0].strip(), y, BB_DATES[y], tot[0],
                               "contributed", f"Brandenburg/{fn}",
                               f"sheet {main}, Merkmal 'Sitze' row (total)",
                               lsum=ls))
        # Neuwahl sheets (e.g. 2016 Oderberg) -> separate rows
        for s in sheet[1:]:
            d = xl.parse(s, dtype=str)
            d.columns = [re.sub(r"\s+", " ", str(c)).strip() for c in d.columns]
            for ags, dd in d.groupby("AGS"):
                ls = sum(v for v in (num(x) for x in dd["Sitze"]) if v is not None)
                yr = int(re.search(r"(20\d\d)", s).group(1))
                out.append(row("12", pad_ags(ags), dd["Gemeindename"].iloc[0].strip(), yr, "", ls,
                               "contributed", f"Brandenburg/{fn}", f"sheet {s}", lsum=ls,
                               note=f"Neuwahl ({s}); total = sum of lists"))
    return out


# ---------------------------------------------------------------- Mecklenburg-Vorpommern
def mv():
    out = []
    p = os.path.join(CONTRIB, "MV/MV Mandate 2014.xlsx")
    d = pd.read_excel(p, sheet_name="Gem-Mandate", header=None, dtype=str)
    codes = list(d.iloc[7])
    ci = codes.index("C9")
    lst = [i for i, c in enumerate(codes) if isinstance(c, str) and re.fullmatch(r"C1[0-7]", c)]
    for _, r in d.iterrows():
        a = str(r[1]).strip()
        if not re.fullmatch(r"130\d{5}", a):
            continue
        ls = sum(v for v in (num(r[i]) for i in lst) if v is not None)
        out.append(row("13", a, str(r[2]).strip(), 2014, "2014-05-25", num(r[ci]), "contributed",
                       "MV/MV Mandate 2014.xlsx", "sheet Gem-Mandate, C9 Mandate insgesamt", lsum=ls))
    p = os.path.join(CONTRIB, "MV/MV Mandate 2019.xlsx")
    d = pd.read_excel(p, sheet_name="Gem-Mandate", header=None, dtype=str)
    codes = list(d.iloc[6])
    lst = [i for i, c in enumerate(codes) if isinstance(c, str) and re.fullmatch(r"M\d+", c)]
    assert len(lst) == 17, lst
    for _, r in d.iterrows():
        a = str(r[1]).strip()
        if not re.fullmatch(r"130\d{5}", a):
            continue
        ls = sum(v for v in (num(r[i]) for i in lst) if v is not None)
        out.append(row("13", a, str(r[2]).strip(), 2019, "2019-05-26", ls, "contributed",
                       "MV/MV Mandate 2019.xlsx", "sheet Gem-Mandate, sum of M1-M17", lsum=ls,
                       note="total = sum of seats of all lists (no total column)"))
    return out


# ---------------------------------------------------------------- Sachsen-Anhalt
def st_csv(fn, enc="cp1252"):
    p = os.path.join(CONTRIB, "Sachsen-Anhalt", fn)
    d = pd.read_csv(p, sep=";", dtype=str, encoding=enc)
    d.columns = [c.strip() for c in d.columns]
    return d


def st():
    out = []
    # contributed CSVs (Landeswahlleitung data files)
    for fn, year in [("gw09dat1(1).csv", 2009), ("gw10dat1.csv", 2010), ("gw14dat1.csv", 2014),
                     ("gw19dat1.csv", 2019), ("gw19dat2.csv", 2019), ("gw24_endg_20250910.csv", 2024)]:
        try:
            d = st_csv(fn)
        except UnicodeDecodeError:
            d = st_csv(fn, "utf-8")
        cols = list(d.columns)
        nr = "NR" if "NR" in cols else "AGS"
        dc = [c for c in cols if c.upper() in ("DATUM",) or c.startswith("Datum")][0]
        if "S" in cols:
            si = cols.index("S")
        else:  # 2024: S columns follow 'EB (Summe)' unnamed; locate by position of 2nd block
            si = cols.index("EB (Summe)") + 1
        scols = cols[si + 1:]
        scols = [c for c in scols if not c.startswith(("AGS 2014", "Name 2014"))]
        for _, r in d.iterrows():
            a = str(r[nr]).strip()
            if not re.fullmatch(r"15\d{6}", a):
                continue
            dt = pd.to_datetime(r[dc].strip(), dayfirst=True).strftime("%Y-%m-%d")
            ls = sum(v for v in (num(r[c]) for c in scols) if v is not None)
            out.append(row("15", a, str(r["NAME" if "NAME" in cols else "Name"]).strip(), int(dt[:4]), dt,
                           num(r[cols[si]]), "contributed", f"Sachsen-Anhalt/{fn}",
                           "column S (Sitze insgesamt)", lsum=ls,
                           note=("Nachwahl" if fn == "gw19dat2.csv" else "")))
    # GERDA's (= contributed, byte-identical) StaLA workbook 1994-2019.
    # Its sheet "2014-2015" has no date column. GERDA's copy of the
    # Landeswahlleitung file gw14dat1 dates every Gemeinde of it (216 on
    # 25.05.2014, Naumburg 15.06.2014, Stendal's repeat election 21.06.2015),
    # as 01_municipal_unharm.R does since December 2026.
    gw14 = pd.read_csv(os.path.join(RAW, "sachsen_anhalt/landeswahlleitung_gemeinderat/gw14dat1.csv"),
                       sep=";", dtype=str, encoding="cp1252")
    gw14.columns = [c.strip() for c in gw14.columns]
    assert gw14.NR.str.strip().is_unique and len(gw14) == 218
    gw14_date = {a.strip(): pd.to_datetime(dt.strip(), dayfirst=True).strftime("%Y-%m-%d")
                 for a, dt in zip(gw14.NR, gw14.DATUM)}
    f = "data/municipal_elections/raw/sachsen_anhalt/originals/Gemeinderat_Stimmen_Sitze_1994_2019.xlsx"
    xl = pd.ExcelFile(os.path.join(REPO, f))
    n_1415 = 0
    for s in xl.sheet_names:
        d = xl.parse(s, header=None, dtype=str)
        h2 = [str(x) for x in d.iloc[2]]
        h4 = [str(x) for x in d.iloc[4]]
        ti = [i for i, x in enumerate(h2) if re.match(r"^Sitze\s+(insge|zusamm)", x)]
        assert len(ti) == 1, (s, ti)
        ti = ti[0]
        di = h2.index("Wahldatum") if "Wahldatum" in h2 else None
        seat_cols = [i for i, x in enumerate(h4) if x.strip() == "Sitze" and i > ti]
        for _, r in d.iloc[5:].iterrows():
            a = str(r[0]).strip()
            if not re.fullmatch(r"15\d{6}", a):
                continue
            if di is not None:
                dt = pd.to_datetime(r[di]).strftime("%Y-%m-%d")
            elif s == "2014-2015":
                dt = gw14_date[a]
                n_1415 += 1
            else:
                dt = {"2019": "2019-05-26", "1999": "1999-06-13", "1994": "1994-06-12"}[s]
            yr = int(dt[:4])
            ls = sum(v for v in (num(r[i]) for i in seat_cols) if v is not None)
            out.append(row("15", a, str(r[1]).strip(), yr, dt, num(r[ti]), "gerda_raw", f,
                           f"sheet {s}, column '{h2[ti][:20]}'", lsum=ls))
    assert n_1415 == 218, n_1415
    return out


# ---------------------------------------------------------------- Schleswig-Holstein
def sh():
    out = []
    f = "data/municipal_elections/raw/schleswig_holstein/Originals/sh_gemeindewahlen_2018.xlsx"
    d = pd.read_excel(os.path.join(REPO, f), header=None, dtype=str, usecols=range(8))
    for _, r in d.iloc[5:].iterrows():
        k = str(r[3]).strip()
        if not k.isdigit():
            continue
        out.append(row("01", pad_ags(k), str(r[4]).strip(), 2018, "2018-05-06", num(r[6]), "gerda_raw", f,
                       "Tabelle1, 'Tatsächlich vergebene Sitze'", stat=num(r[5]) if num(r[5]) is not None else ""))
    fn = "Schleswig-Holstein/e_Gemeindewahlen_Sitzverteilung_nach_Geschlecht_KMWSH-2023.xlsx"
    d = pd.read_excel(os.path.join(CONTRIB, fn), header=None, dtype=str)
    acc, names = defaultdict(int), {}
    for _, r in d.iterrows():
        k = str(r[0]).strip()
        if len(k) == 12 and k.isdigit():
            a = k[:5] + k[9:12]
        elif len(k) == 5 and k.isdigit():
            a = k + "000"
        else:
            continue
        v = num(r[4])
        acc[a] += v or 0
        names[a] = str(r[1]).strip()
    for a, v in acc.items():
        out.append(row("01", a, names[a], 2023, "2023-05-14", v, "contributed", fn,
                       "Tabelle1, sum of Sitze over all groups", lsum=v,
                       note="total = sum of seats of all lists"))
    return out


# ---------------------------------------------------------------- Thüringen
TH_DATES = {1994: "1994-06-12", 1999: "1999-06-13", 2004: "2004-06-27", 2009: "2009-06-07",
            2014: "2014-05-25", 2019: "2019-05-26", 2024: "2024-05-26"}


def th_html_rows(p):
    raw = open(p, "rb").read().decode("iso-8859-1")
    body = raw.split("<tbody", 1)[-1] if "<tbody" in raw else raw
    rows = []
    for tr in re.split(r"<tr[^>]*>", body)[1:]:
        cells = re.split(r"<t[dh][^>]*>", tr)[1:]
        cells = [htmlmod.unescape(re.sub(r"<[^>]+>", "", c)).strip() for c in cells]
        rows.append(cells)
    head = re.split(r"<tr[^>]*>", raw.split("<tbody", 1)[0])
    return rows


def th():
    out = []
    for y in (1994, 1999, 2004, 2009, 2014, 2019):
        fn = f"Thüringen/Gemeinderatswahl {y} in Thüringen.xls"
        rows = th_html_rows(os.path.join(CONTRIB, fn))
        n = 0
        for c in rows:
            if len(c) < 6 or not re.fullmatch(r"\d{2,3}", c[0] or "") or not re.fullmatch(r"\d{5}", c[1] or ""):
                continue
            if len(c) == 17:   # 1994-2004 layout: no 'Anzahl der Stimmbezirke' column
                c = c[:3] + [""] + c[3:]
            a = "160" + c[1]
            mvote = "1" if c[5].strip().lower() in ("x", "ja", "1", "mw") else ("0" if c[5].strip() == "" else c[5])
            out.append(row("16", a, c[2], y, TH_DATES[y], num(c[4]), "contributed", fn,
                           "HTML table 'Gemeindeergebnisse - Sitze', column 'Zu vergebene Sitze'",
                           mv=mvote))
            n += 1
        assert n > 500, (y, n)
        # GERDA raw
        f = f"data/municipal_elections/raw/thueringen/thueringen_{y}_sitze.xlsx"
        d = pd.read_excel(os.path.join(REPO, f), dtype=str)
        assert list(d.columns[:3]) == ["Kreis", "Gemeinde", "Gemeindename"] and "Sitze" in d.columns, d.columns[:6]
        mwc = list(d.columns)[list(d.columns).index("Sitze") + 1]
        for _, r in d.iterrows():
            g = str(r["Gemeinde"]).strip()
            if not g.isdigit():
                continue
            out.append(row("16", "160" + g.zfill(5), str(r["Gemeindename"]).strip(), y, TH_DATES[y],
                           num(r["Sitze"]), "gerda_raw", f, "column Sitze (zu vergebende Sitze)",
                           mv=("1" if str(r[mwc]).strip() not in ("nan", "") else "")))
    # 2024: GWInfoG2024.xlsx (= GERDA raw thueringen_2024.xlsx): 'Zu vergebende Sitze' per Gemeinde block
    f = "data/municipal_elections/raw/thueringen/thueringen_2024.xlsx"
    xl = pd.ExcelFile(os.path.join(REPO, f))
    for s in xl.sheet_names:
        if not s.startswith("Gemeinderatswahl Kreis"):
            continue
        d = xl.parse(s, header=None, dtype=str)
        cur = None
        for _, r in d.iterrows():
            if str(r[0]).strip().isdigit() and str(r[1]).strip().isdigit():
                cur = ("160" + str(r[0]).strip()[-2:] + str(r[1]).strip().zfill(3), str(r[2]).strip())
            lab = str(r[3]).strip()
            if cur and lab.startswith("Zu vergebende Sitze"):
                out.append(row("16", cur[0], cur[1], 2024, TH_DATES[2024], num(r[6]), "gerda_raw", f,
                               f"sheet {s}, 'Zu vergebende Sitze'",
                               note="file byte-identical to contributed Thüringen/GWInfoG2024.xlsx"))
    return out


if __name__ == "__main__":
    which = sys.argv[1:] or ["bb", "mv", "st", "sh", "th"]
    for w in which:
        write_rows(globals()[w](), w)
