"""Council sizes (seats_total) for Hessen, Rheinland-Pfalz, Baden-Württemberg.

Reads the contributed files (CONTRIB) and GERDA's own raw files (REPO, read only)
and writes out/he.csv, out/rp.csv, out/bw.csv in the common schema, plus
out/he_rp_bw_checks.txt with every check result. Run:
    python3 code/municipality_elections/00_council_seats_total.py (runs parse_he_rp_bw.py)
"""
import csv
import os
import re
import subprocess
import sys
import warnings
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pandas as pd  # noqa: E402

from common import CONTRIB, REPO, OUT_DIR, pad_ags, write_rows  # noqa: E402

warnings.filterwarnings("ignore")
RAW = os.path.join(REPO, "data", "municipal_elections", "raw")
TMP = os.path.join(OUT_DIR, "cache")
LOG = []


def log(*a):
    s = " ".join(str(x) for x in a)
    LOG.append(s)
    print(s)


def num(x):
    """Cell -> int, with '-', '—', 'x', '', NaN -> None; '—'/'-' are exact zero in
    these sources but we keep None so callers decide; use num0 for zero."""
    if x is None:
        return None
    if isinstance(x, float):
        if pd.isna(x):
            return None
        return int(round(x))
    if isinstance(x, int):
        return x
    s = str(x).strip().replace(" ", "").replace(" ", "")
    if s in ("", "-", "—", "–", "x", "X", ".", "nan"):
        return None
    s = s.replace(",", ".")
    try:
        f = float(s)
    except ValueError:
        return None
    return int(round(f))


def num0(x):
    v = num(x)
    return 0 if v is None else v


def row(state, ags, name, year, date, total, statutory, list_sum, mv, kind, f, loc, note=""):
    return {
        "state": state, "ags": ags, "ags_name": name, "election_year": int(year),
        "election_date": date or "", "seats_total": "" if total is None else int(total),
        "seats_statutory": "" if statutory is None else int(statutory),
        "seats_list_sum": "" if list_sum is None else int(list_sum),
        "majority_vote": mv, "source_kind": kind, "source_file": f,
        "source_locator": loc, "note": note,
    }


def rel_raw(p):
    return os.path.relpath(p, REPO)


# ----------------------------------------------------------------------------
# HESSEN
# ----------------------------------------------------------------------------

def he_csv_2021():
    f = "Hessen/Sitze_Stimmen_2021.csv"
    lines = open(os.path.join(CONTRIB, f), encoding="cp1252").read().splitlines()
    hdr = lines[1].split(";")
    seat_idx = [i for i, h in enumerate(hdr) if h.endswith("-Sitze")]
    out = []
    for ln in lines[3:]:
        p = ln.split(";")
        if len(p) < 13 or not re.fullmatch(r"\d{6}", p[1].strip()):
            continue
        seats = [num(p[i]) if i < len(p) else None for i in seat_idx]
        present = [s for s in seats if s is not None]
        tot = sum(present) if present else None
        note = "no printed total; seats_total = sum of all list seats (parties + WG1-16)"
        mv = ""
        if tot is None:
            note = "no seats printed for any list (Mehrheitswahl Gemeinde?); seats_total unknown"
        out.append(row("06", "06" + p[1].strip(), p[2].strip(), 2021, "2021-03-14", tot, None, tot,
                       mv, "contributed", f, "csv rows; '<list>-Sitze' columns", note))
    return out


def he_xlsx_2016():
    f = "Hessen/Gemeindewahl_2016.xlsx"
    d = pd.read_excel(os.path.join(CONTRIB, f), sheet_name="Gemeindewahl 2016", header=None)
    # header: row 1 group labels, row 2 party/sub labels, row 3 sub-sub, row 5 measure
    assert str(d.iat[1, 14]).startswith("Sitze"), d.iat[1, 14]
    sitze_cols = [c for c in range(d.shape[1]) if str(d.iat[5, c]).strip() == "Sitze"]
    # WG insg. column = the 'Sitze' col of the group whose row-2 label is 'WG insg.'
    grp = {}
    cur = None
    for c in range(16, d.shape[1]):
        lab2 = d.iat[2, c]
        lab3 = d.iat[3, c]
        if pd.notna(lab2) and str(lab2).strip() not in ("darunter",):
            cur = str(lab2).strip()
        if pd.notna(lab3):
            cur = "sub:" + str(lab3).strip()
        grp[c] = cur
    wg_tot = [c for c in sitze_cols if grp.get(c) == "WG insg."]
    assert len(wg_tot) == 1, wg_tot
    wg_tot = wg_tot[0]
    top_cols = [c for c in sitze_cols if c <= wg_tot]
    wg_items = [c for c in sitze_cols if c > wg_tot and str(grp.get(c, "")).startswith("sub:WG")]
    out, checks = [], []
    for r in range(6, d.shape[0]):
        key = str(d.iat[r, 1]).strip()
        if not re.fullmatch(r"\d{6}", key):
            continue
        tot = num(d.iat[r, 14])
        ls = sum(num0(d.iat[r, c]) for c in top_cols)
        wgsum = sum(num0(d.iat[r, c]) for c in wg_items)
        if num0(d.iat[r, wg_tot]) != wgsum:
            checks.append(f"HE2016 xlsx {key}: WG insg. {num0(d.iat[r, wg_tot])} != sum WG1.. {wgsum}")
        note = ""
        out.append(row("06", "06" + key, str(d.iat[r, 2]).strip(), 2016, "2016-03-06", tot, None, ls,
                       "", "contributed", f, "sheet 'Gemeindewahl 2016', col 'Sitze insgesamt'", note))
    return out, checks


def he_pdf_2011_2016():
    f = "Hessen/Sitze_2011_2016.pdf"
    os.makedirs(TMP, exist_ok=True)
    txt = os.path.join(TMP, "he2016.txt")
    if not os.path.exists(txt):
        subprocess.run(["pdftotext", "-layout", os.path.join(CONTRIB, f), txt], check=True)
    lines = open(txt, encoding="utf-8").read().splitlines()
    # table 8 starts at its first page heading and ends at table 9
    start = next(i for i, l in enumerate(lines) if "8. Verteilung der Sitze bei den Gemeindewahlen 2016 und 2011" in l
                 and i > 1000)
    end = next(i for i, l in enumerate(lines) if "9. Stimmen und Sitze der Wählergruppen bei den Gemeindewahlen" in l
               and i > start)
    out, checks = [], []
    key = name = None
    kreis = None
    kreis_tot = {}
    gem_sum = defaultdict(int)
    page = None
    for i in range(start, end):
        l = lines[i]
        m = re.match(r"^\s*(\d{6})\s+(\S.*?)\s*$", l)
        if m and not re.search(r"\d{2,}\s*$", m.group(2)):
            key, name = m.group(1), m.group(2)
            continue
        mk = re.match(r"^\s*(\d{3})\s+([A-ZÄÖÜ][^\d]*?)\s*$", l)
        if mk:
            kreis = mk.group(1)
            key = None
            continue
        mi = re.match(r"^\s*(2016|2011)\s+insg\.\s+(.*)$", l)
        if not mi:
            continue
        yr = int(mi.group(1))
        toks = mi.group(2).split()
        if key is None:
            if kreis and len(toks) >= 1 and (kreis, yr) not in kreis_tot:
                # Kreis line: Kreise have < 1000 seats, so the first token is the total
                kreis_tot[(kreis, yr)] = num(toks[0])
            continue
        if len(toks) != 18:
            checks.append(f"HE PDF {key} {yr}: {len(toks)} tokens, expected 18: {toks}")
            continue
        vals = [0 if t in ("—", "-", "–") else int(t) for t in toks]
        tot = vals[0]
        ls = sum(vals[1:16]) + vals[17]  # 14 parties + WG + Sonstige (excl. 'darunter FREIE WÄHLER')
        gem_sum[(key[:3], yr)] += tot
        out.append(row("06", "06" + key, name, yr, "2016-03-06" if yr == 2016 else "2011-03-27", tot, None, ls, "",
                       "contributed", f, "Tabelle 8 'Verteilung der Sitze bei den Gemeindewahlen 2016 und 2011'",
                       "" if yr == 2016 else "2011 = comparison column of the 2016 report, on 2016 Gemeinde keys"))
        if yr == 2011:
            key = None
    for (k, yr), t in sorted(kreis_tot.items()):
        if gem_sum.get((k, yr)) != t:
            checks.append(f"HE PDF Kreis {k} {yr}: Kreis line {t} != sum of Gemeinden {gem_sum.get((k, yr))}")
    checks.append(f"HE PDF Kreis totals checked: {len(kreis_tot)} Kreis-years, "
                  f"{sum(1 for kk, t in kreis_tot.items() if gem_sum.get(kk) == t)} agree")
    return out, checks


def he_compare_gerda_2016():
    a = pd.read_excel(os.path.join(CONTRIB, "Hessen", "Gemeindewahl_2016.xlsx"), sheet_name="Gemeindewahl 2016", header=None)
    b = pd.read_excel(os.path.join(RAW, "hessen", "hessen_2016.xlsx"), sheet_name="Gemeinde", header=None)
    same = a.shape == b.shape and a.astype(str).equals(b.astype(str))
    return [f"HE 2016 contributed xlsx vs GERDA raw/hessen/hessen_2016.xlsx sheet 'Gemeinde': "
            f"shapes {a.shape} / {b.shape}, all cells identical: {same}"]


def he_gerda_raw():
    p = os.path.join(RAW, "hessen", "Original", "Gemeindewahlen ab 1989.xlsx")
    xl = pd.ExcelFile(p)
    out, checks = [], []
    dates = {1993: "1993-03-07", 1997: "1997-03-02", 2001: "2001-03-18", 2006: "2006-03-26",
             2011: "2011-03-27", 2016: "2016-03-06", 2021: "2021-03-14"}
    for s in xl.sheet_names:
        if not re.fullmatch(r"\d{4}", s):
            continue
        d = xl.parse(s, header=None)
        sc = [c for c in range(d.shape[1]) if str(d.iat[1, c]).replace("\n", " ").startswith("Sitze ins")]
        if not sc:
            checks.append(f"HE GERDA raw sheet {s}: no 'Sitze insgesamt' column")
            continue
        sc = sc[0]
        kc = max(range(3), key=lambda c: d.iloc[:, c].astype(str).str.fullmatch(r"\d{6}").sum())
        # header row can sit one column left of the data (2006): align on 'Wahlberechtigte'
        wb = [c for c in range(d.shape[1]) if str(d.iat[1, c]).startswith("Wahlberech")][0]
        shift = (kc + 2) - wb
        if shift:
            checks.append(f"HE GERDA raw sheet {s}: header row offset by {shift} column(s) from the data; corrected")
        sc += shift
        land = None
        tot_sum = 0
        for r in range(4, d.shape[0]):
            k = str(d.iat[r, kc]).strip()
            nm = str(d.iat[r, kc + 1]).strip()
            if nm.startswith("Land Hessen") or str(d.iat[r, kc]).startswith("Land Hessen"):
                land = num(d.iat[r, sc])
            if not re.fullmatch(r"\d{6}", k):
                continue
            t = num(d.iat[r, sc])
            tot_sum += t or 0
            out.append(row("06", "06" + k, nm, int(s), dates.get(int(s), ""), t, None, None, "",
                           "gerda_raw", rel_raw(p), f"sheet '{s}', col 'Sitze insgesamt'"))
        checks.append(f"HE GERDA raw {s}: {sum(1 for o in out if o['election_year'] == int(s))} Gemeinden, "
                      f"sum {tot_sum}, Land row {land}")
    return out, checks


# ----------------------------------------------------------------------------
# RHEINLAND-PFALZ
# ----------------------------------------------------------------------------

def rp_ags(schl):
    s = str(schl).strip()
    assert re.fullmatch(r"\d{8}", s), s
    return "07" + s[:3] + s[5:]


def rp_backcast_flags(rows):
    """Flag rows whose 2025 code covered several Gemeinden at election time: the StaLA
    back-cast then sums several councils. Uses GERDA's 1990-2025 crosswalk (year 1990
    stands in for 1984/1989)."""
    cw = pd.read_csv(os.path.join(REPO, "data", "crosswalks", "final", "ags_1990_to_2025_crosswalk.csv"),
                     dtype={"ags": str, "ags_25": str})
    cw = cw[cw["ags"].str.startswith("07") & (cw["pop_cw"] >= 0.5)]  # whole donors, not small transfers
    g = cw.groupby(["year", "ags_25"])["ags"].nunique()
    multi = {(int(y), a): n for (y, a), n in g.items() if n > 1}
    flagged = []
    for r in rows:
        y = max(1990, r["election_year"])
        n = multi.get((y, r["ags"]))
        if n:
            r["note"] = (r["note"] + "; " if r["note"] else "") + \
                f"BACK-CAST SUM: {n} Gemeinden of {y} lie in this 2025 code, seats_total adds their councils"
            flagged.append(f"  {r['ags']} {r['election_year']} {r['ags_name']} seats_total={r['seats_total']} "
                           f"({n} Gemeinden; {r['source_file'].split('/')[-1]})")
    return flagged


def rp_contrib():
    f = "RLP/Stadt-und_Gemeinderäte_Ratssitze_2014_2019.xlsx"
    out, checks = [], []
    for s, date in (("2014", "2014-05-25"), ("2019", "2019-05-26")):
        d = pd.read_excel(os.path.join(CONTRIB, f), sheet_name=s, header=None)
        assert str(d.iat[7, 27]).startswith("Sitze insgesamt"), d.iat[7, 27]
        assert "Mehrheits" in str(d.iat[8, 41]), d.iat[8, 41]
        for r in range(10, d.shape[0]):
            m = re.match(r"^\s*(\d{8})\s+(.*)$", str(d.iat[r, 0]))
            if not m:
                continue
            tot = num(d.iat[r, 27])
            comps = [num(d.iat[r, c]) for c in range(28, 42)]
            ls = sum(v for v in comps if v is not None) if any(v is not None for v in comps) else None
            mvs = num0(d.iat[r, 41])
            lists = sum(v or 0 for v in comps[:-1])
            mv = "1" if mvs > 0 and lists == 0 else ("0" if lists > 0 and mvs == 0 else ("" if tot is None else "mixed"))
            note = ""
            if mv == "mixed":
                note = "seats in both the Mehrheitswahl column and list columns"
                mv = ""
            if tot is None:
                note = "Sitze insgesamt printed as '-'"
            if tot is not None and ls is not None and tot != ls:
                checks.append(f"RP contrib {s} {m.group(1)} {m.group(2).strip()}: Sitze insgesamt {tot} > "
                              f"sum of the 14 printed seat columns {ls} (no seat column for FW, Tierschutz, PARTEI, Volt ...)")
            out.append(row("07", rp_ags(m.group(1)), m.group(2).strip(), int(s), date, tot, None, None, mv,
                           "contributed", f, f"sheet '{s}', col 'Sitze insgesamt' (Schlüssel {m.group(1)})",
                           "; ".join(x for x in (note, "StaLA Sonderauswertung on post-election (2025) boundaries; "
                                                 "seat columns incomplete, so no seats_list_sum") if x)))
    return out, checks


def rp_gerda_raw():
    p = os.path.join(RAW, "rlp", "stala_hist", "RLP_Gemeinderatswahlen_1969-2019_StaLA.xlsx")
    d = pd.read_excel(p, sheet_name="GR_Parteistimmen_Gemeindeebene", header=None)
    assert str(d.iat[3, 59]) == "SPD" and str(d.iat[2, 59]).startswith("Sitze"), (d.iat[2, 59], d.iat[3, 59])
    assert str(d.iat[3, 86]) == "Gesamtsumme" and str(d.iat[3, 75]) == "Mehrheitswahl"
    out, checks = [], []
    key = name = None
    for r in range(4, d.shape[0]):
        if pd.notna(d.iat[r, 0]):
            key, name = str(d.iat[r, 0]).strip(), str(d.iat[r, 1]).strip()
        st = str(d.iat[r, 2]).strip()
        m = re.fullmatch(r"(\d{2})\.(\d{2})\.(\d{4})", st)
        if not m or key is None:
            continue
        yr = int(m.group(3))
        if yr < 1984:
            continue  # no seats before 1984 in this workbook
        tot = num(d.iat[r, 86])
        comps = [num(d.iat[r, c]) for c in range(59, 86)]
        ls = sum(v for v in comps if v is not None) if any(v is not None for v in comps) else None
        mvs = num0(d.iat[r, 75])
        lists = sum(v or 0 for i, v in enumerate(comps) if 59 + i != 75)
        note = "StaLA Sonderauswertung back-cast onto the 2025 Gemeinde boundaries"
        if mvs > 0 and lists == 0:
            mv = "1"
        elif lists > 0 and mvs == 0:
            mv = "0"
        else:
            mv = ""
            if mvs > 0 and lists > 0:
                note += "; seats in both Mehrheitswahl and list columns (back-cast of merged units)"
        if tot is not None and ls is not None and tot != ls:
            checks.append(f"RP StaLA {key} {yr}: Gesamtsumme {tot} != sum of seat columns {ls}")
        out.append(row("07", rp_ags(key), name, yr, f"{m.group(3)}-{m.group(2)}-{m.group(1)}", tot, None, ls, mv,
                       "gerda_raw", rel_raw(p), "sheet 'GR_Parteistimmen_Gemeindeebene', Sitzverteilung 'Gesamtsumme'",
                       note))
    return out, checks


# ----------------------------------------------------------------------------
# BADEN-WÜRTTEMBERG
# ----------------------------------------------------------------------------

def bw_long(path, kind, relpath, year):
    """Long Tabelle1 format (2009, 2014): one row per Gemeinde x Bezeichnung."""
    d = pd.read_excel(path, sheet_name="Tabelle1", header=None)
    hdr = {c: " / ".join(str(d.iat[r, c]).replace("\n", " ") for r in range(1, 6) if pd.notna(d.iat[r, c]))
           for c in range(d.shape[1])}
    assert hdr[7].startswith("Bezeichnung") and hdr[8].startswith("insgesamt"), (hdr[7], hdr[8])
    zus = [c for c in range(11, d.shape[1]) if "zusammen" in hdr[c]]
    assert len(zus) == 3, [(c, hdr[c]) for c in zus]
    out, checks = [], []
    by = defaultdict(dict)
    names = {}
    for r in range(6, d.shape[0]):
        if str(d.iat[r, 3]).strip() != "Anzahl":
            continue
        k = str(d.iat[r, 1]).strip()
        if not re.fullmatch(r"\d{6}", k):
            continue
        b = str(d.iat[r, 7]).strip()
        by[k][b] = r
        names[k] = str(d.iat[r, 2]).strip()
    for k, bz in by.items():
        r = bz.get("Gewählte")
        if r is None:
            checks.append(f"BW {year} {relpath}: {k} has no 'Gewählte' row")
            continue
        tot, mvs, vhs = num(d.iat[r, 8]), num0(d.iat[r, 9]), num0(d.iat[r, 10])
        ls = sum(num0(d.iat[r, c]) for c in zus) + mvs
        if vhs != sum(num0(d.iat[r, c]) for c in zus):
            checks.append(f"BW {year} {k}: Verhältniswahl {vhs} != Parteien+Gem.WV+WV {sum(num0(d.iat[r, c]) for c in zus)}")
        if tot != mvs + vhs:
            checks.append(f"BW {year} {k}: insgesamt {tot} != Mehrheitswahl {mvs} + Verhältniswahl {vhs}")
        ra = bz.get("Ausgleichssitze")
        aus = num0(d.iat[ra, 8]) if ra is not None else None
        mv = "1" if mvs > 0 and vhs == 0 else ("0" if vhs > 0 and mvs == 0 else "")
        out.append(row("08", "08" + k, names[k], year, "", tot, None, ls, mv, kind, relpath,
                       "sheet 'Tabelle1', Bezeichnung 'Gewählte', col 'insgesamt'",
                       f"incl. {aus} Ausgleichssitze; seats_list_sum includes Mehrheitswahl seats"))
    return out, checks


def bw_wide_orig(year):
    p = os.path.join(RAW, "baden_wuerttemberg", "original", f"Gemeindeergebnisse_GW_{year}.xlsx")
    d = pd.read_excel(p, sheet_name="Tabelle1", header=None)
    hdr = {c: " / ".join(str(d.iat[r, c]).replace("\n", " ") for r in range(0, 7) if pd.notna(d.iat[r, c]))
           for c in range(d.shape[1])}
    sc = [c for c in range(d.shape[1]) if re.search(r"Sitze / ins- ?gesamt", hdr[c])]
    assert len(sc) == 1, [(c, hdr[c]) for c in range(d.shape[1]) if "Sitze" in hdr[c]]
    sc = sc[0]
    assert "Mehr" in hdr[sc + 1] and "hält" in hdr[sc + 2], (hdr[sc + 1], hdr[sc + 2])
    zus = [c for c in range(sc + 3, d.shape[1]) if re.search(r"zu- ?sam- ?men|Zu- ?sam- ?men", hdr[c])]
    assert len(zus) == 3, [(c, hdr[c]) for c in zus]
    out, checks = [], []
    for r in range(7, d.shape[0]):
        k = str(d.iat[r, 0]).strip()
        if k.endswith(".0"):
            k = k[:-2]
        if not re.fullmatch(r"\d{6}", k):
            continue
        tot, mvs, vhs = num(d.iat[r, sc]), num0(d.iat[r, sc + 1]), num0(d.iat[r, sc + 2])
        zs = sum(num0(d.iat[r, c]) for c in zus)
        if vhs != zs:
            checks.append(f"BW {year} orig {k}: Verhältniswahl {vhs} != Parteien+Gem.WV+WV {zs}")
        if tot != mvs + vhs:
            checks.append(f"BW {year} orig {k}: insgesamt {tot} != MW {mvs} + VW {vhs}")
        mv = "1" if mvs > 0 and vhs == 0 else ("0" if vhs > 0 and mvs == 0 else "")
        out.append(row("08", "08" + k, str(d.iat[r, 1]).strip(), year, "", tot, None, zs + mvs, mv, "gerda_raw",
                       rel_raw(p), "sheet 'Tabelle1', col 'Sitze insgesamt'",
                       "seats_list_sum includes Mehrheitswahl seats"))
    return out, checks


def bw_orig_2019():
    p = os.path.join(RAW, "baden_wuerttemberg", "original", "Gemeindeergebnisse_GW_2019.xlsx")
    d = pd.read_excel(p, sheet_name="Tabelle1", header=0)
    out = []
    assert "Sitze_insgesamt" in d.columns[4] and "Ausgleich" in d.columns[5], list(d.columns[:8])
    for _, r in d.iterrows():
        m = re.match(r"^\s*(\d{6})\s+(.*)$", str(r.iloc[0]))
        if not m:
            continue
        tot = num(r.iloc[4])
        aus = num(r.iloc[5])
        out.append(row("08", "08" + m.group(1), m.group(2).strip(), 2019, "", tot, None, None, "", "gerda_raw",
                       rel_raw(p), "sheet 'Tabelle1', col 'Sitze_insgesamt'", f"incl. {aus} Ausgleichssitze"))
    return out, []


def bw_genesis_2024():
    p = os.path.join(RAW, "baden_wuerttemberg", "baden_wuerttemberg_2024_seats.csv")
    tot = defaultdict(int)
    seen = defaultdict(set)
    names = {}
    date = ""
    with open(p, encoding="latin-1") as fh:
        rd = csv.reader(fh, delimiter=";")
        h = next(rd)
        ix = {k: i for i, k in enumerate(h)}
        for r in rd:
            if len(r) <= ix["value_variable_label"] or r[ix["value_variable_label"]] != "Sitze":
                continue
            if r[ix["2_variable_attribute_label"]] != "Insgesamt" or r[ix["3_variable_attribute_label"]] != "Insgesamt":
                continue
            code = r[ix["1_variable_attribute_code"]]
            m = re.fullmatch(r"(\d{8})GEMI", code)
            if not m:
                continue
            a = m.group(1)
            names[a] = r[ix["1_variable_attribute_label"]]
            date = r[ix["time"]]
            sysk = r[ix["4_variable_attribute_label"]]
            seen[a].add(sysk)
            tot[a] += num0(r[ix["value"]])
    out = [row("08", a, names[a], 2024, date, tot[a], None, None, "", "gerda_raw", rel_raw(p),
               "GENESIS 14431 flat file: party 'Insgesamt' x gender 'Insgesamt', Sitze, Verhältniswahl + Mehrheitswahl",
               "") for a in sorted(tot)]
    return out, [f"BW GENESIS 2024: {len(out)} Gemeinden"]


def bw_csv(fname, year, total_col):
    f = f"Baden-Württemberg/{fname}"
    out, checks = [], []
    with open(os.path.join(CONTRIB, f), encoding="cp1252") as fh:
        rd = csv.reader(fh, delimiter=";")
        h = next(rd)
        ix = {k: i for i, k in enumerate(h)}
        party = [i for i, k in enumerate(h) if k.endswith("_Sitze") and not k.startswith(("Insgesamt_", "Mehrheitswahl_",
                                                                                            "Verhältniswahl_"))
                 and k != "Sitze"]
        land = None
        gsum = 0
        for r in rd:
            if not r or not r[0].strip():
                continue
            a = r[0].strip()
            if a == "BW":
                land = num(r[ix[total_col]])
                continue
            if not re.fullmatch(r"\d{6}", a):
                checks.append(f"BW {year} csv: skipped row key {a!r}")
                continue
            tot = num(r[ix[total_col]])
            stat = num(r[ix["Zu_Wählende"]])
            mvs, vhs = num0(r[ix["Mehrheitswahl_Sitze"]]), num0(r[ix["Verhältniswahl_Sitze"]])
            ps = sum(num0(r[i]) for i in party if i < len(r))
            if ps != vhs:
                checks.append(f"BW {year} csv {a}: Verhältniswahl_Sitze {vhs} != sum of list seats {ps}")
            if tot != mvs + vhs:
                checks.append(f"BW {year} csv {a}: total {tot} != MW {mvs} + VW {vhs}")
            gsum += tot or 0
            mv = "1" if mvs > 0 and vhs == 0 else ("0" if vhs > 0 and mvs == 0 else "")
            out.append(row("08", "08" + a, r[1].strip(), year, "", tot, stat, ps + mvs, mv, "contributed", f,
                           f"csv col '{total_col}' (statutory: 'Zu_Wählende')",
                           "seats_list_sum includes Mehrheitswahl seats"))
    checks.append(f"BW {year} csv: {len(out)} Gemeinden, sum {gsum}, Land row {land}")
    return out, checks


# ----------------------------------------------------------------------------
# VALIDATION
# ----------------------------------------------------------------------------

LEGAL = {
    # standard sizes by population class, as recalled from the statutes; Hauptsatzung
    # options (BW next class up/down, HE reduction to an odd number down to the next
    # class, BW unechte Teilortswahl) can legally produce other values
    "08": {8, 10, 12, 14, 18, 22, 26, 32, 40, 48, 60},
    "06": {15, 23, 31, 37, 45, 59, 71, 81, 93, 105},
    "07": {6, 8, 12, 16, 20, 22, 24, 28, 32, 36, 40, 44, 48, 52, 56, 60},
}


def load_named_party_sums():
    p = os.path.join(REPO, "data", "municipal_elections", "final", "municipal_unharm.csv")
    d = pd.read_csv(p, dtype={"ags": str, "state": str}, low_memory=False)
    d = d[d["state"].isin(["06", "07", "08"])]
    sc = [c for c in d.columns if c.startswith("seats_") and not c.startswith("seats_total")]
    d["named_sum"] = d[sc].sum(axis=1, min_count=1)
    d["ags"] = d["ags"].str.zfill(8)
    return {(a, int(y)): (s if pd.notna(s) else None) for a, y, s in zip(d["ags"], d["election_year"], d["named_sum"])}


def validate(state, rows, named):
    rep = []
    by = defaultdict(list)
    for r in rows:
        by[(r["ags"], r["election_year"])].append(r)
    # contributed vs gerda_raw / contributed vs contributed
    dis = []
    for k, rs in sorted(by.items()):
        vals = {(r["source_kind"], r["source_file"].split("/")[-1]): r["seats_total"] for r in rs}
        if len(set(v for v in vals.values() if v != "")) > 1:
            dis.append(f"  {k[0]} {k[1]} {rs[0]['ags_name']}: " + "; ".join(f"{s[1]}={v}" for s, v in vals.items()))
    rep.append(f"[{state}] seats_total disagreements between sources (same ags-year): {len(dis)}")
    rep += dis
    # duplicates within one source
    cnt = defaultdict(int)
    for r in rows:
        cnt[(r["ags"], r["election_year"], r["source_file"])] += 1
    dups = [k for k, v in cnt.items() if v > 1]
    rep.append(f"[{state}] duplicate ags-year within one source: {len(dups)} {dups[:10]}")
    # total vs list sum
    tl = [r for r in rows if r["seats_total"] != "" and r["seats_list_sum"] != "" and r["seats_total"] != r["seats_list_sum"]]
    rep.append(f"[{state}] seats_total != seats_list_sum: {len(tl)}")
    rep += [f"  {r['ags']} {r['election_year']} {r['ags_name']} total={r['seats_total']} lists={r['seats_list_sum']} "
            f"({r['source_file'].split('/')[-1]})" for r in tl]
    # named party sum > total
    gt = []
    for r in rows:
        ns = named.get((r["ags"], r["election_year"]))
        if r["seats_total"] != "" and ns is not None and ns > r["seats_total"]:
            gt.append(f"  {r['ags']} {r['election_year']} {r['ags_name']} total={r['seats_total']} "
                      f"named-party sum in municipal_unharm={int(ns)} ({r['source_file'].split('/')[-1]})")
    rep.append(f"[{state}] named-party seat sum (municipal_unharm) > seats_total: {len(gt)}")
    rep += gt
    # missing totals
    miss = [r for r in rows if r["seats_total"] == ""]
    rep.append(f"[{state}] rows without seats_total: {len(miss)}")
    rep += [f"  {r['ags']} {r['election_year']} {r['ags_name']} ({r['source_file'].split('/')[-1]}) {r['note']}" for r in miss]
    # legal sizes: statutory if given, else total
    off = defaultdict(list)
    for r in rows:
        v = r["seats_statutory"] if r["seats_statutory"] != "" else r["seats_total"]
        if v == "" or v in LEGAL[state]:
            continue
        off[(r["election_year"], r["source_file"].split("/")[-1])].append(f"{r['ags']} {r['ags_name']}={v}")
    rep.append(f"[{state}] values off the standard legal sizes {sorted(LEGAL[state])} "
               f"(statutory where printed, else total):")
    for k in sorted(off):
        rep.append(f"  {k[0]} {k[1]}: {len(off[k])}: " + "; ".join(off[k][:40]) + (" ..." if len(off[k]) > 40 else ""))
    # coverage
    cov = defaultdict(int)
    for r in rows:
        if r["seats_total"] != "":
            cov[(r["election_year"], r["source_kind"], r["source_file"].split("/")[-1])] += 1
    rep.append(f"[{state}] coverage (rows with seats_total):")
    rep += [f"  {k[0]} {k[1]:<11} {k[2]}: {v}" for k, v in sorted(cov.items())]
    return rep


def main():
    named = load_named_party_sums()
    allchecks = []

    # Hessen
    he = []
    he += he_csv_2021()
    he_mw = {("06631022", 2016), ("06437015", 2016)}  # report 2016 p. 5: only one list, Mehrheitswahl
    r, c = he_xlsx_2016(); he += r; allchecks += c
    r, c = he_pdf_2011_2016(); he += r; allchecks += c
    r, c = he_gerda_raw(); he += r; allchecks += c
    for x in he:
        if (x["ags"], x["election_year"]) in he_mw:
            x["majority_vote"] = "1"
            x["note"] = (x["note"] + "; " if x["note"] else "") + "Mehrheitswahl (only one list), B VII 3-2 2016 p. 5"
    allchecks += he_compare_gerda_2016()
    write_rows(he, "he")

    # Rheinland-Pfalz
    rp = []
    r, c = rp_contrib(); rp += r; allchecks += c
    r, c = rp_gerda_raw(); rp += r; allchecks += c
    allchecks += ["RP back-cast sums flagged (2025 code covering several Gemeinden at election time):"] + rp_backcast_flags(rp)
    write_rows(rp, "rp")

    # Baden-Württemberg
    bw = []
    r, c = bw_long(os.path.join(CONTRIB, "Baden-Württemberg", "Gemeindeergebnisse_GW_2014.xlsx"), "contributed",
                   "Baden-Württemberg/Gemeindeergebnisse_GW_2014.xlsx", 2014); bw += r; allchecks += c
    r, c = bw_csv("Sitze_2019.csv", 2019, "Sitze"); bw += r; allchecks += c
    r, c = bw_csv("Sitze_2024.csv", 2024, "Insgesamt_Sitze"); bw += r; allchecks += c
    for y in (1989, 1994, 1999, 2004):
        r, c = bw_wide_orig(y); bw += r; allchecks += c
    for y in (2009, 2014):
        p = os.path.join(RAW, "baden_wuerttemberg", "original", f"Gemeindeergebnisse_GW_{y}.xlsx")
        r, c = bw_long(p, "gerda_raw", rel_raw(p), y); bw += r; allchecks += c
    r, c = bw_orig_2019(); bw += r; allchecks += c
    r, c = bw_genesis_2024(); bw += r; allchecks += c
    write_rows(bw, "bw")

    rep = ["== parser checks =="] + allchecks
    rep += ["", "== validation =="]
    rep += validate("06", he, named) + [""]
    rep += validate("07", rp, named) + [""]
    rep += validate("08", bw, named)
    with open(os.path.join(OUT_DIR, "he_rp_bw_checks.txt"), "w", encoding="utf-8") as fh:
        fh.write("\n".join(rep) + "\n")
    print(f"checks -> {os.path.join(OUT_DIR, 'he_rp_bw_checks.txt')} ({len(rep)} lines)")


if __name__ == "__main__":
    main()
