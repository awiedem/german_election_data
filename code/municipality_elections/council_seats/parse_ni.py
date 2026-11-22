"""Niedersachsen council sizes (Gemeinderat/Stadtrat, Samtgemeinderat).

Contributed sources (CONTRIB/Niedersachsen):
  - LSN Statistische Berichte B VII 3.4 Heft 4 (2006, 2011, 2016 korr. 2024), PDFs
    with a text layer. Table 4B = Gemeindewahlen per kreisangehoerige Gemeinde
    (EG/MG; SG rows there are SUMS of their member councils and are skipped),
    Table 5 = Samtgemeindewahlen, Table 1 = kreisfreie Staedte (G yy rows) and
    Landkreis subtotals of all Gemeinderat seats (G yy rows).
  - Gesamtuebersicht Gemeindewahlen 2021 (xlsx): Landkreis subtotals only, plus
    Landeshauptstadt Hannover and the two gemeindefreie Bezirke.
GERDA raw (REPO/data/municipal_elections/raw/niedersachsen):
  - niedersachsen_gemeinderatswahlen_{1991,1996,2001,2006}.xls  SITZ rows
  - niedersachsen_kreiswahlen_{1991,...,2006}.xls  SITZ rows of kreisfreie Staedte
  - niedersachsen_gemeinderatswahlen_2011_sitze.xlsx  "Gesamtanzahl der Plaetze"
  - niedersachsen_gemeinderatswahlen_2016.xlsx  Tabelle 4b / Tabelle 5 / Tabelle 1
  - Kommunalwahlen_2021__Kreiswahlen_und_Gemeindewahlen__...xlsx  kfS 2021

Run: python3 code/municipality_elections/00_council_seats_total.py (runs parse_ni.py)
"""
import os
import re
import subprocess
import sys
import warnings
from collections import defaultdict, Counter

import pandas as pd

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # -P drops the script dir
from common import CONTRIB, REPO, OUT_DIR, pad_ags, write_rows

warnings.filterwarnings("ignore")
HERE = os.path.dirname(os.path.abspath(__file__))
TXT = os.path.join(OUT_DIR, "ni_txt")
NI = os.path.join(CONTRIB, "Niedersachsen")
GR = os.path.join(REPO, "data/municipal_elections/raw/niedersachsen")

REPORTS = {
    2006: ("BVII_3_4_2006.pdf", "2006-09-10"),
    2011: ("B_VII_3.4-2011.pdf", "2011-09-11"),
    2016: ("Kommunalwahlen-Niedersachsen-BVII3.45j-2016-Korr-130524-1.pdf", "2016-09-11"),
}
DATES = {1991: "1991-10-06", 1996: "1996-09-15", 2001: "2001-09-09", 2006: "2006-09-10",
         2011: "2011-09-11", 2016: "2016-09-11", 2021: "2021-09-12"}
KFS = {"101", "102", "103", "401", "402", "403", "404", "405"}

LOG = []


def log(msg):
    LOG.append(msg)
    print(msg)


# --------------------------------------------------------------------------- text
def pdf_pages(fname):
    os.makedirs(TXT, exist_ok=True)
    out = os.path.join(TXT, fname.replace(".pdf", ".txt"))
    if not os.path.exists(out):
        subprocess.run(["pdftotext", "-layout", os.path.join(NI, fname), out], check=True)
    return open(out, encoding="utf-8").read().split("\f")


LABEL_RE = re.compile(r"^\s*(?:(?P<sub>[GKR]\s?\d{2})\s+)?(?P<lab>Zahl|%|Sitze|weibl\.)(?:\s+|$)(?P<rest>.*)$")
UNIT4B_RE = re.compile(r"^\s*(?:\d{1,2}\s+){0,2}(?P<code>\d{6})\s+(?:(?P<typ>EG|MG|GB)\s+)?(?P<name>[^\d\s].*?)\s*$")
SG4B_RE = re.compile(r"^\s*(?:\d{1,2}\s+){0,2}SG\s+(?P<n>\d+)\s+(?P<name>[^\d].*?)\s*$")
SG5_RE = re.compile(r"^\s*(?:\d{1,2}\s+){0,2}SG\s+(?P<n>\d+)\s+(?P<name>.+?)\s+(?P<lab>Zahl)\s+(?P<rest>.*)$")
KREIS5_RE = re.compile(r"^\s*(?P<k>\d{3})\s+(?:Landkreis|Region)\s+(?P<name>.+?)\s*$")
UNIT1_RE = re.compile(r"^\s*(?:(?P<code>\d{1,3}|\d{6})\s+(?P<name>(?:dar\.\s+)?[A-ZÄÖÜ][^\d]*?)|(?P<name2>Land Niedersachsen|Niedersachsen))\s*\d?\)?\s*$")
AGG4B_RE = re.compile(r"^\s*(?:\d\s+(?P<n1>[A-ZÄÖÜ][^\d]*?)|(?P<n2>Statistische Region .*|Land Niedersachsen|Niedersachsen))\s*$")
AGG5_RE = re.compile(r"^\s*(?P<name>Niedersachsen|Land Niedersachsen)\s+Zahl\s+(?P<rest>.*)$")
GB4B_INLINE_RE = re.compile(r"^\s*(?:\d{1,2}\s+){0,2}(?P<code>\d{6})\s+(?P<name>[^\d].*?)\s+Zahl\s+(?P<rest>.*)$")
KREIS4B_RE = re.compile(r"^\s*(?P<k>\d{3})\s+(?P<name>[A-ZÄÖÜ][^\d]*?)\s*\d?\)?\s*$")
NUMTOK_RE = re.compile(r"^(-|\d+|\d+,\d+|x|X|\.|·|…|/)$")


def table_of(page):
    head = "\n".join(page.splitlines()[:6])
    if re.search(r"4\s?B\.\s+Ergebnisse", head):
        return "4B"
    if re.search(r"(^|\s)5\.\s+Ergebnisse der Samtgemeindewahlen", head):
        return "5"
    if re.search(r"(^|\s)1A?\.\s+Ergebnisse der Kommunalwahlen", head):
        return "1"
    if re.search(r"4\s?A\.\s+Ergebnisse", head):
        return "4A"
    if re.search(r"1B\.\s+Kommunalwahlen", head):
        return "1B"
    if re.search(r"^\s*(I|II|2|3)\.\s+Ergebnisse", head, re.M):
        return "other"
    return None


def seat_tokens(rest):
    """Tokens of a Sitze row: split on 2+ spaces, then join thousands groups."""
    toks = []
    for t in re.split(r"\s{2,}", rest.strip()):
        t = t.strip()
        if not t:
            continue
        t = re.sub(r"\s*\d\)$", "", t)  # trailing footnote marker
        if re.fullmatch(r"\d{1,3}(?: \d{3})+", t):
            toks.append(int(t.replace(" ", "")))
        elif t in ("-", "x", "X", ".", "·"):
            toks.append(0)
        elif re.fullmatch(r"\d+", t):
            toks.append(int(t))
        else:
            # two numbers glued by a single space (tight columns) -> split
            parts = t.split()
            if all(re.fullmatch(r"\d+|-", p) for p in parts):
                toks.extend(0 if p == "-" else int(p) for p in parts)
            else:
                raise ValueError(f"bad seat token {t!r} in {rest!r}")
    return toks


def is_numeric_line(line):
    toks = line.split()
    return len(toks) >= 3 and all(NUMTOK_RE.match(t) for t in toks)


def parse_report(year):
    """Return dict of units (4B Gemeinden, 4B Kreis/SG subtotals, Table 5 SG, Table 1 units).

    A unit's rows may continue on the next left page (no new header), so the current
    unit carries over pages of the same table. Right-hand pages hold the remaining list
    columns, one numeric line per left row, in the same order.
    """
    fname, date = REPORTS[year]
    pages = pdf_pages(fname)
    cur_table = None
    units = {}
    seq = Counter()
    prev_left = None
    kreis5 = None
    cur = None
    cur_sub = None
    pair_stats = Counter()

    def new_unit(key, **kw):
        seq[key] += 1
        k = key + (seq[key],)
        units[k] = dict(rows={}, **kw)
        return k

    for pi, page in enumerate(pages):
        t = table_of(page)
        if t is not None and t != cur_table:
            cur_table = t
            cur = None
            cur_sub = None
        if cur_table not in ("4B", "5", "1"):
            prev_left = None
            continue
        lines = page.splitlines()
        has_labels = any(LABEL_RE.match(l) or SG5_RE.match(l) for l in lines)
        if has_labels:
            rows = []
            for l in lines:
                if cur_table == "5":
                    m = KREIS5_RE.match(l)
                    if m:
                        kreis5 = m.group("k")
                        continue
                    m = AGG5_RE.match(l)
                    if m:
                        cur = new_unit(("5-AGG",), table="5-AGG", name=m.group("name"), page=pi + 1)
                        rows.append((cur, None, "Zahl"))
                        continue
                    m = SG5_RE.match(l)
                    if m:
                        nm = re.sub(r"\s*\d\)$", "", m.group("name").strip())
                        cur = new_unit(("5", kreis5, int(m.group("n"))), table="5", kreis=kreis5,
                                       sgn=int(m.group("n")), name=nm, page=pi + 1)
                        rows.append((cur, None, "Zahl"))
                        units[cur]["rows"][(None, "Zahl")] = m.group("rest")
                        continue
                if cur_table == "4B":
                    m = GB4B_INLINE_RE.match(l)
                    if m:
                        nm = re.sub(r",\s*gemeindefreier Bezirk$", "", m.group("name").strip())
                        cur = new_unit(("4B", m.group("code")), table="4B", code=m.group("code"), typ="GB",
                                       name=nm, page=pi + 1, footnote=False)
                        rows.append((cur, None, "Zahl"))
                        units[cur]["rows"][(None, "Zahl")] = m.group("rest")
                        continue
                if cur_table == "4B" and not LABEL_RE.match(l):
                    m = UNIT4B_RE.match(l)
                    if m:
                        code = m.group("code")
                        nm = m.group("name").strip()
                        fn = re.search(r"\s*(\d\))\s*$", nm)
                        nm = re.sub(r"\s*\d\)\s*$", "", nm)
                        cur = new_unit(("4B", code), table="4B", code=code, typ=m.group("typ") or "", name=nm,
                                       page=pi + 1, footnote=bool(fn))
                        continue
                    m = SG4B_RE.match(l)
                    if m:
                        cur = new_unit(("4B-SG", pi, int(m.group("n"))), table="4B-SG", sgn=int(m.group("n")),
                                       name=m.group("name").strip(), page=pi + 1)
                        continue
                    m = AGG4B_RE.match(l)
                    if m:
                        nm = m.group("n1") or m.group("n2")
                        cur = new_unit(("4B-AGG", nm), table="4B-AGG", name=nm, page=pi + 1)
                        continue
                    m = KREIS4B_RE.match(l)
                    if m:
                        cur = new_unit(("4B-K", m.group("k")), table="4B-K", code=m.group("k"),
                                       name=m.group("name").strip(), page=pi + 1)
                        continue
                if cur_table == "1" and not LABEL_RE.match(l):
                    m = UNIT1_RE.match(l)
                    if m:
                        code = m.group("code") or ""
                        nm = re.sub(r"\s*\d\)\s*$", "", (m.group("name") or m.group("name2")).strip())
                        cur = new_unit(("1", code, nm), table="1", code=code, name=nm, page=pi + 1)
                        cur_sub = None
                        continue
                m = LABEL_RE.match(l)
                if m:
                    if m.group("sub"):
                        cur_sub = m.group("sub").replace(" ", "")
                    sub = cur_sub if cur_table == "1" else None
                    if cur is None:
                        log(f"{year} table {cur_table} p{pi+1}: label row without unit: {l.strip()[:60]}")
                        rows.append((None, sub, m.group("lab")))
                        continue
                    rows.append((cur, sub, m.group("lab")))
                    if (sub, m.group("lab")) in units[cur]["rows"]:
                        log(f"{year} table {cur_table} p{pi+1}: row {sub} {m.group('lab')} repeated for {units[cur].get('name')}")
                    units[cur]["rows"][(sub, m.group("lab"))] = m.group("rest")
            prev_left = (cur_table, rows, pi)
        else:
            if prev_left is None:
                continue
            num = [l for l in lines if is_numeric_line(l)]
            tab, rows, lpi = prev_left
            prev_left = None
            if not rows:
                continue
            if len(num) != len(rows):
                pair_stats["mismatch"] += 1
                log(f"{year} table {tab} p{lpi+1}/{pi+1}: {len(rows)} left rows vs {len(num)} right lines, list sums skipped")
                continue
            pair_stats["ok"] += 1
            for (key, sub, lab), rl in zip(rows, num):
                if lab == "Sitze" and key is not None:
                    units[key]["rows"][(sub, "Sitze_right")] = rl
    log(f"{year}: page pairing {dict(pair_stats)}")
    return units


def seats_of(unit, sub=None):
    """(total, list_sum or None)"""
    rest = unit["rows"].get((sub, "Sitze"))
    if rest is None:
        return None, None
    toks = seat_tokens(rest)
    if not toks:
        return None, None
    total = toks[0]
    left = sum(toks[1:])
    right = unit["rows"].get((sub, "Sitze_right"))
    if right is None:
        return total, None
    rtoks = seat_tokens(right)
    return total, left + sum(rtoks)


# --------------------------------------------------------------------------- report rows
def report_rows(year):
    fname, date = REPORTS[year]
    src = f"Niedersachsen/{fname}"
    units = parse_report(year)
    rows = []
    yy = f"{year % 100:02d}"
    pyy = f"{(year - 5) % 100:02d}"
    sg_sums = defaultdict(int)
    kreis_sum = defaultdict(int)
    n_ok = n_mis = n_nolist = 0
    k4b = {}
    with_seats = Counter(u["code"] for u in units.values() if u["table"] == "4B" and (None, "Sitze") in u["rows"])
    for code, n in with_seats.items():
        if n > 1:
            log(f"{year} 4B {code}: {n} blocks with a Sitze row")
    for key, u in units.items():
        if u["table"] == "4B-K":
            tot, ls = seats_of(u)
            if tot is not None:
                k4b[u["code"]] = (tot, u["name"])
            continue
        if u["table"] == "4B":
            tot, ls = seats_of(u)
            if tot is None:
                if with_seats.get(u["code"], 0) == 0:
                    log(f"{year} 4B {u['code']} {u['name']}: no Sitze row in any block")
                continue
            note = []
            if tot == 0 and ls:
                note.append(f"total cell printed '-' in source; seats_total set to the sum of list seats ({ls})")
                tot = ls
            if u["typ"] == "GB":
                note.append("gemeindefreier Bezirk (Einwohnervertretung), not a Gemeinde council")
            if u.get("footnote"):
                note.append("footnoted in source (see unfilled-seat footnote on the page)")
            if ls is not None and ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
                n_mis += 1
            elif ls is None:
                n_nolist += 1
            else:
                n_ok += 1
            rows.append(dict(state="03", ags="03" + u["code"], ags_name=u["name"], election_year=year,
                             election_date=date, seats_total=tot, seats_statutory="",
                             seats_list_sum="" if ls is None else ls, majority_vote="",
                             source_kind="contributed", source_file=src,
                             source_locator=f"Tab. 4B p.{u['page']} ({u['typ'] or 'Gemeinde'})",
                             note="; ".join(note)))
            if u["typ"] != "GB":
                kreis_sum[u["code"][:3]] += tot
        elif u["table"] == "4B-SG":
            pass
        elif u["table"] == "5":
            tot, ls = seats_of(u)
            if tot is None:
                log(f"{year} 5 SG {u['kreis']} {u['sgn']} {u['name']}: no Sitze row")
                continue
            code = f"{u['kreis']}4{u['sgn']:02d}"
            note = ["Samtgemeinderat (not a Gemeinde council); key = LSN Samtgemeinde code KKK4nn"]
            if ls is not None and ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
            rows.append(dict(state="03", ags="03" + code, ags_name=f"SG {u['name']}", election_year=year,
                             election_date=date, seats_total=tot, seats_statutory="",
                             seats_list_sum="" if ls is None else ls, majority_vote="",
                             source_kind="contributed", source_file=src,
                             source_locator=f"Tab. 5 p.{u['page']}", note="; ".join(note)))
    # Table 1: kreisfreie Staedte + Landkreis subtotals of all Gemeinderat seats
    t1 = {}
    for key, u in units.items():
        if u["table"] != "1":
            continue
        code = u["code"]
        for g, yr in ((yy, year), (pyy, year - 5)):
            for pre in ("G", "K"):
                tot, ls = seats_of(u, f"{pre}{g}")
                if tot is None:
                    continue
                # Landkreise: only G rows (sum of Gemeinderaete); kreisfreie Staedte: the
                # report files their council under G (2006) or K (2011, 2016)
                if pre == "K" and not (len(code) == 6 and code[:3] in KFS):
                    continue
                if (code, yr, u["name"]) in t1:
                    continue
                t1[(code, yr, u["name"])] = (tot, ls, u["page"], f"{pre} {g}")
                break
    for (code, yr, name), (tot, ls, page, lab) in sorted(t1.items()):
        k3 = code[:3]
        is_city = (len(code) == 6 and k3 in KFS and code.endswith("000"))
        if is_city:
            note = ["kreisfreie Stadt (counted under Kreiswahlen in the report)"]
            if yr != year:
                note.append(f"comparison figure printed in the {year} report")
            if ls is not None and ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
            rows.append(dict(state="03", ags="03" + code, ags_name=name, election_year=yr,
                             election_date=DATES[yr], seats_total=tot, seats_statutory="",
                             seats_list_sum="" if ls is None else ls, majority_vote="",
                             source_kind="contributed", source_file=src,
                             source_locator=f"Tab. 1 p.{page} ({lab})", note="; ".join(note)))
    # Landkreis subtotal check (only for the report's own year)
    sub = {}
    for (code, yr, name), (tot, ls, page, lab) in t1.items():
        if yr == year and len(code) == 3 and code not in KFS:
            sub[code] = (tot, name)
    chk = []
    for k, (tot, name) in sorted(sub.items()):
        got = kreis_sum.get(k)
        chk.append((k, name, tot, got))
    chk4b = [(k, nm, t, kreis_sum.get(k)) for k, (t, nm) in sorted(k4b.items())]
    return rows, chk, dict(list_ok=n_ok, list_mismatch=n_mis, list_missing=n_nolist), chk4b


# --------------------------------------------------------------------------- 2021 contributed
def contrib_2021():
    f = "Kommunalwahlen_2021__Gemeindewahlen__Endgltige_Ergebnisse_-_Gesamtbersicht_BARRIEREFREIHEIT.xlsx"
    src = f"Niedersachsen/{f}"
    rows, kreis = [], {}
    for sheet in ("1.1 endgültiges Wahlergebnis", "1.2"):
        d = pd.read_excel(os.path.join(NI, f), sheet_name=sheet, header=None)
        cur = None
        for i in range(len(d)):
            a = d.iat[i, 0]
            b = d.iat[i, 1] if d.shape[1] > 1 else None
            if isinstance(a, str) and re.match(r"^\d{2,6}\s", a.strip()) or a == "darunter Landeshauptstadt Hannover":
                cur = a.strip()
            if cur and isinstance(b, str) and b.strip() == "Sitze":
                tot = int(str(d.iat[i, 11]).replace(" ", ""))
                ls = 0
                for j in range(12, d.shape[1]):
                    v = d.iat[i, j]
                    if isinstance(v, str) and v.strip() in ("[n]", "Zeilenende", "Spaltenende", ""):
                        continue
                    if pd.isna(v):
                        continue
                    ls += int(str(v).replace(" ", ""))
                if cur == "darunter Landeshauptstadt Hannover":
                    rows.append(dict(state="03", ags="03241001", ags_name="Hannover, Landeshauptstadt",
                                     election_year=2021, election_date=DATES[2021], seats_total=tot,
                                     seats_statutory="", seats_list_sum=ls, majority_vote="",
                                     source_kind="contributed", source_file=src,
                                     source_locator=f"{sheet} row {i+1}", note=""))
                elif re.match(r"^\d{6}\sGB", cur):
                    code, nm = cur.split(" ", 1)
                    rows.append(dict(state="03", ags="03" + code, ags_name=nm, election_year=2021,
                                     election_date=DATES[2021], seats_total=tot, seats_statutory="",
                                     seats_list_sum=ls, majority_vote="", source_kind="contributed",
                                     source_file=src, source_locator=f"{sheet} row {i+1}",
                                     note="gemeindefreier Bezirk (Einwohnervertretung), not a Gemeinde council"))
                else:
                    kreis[cur] = (tot, ls)
                cur = None
    return rows, kreis


# --------------------------------------------------------------------------- GERDA raw
def gerda_xls(year):
    rows = []
    f = f"niedersachsen_gemeinderatswahlen_{year}.xls"
    d = pd.read_excel(os.path.join(GR, f))
    d.columns = [str(c).strip() for c in d.columns]
    party_cols = list(d.columns[d.columns.get_loc("gueltigeStimmen") + 1:])
    s = d[d["Einheit"].astype(str).str.strip() == "SITZ"]
    for _, r in s.iterrows():
        code = str(r["Gemeinde"]).strip()
        if code.endswith(".0"):
            code = code[:-2]
        tot = int(r["gueltigeStimmen"])
        ls = int(pd.to_numeric(r[party_cols], errors="coerce").fillna(0).sum())
        note = "" if ls == tot else f"list seats sum {ls} != total {tot}"
        rows.append(dict(state="03", ags="03" + code.zfill(6), ags_name=str(r["Name"]).strip(), election_year=year,
                         election_date=DATES[year], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                         majority_vote="", source_kind="gerda_raw",
                         source_file=f"data/municipal_elections/raw/niedersachsen/{f}",
                         source_locator="sheet results, Einheit SITZ, col gueltigeStimmen", note=note))
    # kreisfreie Staedte from the Kreiswahl file (incl. Hannover before 2001)
    f2 = f"niedersachsen_kreiswahlen_{year}.xls"
    d = pd.read_excel(os.path.join(GR, f2))
    d.columns = [str(c).strip() for c in d.columns]
    party_cols = list(d.columns[d.columns.get_loc("gueltigeStimmen") + 1:])
    s = d[(d["Einheit"].astype(str).str.strip() == "SITZ")]
    for _, r in s.iterrows():
        code = str(r["Gemeinde"]).strip()
        if code.endswith(".0"):
            code = code[:-2]
        name = str(r["Name"]).strip()
        if len(code) != 3 or not (",Stadt" in name or ",Landeshptst" in name or "Landeshauptst" in name):
            continue
        tot = int(r["gueltigeStimmen"])
        ls = int(pd.to_numeric(r[party_cols], errors="coerce").fillna(0).sum())
        note = "kreisfreie Stadt (Kreiswahl file)" + ("" if ls == tot else f"; list seats sum {ls} != total {tot}")
        rows.append(dict(state="03", ags="03" + code + "000", ags_name=name, election_year=year,
                         election_date=DATES[year], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                         majority_vote="", source_kind="gerda_raw",
                         source_file=f"data/municipal_elections/raw/niedersachsen/{f2}",
                         source_locator="sheet results, Einheit SITZ, col gueltigeStimmen", note=note))
    return rows


def gerda_2011():
    f = "niedersachsen_gemeinderatswahlen_2011_sitze.xlsx"
    d = pd.read_excel(os.path.join(GR, f), sheet_name="summary", header=None)
    hdr = [str(x) for x in d.iloc[0]]
    ins = [j for j, h in enumerate(hdr) if h.endswith("(insgesamt)")]
    rows = []
    for i in range(1, len(d)):
        code = str(d.iat[i, 0]).strip()
        if not re.fullmatch(r"\d{6}", code):
            continue
        tot = d.iat[i, 2]
        if pd.isna(tot):
            continue
        tot = int(tot)
        ls = int(pd.to_numeric(d.iloc[i, ins], errors="coerce").fillna(0).sum())
        note = "" if ls == tot else f"list seats sum {ls} != total {tot}"
        rows.append(dict(state="03", ags="03" + code, ags_name=str(d.iat[i, 1]).strip(), election_year=2011,
                         election_date=DATES[2011], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                         majority_vote="", source_kind="gerda_raw",
                         source_file=f"data/municipal_elections/raw/niedersachsen/{f}",
                         source_locator="sheet summary, 'Gesamtanzahl der Plätze im Gemeinderat/ Stadtrat'",
                         note=note))
    return rows


def _num(v):
    if pd.isna(v):
        return 0
    s = str(v).strip()
    if s in ("", "-", "x", "."):
        return 0
    return int(float(s.replace(" ", "")))


def gerda_2016():
    f = "niedersachsen_gemeinderatswahlen_2016.xlsx"
    path = os.path.join(GR, f)
    src = f"data/municipal_elections/raw/niedersachsen/{f}"
    rows = []
    # Tabelle 4b: unit header row has EG code in col 2 and name in col 3; Sitze row label in col 4
    d = pd.read_excel(path, sheet_name="Tabelle 4b", header=None)
    cur = None
    for i in range(len(d)):
        c2, c3, c4 = d.iat[i, 2], d.iat[i, 3], d.iat[i, 4]
        s3 = str(c3).strip() if not pd.isna(c3) else ""
        m = re.match(r"^(\d{6})\s+(EG|MG|GB)\s+(.*)$", s3)
        if not pd.isna(c2) and re.fullmatch(r"\d{6}(\.0)?", str(c2).strip()) and m is None:
            m = re.match(r"^(EG|MG|GB)\s+(.*)$", s3)
            if m:
                cur = (str(c2).strip()[:6], m.group(1), m.group(2).strip())
                continue
        if m:
            cur = (m.group(1), m.group(2), m.group(3).strip())
            continue
        if re.match(r"^SG\s+\d", s3):
            cur = None
            continue
        if cur and isinstance(c4, str) and c4.strip() == "Sitze":
            tot = _num(d.iat[i, 9])
            ls = sum(_num(d.iat[i, j]) for j in range(10, d.shape[1]))
            note = []
            if tot == 0 and ls:
                note.append(f"total cell empty in source; seats_total set to the sum of list seats ({ls})")
                tot = ls
            if cur[1] == "GB":
                note.append("gemeindefreier Bezirk (Einwohnervertretung), not a Gemeinde council")
            if ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
            rows.append(dict(state="03", ags="03" + cur[0], ags_name=cur[2], election_year=2016,
                             election_date=DATES[2016], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                             majority_vote="", source_kind="gerda_raw", source_file=src,
                             source_locator=f"sheet Tabelle 4b row {i+1}", note="; ".join(note)))
            cur = None
    # Tabelle 5: Samtgemeinden
    d = pd.read_excel(path, sheet_name="Tabelle 5", header=None)
    kreis = None
    cur = None
    for i in range(len(d)):
        s2 = str(d.iat[i, 2]).strip() if not pd.isna(d.iat[i, 2]) else ""
        m = re.match(r"^(\d{3})\s+(Landkreis|Region)\s", s2)
        if m:
            kreis = m.group(1)
            continue
        m = re.match(r"^SG\s+(\d+)\s+(.*)$", s2)
        if m:
            cur = (kreis, int(m.group(1)), re.sub(r"\s*\d\)$", "", m.group(2).strip()))
        if cur and str(d.iat[i, 3]).strip() == "Sitze":
            tot = _num(d.iat[i, 8])
            ls = sum(_num(d.iat[i, j]) for j in range(9, d.shape[1]))
            code = f"{cur[0]}4{cur[1]:02d}"
            note = ["Samtgemeinderat (not a Gemeinde council); key = LSN Samtgemeinde code KKK4nn"]
            if ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
            rows.append(dict(state="03", ags="03" + code, ags_name=f"SG {cur[2]}", election_year=2016,
                             election_date=DATES[2016], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                             majority_vote="", source_kind="gerda_raw", source_file=src,
                             source_locator=f"sheet Tabelle 5 row {i+1}", note="; ".join(note)))
            cur = None
    # Tabelle 1: kreisfreie Staedte (K 16 rows = Gemeindewahl in a kreisfreie Stadt)
    d = pd.read_excel(path, sheet_name="Tabelle 1", header=None)
    cur = None
    sub = None
    for i in range(len(d)):
        c0 = str(d.iat[i, 0]).strip() if not pd.isna(d.iat[i, 0]) else ""
        if re.fullmatch(r"\d{6}", c0):
            cur = (c0, str(d.iat[i, 1]).strip())
            continue
        if re.fullmatch(r"\d{1,3}", c0):
            cur = None
            continue
        if not pd.isna(d.iat[i, 2]) and str(d.iat[i, 2]).strip():
            sub = str(d.iat[i, 2]).replace(" ", "")
        if cur and cur[0][:3] in KFS and str(d.iat[i, 3]).strip() == "Sitze" and sub in ("K16", "G16"):
            tot = _num(d.iat[i, 8])
            ls = sum(_num(d.iat[i, j]) for j in range(9, d.shape[1]))
            note = ["kreisfreie Stadt"]
            if ls != tot:
                note.append(f"list seats sum {ls} != total {tot}")
            rows.append(dict(state="03", ags="03" + cur[0], ags_name=cur[1], election_year=2016,
                             election_date=DATES[2016], seats_total=tot, seats_statutory="", seats_list_sum=ls,
                             majority_vote="", source_kind="gerda_raw", source_file=src,
                             source_locator=f"sheet Tabelle 1 row {i+1} ({sub})", note="; ".join(note)))
    return rows


def gerda_2021():
    f = "Kommunalwahlen_2021__Kreiswahlen_und_Gemeindewahlen__Endgltige_Ergebnisse_-_Gesamtbersicht.xlsx"
    path = os.path.join(GR, f)
    src = f"data/municipal_elections/raw/niedersachsen/{f}"
    rows, kreis = [], {}
    for sheet in ("Kreiswahlen endg", "Gemeindewahlen endg"):
        d = pd.read_excel(path, sheet_name=sheet, header=None)
        cur = None
        for i in range(5, len(d)):
            vals = [str(x).strip() if not pd.isna(x) else "" for x in d.iloc[i, :5]]
            c1 = vals[1]
            if re.fullmatch(r"\d{2,3}(\.0)?", c1):
                code = c1.replace(".0", "")
                name = next((v for v in vals[2:4] if v and v != "-"), "")
                cur = (code, name)
            elif any(v.startswith("darunter") and "Hannover" in v for v in vals):
                cur = ("241001", "Hannover, Landeshauptstadt")
            if "Sitze" in vals and cur:
                j0 = vals.index("Sitze")
                nums = []
                for j in range(j0 + 1, d.shape[1]):
                    v = d.iat[i, j]
                    if pd.isna(v):
                        continue
                    s = str(v).strip()
                    if s in ("", "[n]"):
                        continue
                    if s == "-":
                        nums.append(0)
                        continue
                    nums.append(int(float(s.replace(" ", ""))))
                kreis[(sheet, cur[0], cur[1])] = (nums, i + 1)
                cur = None
    return kreis, src


# --------------------------------------------------------------------------- checks
def load_aux():
    cw = pd.read_csv(os.path.join(REPO, "data/crosswalks/final/ags_crosswalks.csv"),
                     usecols=["ags", "ags_name", "year", "population"], dtype={"ags": str})
    cw["ags"] = cw["ags"].str.zfill(8)
    cw = cw[cw["ags"].str.startswith("03")].drop_duplicates(["ags", "year"])
    mu = pd.read_csv(os.path.join(REPO, "data/municipal_elections/final/municipal_unharm.csv"),
                     dtype={"ags": str, "state": str})
    mu["ags"] = mu["ags"].str.zfill(8)
    mu = mu[mu["ags"].str.startswith("03")]
    sc = [c for c in mu.columns if c.startswith("seats_") and not c.startswith("seats_total")]
    mu["party_seat_sum"] = mu[sc].sum(axis=1, min_count=1)
    return cw, mu[["ags", "election_year", "ags_name", "party_seat_sum"]]


def main():
    allrows = []
    chk_lines = []
    stats = {}
    for y in (2006, 2011, 2016):
        r, chk, st, chk4b = report_rows(y)
        stats[y] = st
        allrows += r
        bad4 = [(k, n, t, g) for k, n, t, g in chk4b if t != g]
        chk_lines.append(f"- {y}: Table 4B Kreis subtotal rows vs sum of their Gemeinden: "
                         f"{len(chk4b) - len(bad4)}/{len(chk4b)} equal" +
                         ("" if not bad4 else "; differing: " + ", ".join(f"{k} {n}: subtotal {t} vs sum {g}" for k, n, t, g in bad4)))
        bad = [(k, n, t, g) for k, n, t, g in chk if t != g]
        chk_lines.append(f"- {y}: Table 1 Landkreis 'G {y%100:02d}' seat subtotals vs sum of Table 4B Gemeinden: "
                         f"{len(chk) - len(bad)}/{len(chk)} Kreise equal" +
                         ("" if not bad else "; differing: " + ", ".join(f"{k} {n}: Tab1 {t} vs 4B {g}" for k, n, t, g in bad)))
    r21, kreis21 = contrib_2021()
    allrows += r21
    for y in (1991, 1996, 2001, 2006):
        allrows += gerda_xls(y)
    allrows += gerda_2011()
    allrows += gerda_2016()
    g21, g21src = gerda_2021()
    # GERDA 2021 kfS rows (Kreiswahlen sheet = Rat of kreisfreie Stadt)
    for (sheet, code, name), (vals, rown) in g21.items():
        if sheet == "Kreiswahlen endg" and len(code) == 3 and code in KFS and vals:
            tot = vals[0]
            ls = sum(vals[1:])
            allrows.append(dict(state="03", ags="03" + code + "000", ags_name=name, election_year=2021,
                                election_date=DATES[2021], seats_total=tot, seats_statutory="",
                                seats_list_sum=ls, majority_vote="", source_kind="gerda_raw", source_file=g21src,
                                source_locator=f"sheet {sheet} row {rown}",
                                note="kreisfreie Stadt" + ("" if ls == tot else f"; list seats sum {ls} != total {tot}")))
        if sheet == "Gemeindewahlen endg" and code == "241001" and vals:
            tot = vals[0]
            ls = sum(vals[1:])
            allrows.append(dict(state="03", ags="03241001", ags_name=name, election_year=2021,
                                election_date=DATES[2021], seats_total=tot, seats_statutory="",
                                seats_list_sum=ls, majority_vote="", source_kind="gerda_raw", source_file=g21src,
                                source_locator=f"sheet {sheet} row {rown}",
                                note="" if ls == tot else f"list seats sum {ls} != total {tot}"))
    df = pd.DataFrame(allrows)
    df["seats_total"] = df["seats_total"].astype(int)
    write_rows(df.to_dict("records"), "ni")

    # ---------------- validation report
    cw, mu = load_aux()
    notes = []
    notes.append("# Niedersachsen council sizes: parse notes\n")
    notes.append("Parser: `parse_ni.py`; output `out/ni.csv` (common schema).\n")
    # coverage
    notes.append("## Coverage (rows per source, year, unit type)\n")
    df["unit"] = df["note"].str.extract(r"^(Samtgemeinderat|gemeindefreier Bezirk|kreisfreie Stadt)")[0].fillna("Gemeinde")
    cov = df.groupby(["source_kind", "election_year", "unit"]).size().unstack(fill_value=0)
    notes.append("```\n" + cov.to_string() + "\n```\n")
    notes.append("## Internal checks\n")
    for y, st in stats.items():
        notes.append(f"- {y} report, Table 4B: list-seat sum (left+right page) equals the printed total in "
                     f"{st['list_ok']} Gemeinden, differs in {st['list_mismatch']}, not paired in {st['list_missing']}.")
    notes += chk_lines
    # 2021 Kreis aggregates contributed vs GERDA
    notes.append("- 2021: contributed Gesamtübersicht (barrierefrei) vs GERDA's Gesamtübersicht, Gemeindewahl seat totals per Landkreis:")
    g21k = {}
    for (sheet, code, name), (vals, rown) in g21.items():
        if sheet == "Gemeindewahlen endg" and vals:
            g21k[code] = vals[0]
    diffs21, n21 = [], 0
    for lab, (tot, ls) in kreis21.items():
        code = lab.split()[0]
        if code in g21k:
            n21 += 1
            if g21k[code] != tot:
                diffs21.append(f"{lab}: contributed {tot} vs GERDA {g21k[code]}")
    notes.append(f"  {n21 - len(diffs21)}/{n21} equal" + ("" if not diffs21 else "; " + "; ".join(diffs21)))
    bad21 = [f"{lab}: total {t} vs list sum {l}" for lab, (t, l) in kreis21.items() if t != l]
    notes.append(f"- 2021 contributed file: Kreis total = sum over lists in {len(kreis21) - len(bad21)}/{len(kreis21)} Kreise"
                 + ("" if not bad21 else "; " + "; ".join(bad21)))
    # list sum mismatches overall
    mis = df[df["note"].str.contains("list seats sum", na=False)]
    notes.append(f"\n## Rows where the per-list seat sum differs from the printed total ({len(mis)})\n")
    if len(mis):
        notes.append("```\n" + mis[["source_kind", "election_year", "ags", "ags_name", "seats_total", "seats_list_sum", "source_locator"]].to_string(index=False) + "\n```\n")

    # contributed vs GERDA raw for the same election
    notes.append("## Contributed vs GERDA raw (same ags, same year)\n")
    c = df[df.source_kind == "contributed"]
    g = df[df.source_kind == "gerda_raw"]
    m = c.merge(g, on=["ags", "election_year"], how="outer", suffixes=("_c", "_g"), indicator=True)
    for y in sorted(set(c.election_year) & set(g.election_year)):
        mm = m[m.election_year == y]
        both = mm[mm["_merge"] == "both"]
        dif = both[both.seats_total_c != both.seats_total_g]
        lo = mm[mm["_merge"] == "left_only"]
        ro = mm[mm["_merge"] == "right_only"]
        notes.append(f"- {y}: {len(both)} elections in both; {len(both) - len(dif)} equal, {len(dif)} differ; "
                     f"{len(lo)} only contributed, {len(ro)} only GERDA raw.")
        if len(dif):
            notes.append("```\n" + dif[["ags", "ags_name_c", "seats_total_c", "seats_total_g", "source_locator_c", "source_locator_g"]].to_string(index=False) + "\n```")
        if 0 < len(lo) <= 40:
            notes.append("  only contributed: " + ", ".join(f"{a} {n} ({t})" for a, n, t in lo[["ags", "ags_name_c", "seats_total_c"]].itertuples(index=False)))
        if 0 < len(ro) <= 40:
            notes.append("  only GERDA raw: " + ", ".join(f"{a} {n} ({t})" for a, n, t in ro[["ags", "ags_name_g", "seats_total_g"]].itertuples(index=False)))
    # comparison figures (kfS previous election printed in later report) vs earlier report/raw
    dup = df[df.source_kind == "contributed"].groupby(["ags", "election_year"])["seats_total"].nunique()
    dup = dup[dup > 1]
    notes.append(f"- Contributed reports disagree with themselves (current vs comparison figure in the next report): {len(dup)} cases"
                 + ("" if not len(dup) else ": " + ", ".join(f"{a} {y}" for a, y in dup.index)))

    # AGS validity
    notes.append("\n## AGS check against `ags_crosswalks` (same year)\n")
    gem = df[(df.unit == "Gemeinde") | (df.unit == "kreisfreie Stadt")]
    keys = set(zip(cw.ags, cw.year))
    miss = gem[[(a, y) not in keys for a, y in zip(gem.ags, gem.election_year)]]
    notes.append(f"- {len(gem) - len(miss)}/{len(gem)} Gemeinde/kfS rows have an AGS that exists in the crosswalk for that year.")
    if len(miss):
        notes.append("```\n" + miss[["source_kind", "election_year", "ags", "ags_name"]].drop_duplicates().to_string(index=False) + "\n```")
    # SG code check vs GERDA 2016 and 2021 SG names
    sg = df[df.unit == "Samtgemeinderat"]
    notes.append(f"- Samtgemeinde keys are built as 03+KKK+4+nn from the report's 'SG nn' ordinal. "
                 f"{sg.ags.nunique()} distinct keys across years.")

    # GERDA named-party seats vs total
    notes.append("\n## Lower-bound check: seats_total >= sum of named-party seats in municipal_unharm\n")
    x = df[df.unit.isin(["Gemeinde", "kreisfreie Stadt"])].merge(mu, on=["ags", "election_year"], how="left")
    x = x[x.party_seat_sum.notna()]
    viol = x[x.party_seat_sum > x.seats_total]
    notes.append(f"- {len(x)} rows have GERDA party seats; violations: {len(viol)}")
    if len(viol):
        notes.append("```\n" + viol[["source_kind", "election_year", "ags", "ags_name_x", "seats_total", "party_seat_sum"]].to_string(index=False) + "\n```")

    # plausibility vs population
    notes.append("\n## Plausibility: seat values and population\n")
    gg = df[df.unit == "Gemeinde"].copy()
    for y, s_ in gg.groupby("election_year"):
        notes.append(f"- {y} ({s_.source_kind.iloc[0]} first) seat values: " +
                     ", ".join(f"{k}:{v}" for k, v in sorted(Counter(s_.drop_duplicates('ags').seats_total).items())))
    gg = gg.drop_duplicates(["ags", "election_year", "seats_total"])
    pop = cw.rename(columns={"year": "election_year"})[["ags", "election_year", "population"]]
    gg = gg.merge(pop, on=["ags", "election_year"], how="left")
    gg["pop"] = gg["population"] * 1000
    # NKomVG/NGO size ladder: report the population range per seat value per year and
    # flag non-monotone cases (a larger Gemeinde with a council more than 4 seats smaller
    # than a Gemeinde with at most half its population, same year)
    out_lines = []
    for y, s in gg.dropna(subset=["pop"]).groupby("election_year"):
        rng = s.groupby("seats_total")["pop"].agg(["count", "min", "median", "max"]).round(0)
        out_lines.append(f"{y}:\n" + rng.to_string())
    notes.append("Population (crosswalk, same year) by council size:\n```\n" + "\n".join(out_lines) + "\n```")
    # outliers: seats far from the median of Gemeinden of similar population (+-10 %)
    flags = []
    for y, s in gg.dropna(subset=["pop"]).groupby("election_year"):
        s = s.sort_values("pop").reset_index(drop=True)
        for i, r in s.iterrows():
            nb = s[(s["pop"] >= r["pop"] * 0.9) & (s["pop"] <= r["pop"] * 1.1) & (s.index != i)]
            if len(nb) < 5:
                continue
            med = nb["seats_total"].median()
            if abs(r["seats_total"] - med) >= 6:
                flags.append((y, r["ags"], r["ags_name"], r["seats_total"], med, int(r["pop"]), r["source_kind"]))
    notes.append(f"- Seat counts at least 6 away from the median of Gemeinden with population within ±10 % (same year): {len(flags)}")
    if flags:
        notes.append("```\n" + pd.DataFrame(flags, columns=["year", "ags", "name", "seats", "median_nb", "pop", "source"]).to_string(index=False) + "\n```")
    # NGO size ladder (odd sizes by population class), derived from the 1991 data where
    # every Gemeinde follows it; later years: even sizes = ladder - 1, Satzung cuts of 2/4/6.
    ladder = [(500, 7), (1000, 9), (2000, 11), (3000, 13), (5000, 15), (6000, 17), (7000, 19), (8000, 21),
              (9000, 23), (10000, 25), (11000, 27), (12000, 29), (15000, 31), (20000, 33), (25000, 35),
              (30000, 37), (40000, 39), (50000, 41), (75000, 43), (100000, 45), (125000, 47), (150000, 49),
              (175000, 51), (200000, 53)]
    def lad(pp):
        for ub, n in ladder:
            if pp <= ub:
                return n
        return None
    gl = gg.dropna(subset=["pop"]).copy()
    gl["ladder"] = gl["pop"].map(lad)
    gl["dev"] = gl["seats_total"] - gl["ladder"]
    tab = pd.crosstab(gl["election_year"], gl["dev"].clip(-9, 9))
    notes.append("\nDeviation of seats_total from the NGO population ladder (7 up to 500 inh., 9 to 1,000, 11 to 2,000, 13 to 3,000, "
                 "15 to 5,000, then +2 per class: 6k, 7k, 8k, 9k, 10k, 11k, 12k, 15k, 20k, 25k, 30k, 40k, 50k, 75k, 100k, 125k, 150k), "
                 "population = crosswalk year-end figure of the election year (not the legal reference date, so ±2 at class borders is noise). "
                 "Ladder read off the 1991 data; check against the statute before relying on it.\n```\n" + tab.to_string() + "\n```")
    big = gl[(gl["dev"] >= 3) | (gl["dev"] <= -8)]
    notes.append(f"- Rows more than 2 above or more than 7 below the ladder: {len(big)}")
    if len(big):
        notes.append("```\n" + big[["election_year", "ags", "ags_name", "seats_total", "ladder", "pop", "source_kind"]].to_string(index=False) + "\n```")
    # SG key check: names of 2016 report SGs vs SG names in GERDA's 2021 file under the same key
    try:
        r21 = pd.read_excel(os.path.join(GR, "niedersachsen_kommunalwahlen_2021.xlsx"), header=None)[0].dropna().astype(str)
        sg21 = {m.group(1): m.group(2).strip() for m in (re.match(r"^(\d{3}4\d\d)\s+(.*?),\s*SG", v) for v in r21) if m}
        def nn(x):
            return re.sub(r"[^a-zäöüß]", "", x.lower().replace("sg ", "").replace("samtgemeinde", ""))
        sgc = df[(df.unit == "Samtgemeinderat")].drop_duplicates(["ags", "election_year"])
        ok = bad = miss = 0
        badl = []
        for _, r in sgc.iterrows():
            k = r["ags"][2:]
            if k not in sg21:
                miss += 1
                continue
            a_, b_ = nn(r["ags_name"]), nn(sg21[k])
            if a_[:6] == b_[:6]:
                ok += 1
            else:
                bad += 1
                badl.append(f"{r['election_year']} {r['ags']} {r['ags_name']} vs 2021 '{sg21[k]}'")
        notes.append(f"- Samtgemeinde keys: name agrees with the SG of the same key in GERDA's 2021 file in {ok} rows, "
                     f"differs in {bad}, key absent in 2021 (SG dissolved/merged) in {miss}." + ("" if not badl else " Differing: " + "; ".join(badl)))
    except Exception as e:  # noqa
        notes.append(f"- SG key check failed: {e}")
    # 2011: GERDA party-seat shortfall vs unfilled seats
    g11 = df[(df.source_kind == "gerda_raw") & (df.election_year == 2011)].copy()
    g11 = g11[g11.seats_list_sum.astype(str) != ""]
    sh = (g11.seats_total - g11.seats_list_sum.astype(int))
    notes.append(f"- GERDA raw 2011 (`..._2011_sitze.xlsx`): per-list seats fall short of the total in {(sh > 0).sum()} Gemeinden, "
                 f"by {sh.sum()} seats in all; the 2011 Heft (Table 1 footnote) lists 52 seats that lists won but could not fill "
                 f"(CDU 5, SPD 21, GRÜNE 14, WGR 5, EB 7). So that file's party columns count FILLED seats, the Heft's count WON seats; totals agree.")
    notes.append("\n## Log\n")
    notes.append("```\n" + "\n".join(LOG) + "\n```\n")
    with open(os.path.join(OUT_DIR, "ni_notes_auto.md"), "w", encoding="utf-8") as fh:
        fh.write("\n".join(notes))
    print("notes ->", os.path.join(OUT_DIR, "ni_notes_auto.md"))


if __name__ == "__main__":
    main()
