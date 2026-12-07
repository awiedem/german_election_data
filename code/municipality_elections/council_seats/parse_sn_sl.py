"""Council sizes (seats_total) for Sachsen (2004, 2009, 2014, 2019) and Saarland (2014, 2019).

Run: python3 code/municipality_elections/00_council_seats_total.py (runs parse_sn_sl.py)
Reads raw files only; writes out/sn.csv, out/sl.csv and diagnostics in out/sn_sl_diag/.

Sources
- SN 2004: StaLA Sachsen B VII 3-1 T1 5j/04 (vorläufig), Tab. 2 per Gemeinde. The PDF's
  fonts are shifted by 29 code points (digits come out as control characters in
  pdftotext); decode_shift29() maps them back.
- SN 2009: B VII 3-1 5j/09 (vorläufig), Tab. 2 per Gemeinde (clean text layer).
- SN 2014: B VII 3-1 5j/14 (vorläufig) as xls, sheet 'Tab. 2'.
- SN 2014/2019: compiled xlsx by Landkreis (names only, no kreisfreie Städte).
- SL 2014: Statistisches Amt Saarland, Einzelschrift 126 (vorläufig), Tab. 10.
- SL 2019: Einzelschrift 134 (endgültig), Tab. 22a-f (per-list seats, no total column).
- SL 2019 gerda_raw: data/municipal_elections/raw/saarland/GRW_Sitzverteilung_2019.xlsx.
"""
import collections
import html
import json
import os
import re
import subprocess
import sys
import unicodedata

import pandas as pd

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from common import CONTRIB, REPO, OUT_DIR, pad_ags, write_rows  # noqa: E402

TMP = os.path.join(OUT_DIR, "cache")
DIAG = os.path.join(OUT_DIR, "sn_sl_diag")
os.makedirs(TMP, exist_ok=True)
os.makedirs(DIAG, exist_ok=True)

NOTES = collections.defaultdict(list)   # free-text findings per topic
LAND = {}   # SN Table 1 Land totals per year
ELIG_DIFF = []   # (year, ags, name, source eligible, GERDA eligible)


def note(topic, msg):
    NOTES[topic].append(msg)
    print(f"[{topic}] {msg}")


# --------------------------------------------------------------------------- names
def gerda_names(state):
    p = os.path.join(REPO, "data/municipal_elections/final/municipal_unharm.csv")
    d = pd.read_csv(p, dtype={"ags": str, "state": str},
                    usecols=["ags", "election_year", "ags_name", "state", "eligible_voters"])
    d = d[d.state == state].copy()
    d["ags"] = d.ags.map(pad_ags)
    return d


SUFFIX_RE = re.compile(r",\s*(stadt|kurort|bergstadt|universitatsstadt|hochschulstadt|grosse kreisstadt|"
                       r"landeshauptstadt|stadt und kurort|kurort und stadt|hohenluftkurort|erholungsort)\b.*$")


def norm_name(s):
    s = unicodedata.normalize("NFKD", str(s).strip())
    s = "".join(c for c in s if not unicodedata.combining(c))
    s = s.lower().replace("ß", "ss").replace("ł", "l")
    s = SUFFIX_RE.sub("", s)
    s = re.sub(r"[.\-/(),]", " ", s)
    return re.sub(r"\s+", " ", s).strip()


def name_variants(name):
    name = str(name).strip()
    out = [name]
    parts = name.split("/")
    for k in range(len(parts) - 1, 0, -1):          # drop trailing '/...' segments (Sorbian names)
        out.append("/".join(parts[:k]))
    if "  " in name:                                  # 'Ebersbach  Döbeln' (2004: Kreis appended)
        out.append(name.split("  ")[0])
    return out


class NameMatcher:
    """Match a printed Gemeinde name to GERDA's ags for the same election year.
    Order: manual pin -> exact -> normalised (all '/'-variants), optionally within a
    Kreis prefix; ties are broken by equal eligible voters when the source gives them."""

    def __init__(self, names_df, year, manual=None):
        z = names_df[names_df.election_year == year]
        self.names = dict(zip(z.ags, z.ags_name))
        self.elig = dict(zip(z.ags, z.eligible_voters))
        self.exact = collections.defaultdict(list)
        self.norm = collections.defaultdict(list)
        for a, n in zip(z.ags, z.ags_name):
            self.exact[n].append(a)
            self.norm[norm_name(n)].append(a)
            short = re.sub(r"\s*\(Landkreis [^)]*\)", "", n)      # 'Ebersbach (Landkreis Meißen)'
            if short != n and a not in self.norm[norm_name(short)]:
                self.norm[norm_name(short)].append(a)
        self.manual = manual or {}

    def match(self, name, kreis_prefix=None, eligible=None):
        def keep(c):
            return [a for a in c if kreis_prefix is None or a.startswith(kreis_prefix)]
        if name in self.manual:
            tgt = self.manual[name]
            c = keep(self.exact.get(tgt, [])) or keep([tgt] if tgt in self.names else [])
            if len(c) == 1:
                return c[0], "manual"
        cands = keep(self.exact.get(name, []))
        how = "exact"
        if len(cands) != 1:
            cands = []
            for v in name_variants(name):
                cands += [a for a in keep(self.norm.get(norm_name(v), [])) if a not in cands]
                if cands:
                    break
            how = "normalised"
        if len(cands) > 1 and eligible is not None:
            c2 = [a for a in cands if pd.notna(self.elig.get(a)) and abs(self.elig[a] - eligible) <= max(5, 0.01 * eligible)]
            if len(c2) == 1:
                return c2[0], how + "+eligible"
        if len(cands) == 1:
            return cands[0], how
        return None, f"no unique match ({len(cands)} candidates: {cands})"


# --------------------------------------------------------------------------- bbox words
WORD_RE = re.compile(r'<word xMin="([\d.]+)" yMin="([\d.]+)" xMax="([\d.]+)" yMax="([\d.]+)">(.*?)</word>', re.S)


def decode_shift29(s):
    special = {"l": "ä", "|": "ö", "\x81": "ü", "h": "Ü", "\x89": "ß", "\x8b": "©"}
    out = []
    for ch in s:
        if ch in special:
            out.append(special[ch])
        elif ord(ch) < 0x63:
            out.append(chr(ord(ch) + 29))
        else:
            out.append(ch)
    return "".join(out)


def bbox_pages(pdf, decode=None):
    cache = os.path.join(TMP, os.path.basename(pdf) + ".bbox.html")
    if not os.path.exists(cache):
        subprocess.run(["pdftotext", "-bbox", pdf, cache], check=True)
    raw = open(cache, encoding="utf-8", errors="surrogateescape").read()
    pages = raw.split("<page ")[1:]
    out = []
    for pg in pages:
        words = []
        for m in WORD_RE.finditer(pg):
            t = html.unescape(m.group(5))
            if decode:
                t = decode(t)
            t = t.strip()
            if re.fullmatch(r"[\d ]+", t):
                t = t.replace(" ", "")
            words.append(dict(x0=float(m.group(1)), y0=float(m.group(2)),
                              x1=float(m.group(3)), y1=float(m.group(4)), t=t))
        out.append(words)
    return out


def lines_of(words, tol=3.0):
    ws = sorted(words, key=lambda w: (w["y0"], w["x0"]))
    lines = []
    for w in ws:
        if lines and abs(w["y0"] - lines[-1]["y"]) <= tol:
            lines[-1]["w"].append(w)
        else:
            lines.append(dict(y=w["y0"], w=[w]))
    for l in lines:
        l["w"].sort(key=lambda w: w["x0"])
        l["text"] = " ".join(w["t"] for w in l["w"])
    return lines


INT_RE = re.compile(r"^\d+$")


def parse_sn_table2(pdf, year, decode=None, first_page=1, last_page=None):
    """Return list of dict(name, seats_total, list_rows=[(label, seats)], page)."""
    pages = bbox_pages(pdf, decode)
    blocks = []
    cur = None
    sitze_win = None
    state = None
    for pno, words in enumerate(pages, start=1):
        if pno < first_page or (last_page and pno > last_page):
            continue
        lines = lines_of(words)
        texts = [l["text"] for l in lines]
        if not any("Wahlberechtigte" in t for t in texts) and not any("davon entfielen" in t for t in texts) \
                and not (cur and any(t.strip().startswith(("CDU", "SPD", "FDP")) for t in texts)):
            continue
        # header: first 'Sitze' word in the upper part (current year's seat column)
        hdr = [w for l in lines for w in l["w"] if w["t"] == "Sitze" and w["y0"] < 220]
        if not hdr:
            continue
        hdr.sort(key=lambda w: w["x0"])
        sx0, sx1 = hdr[0]["x0"], hdr[0]["x1"]
        sitze_win = (sx0 - 14, sx1 + 10)
        hdr_y = hdr[0]["y1"]
        pct = sorted([w for l in lines for w in l["w"] if w["t"] == "%" and w["y0"] < 220], key=lambda w: w["x0"])
        pct_x0 = pct[0]["x0"] if pct else sx0 - 40
        if any(l["text"].startswith("Anzahl der Gemeinden") for l in lines):
            # Table 1 (Land): number of Gemeinden and total seats
            for l in lines:
                nums = [w["t"] for w in l["w"] if sitze_win[0] <= (w["x0"] + w["x1"]) / 2 <= sitze_win[1]]
                absn = "".join(w["t"] for w in l["w"] if (w["x0"] + w["x1"]) / 2 < pct_x0 - 3 and re.fullmatch(r"\d+", w["t"]))
                if l["text"].startswith("Anzahl der Gemeinden"):
                    LAND[year] = dict(n_gem=int(absn) if absn else None, seats=None)
                    LAND[year]["seats_from_count_line"] = "".join(nums)
                if l["text"].strip().startswith("gültige Stimmen"):
                    LAND[year]["seats"] = int("".join(nums)) if nums else None
            continue
        for i, l in enumerate(lines):
            if l["y"] <= hdr_y + 2:
                continue
            t = l["text"]
            first = l["w"][0]["t"]
            if first == "Wahlberechtigte":
                # Gemeinde name = nearest previous line after header that has no digits
                name = None
                for j in range(i - 1, -1, -1):
                    if lines[j]["y"] <= hdr_y + 2:
                        break
                    tj = lines[j]["text"].strip()
                    if tj and not re.search(r"\d", tj):
                        name = tj
                        break
                if cur:
                    blocks.append(cur)
                absn = "".join(w["t"] for w in l["w"] if (w["x0"] + w["x1"]) / 2 < pct_x0 - 3 and re.fullmatch(r"\d+", w["t"]))
                cur = dict(name=name, seats_total=None, list_rows=[], page=pno, state="head",
                           eligible=int(absn) if absn else None)
                continue
            if cur is None:
                continue
            seat_words = [w for w in l["w"] if sitze_win[0] <= (w["x0"] + w["x1"]) / 2 <= sitze_win[1]]
            label_words = [w for w in l["w"] if w["x1"] < sitze_win[0] - 60 and not INT_RE.match(w["t"].replace(".", ""))]
            if t.strip().startswith("gültige Stimmen"):
                sv = [w["t"] for w in seat_words]
                cur["seats_total"] = int(sv[0]) if sv and INT_RE.match(sv[0]) else None
                cur["seats_total_raw"] = sv
                continue
            if "davon entfielen" in t:
                cur["state"] = "lists"
                continue
            if cur.get("state") == "lists":
                # list row: label = words left of first numeric cluster
                lab = []
                for w in l["w"]:
                    if re.match(r"^[\d.x]+$|^-?\d+,\d$", w["t"]) and w["x0"] > 140:
                        break
                    lab.append(w["t"])
                label = " ".join(lab).strip()
                if not label or label.startswith(("©", "Noch", "Statistisches")) or len(lab) == len(l["w"]):
                    continue   # no figures on the line (e.g. the next Gemeinde's name)
                sv = [w["t"] for w in seat_words]
                seats = sv[0] if sv else None
                cur["list_rows"].append((label, seats))
    if cur:
        blocks.append(cur)
    return blocks


def summarize_lists(list_rows):
    """seats_list_sum from per-list rows, excluding subtotal rows."""
    total = 0
    ok = True
    for label, s in list_rows:
        if "zusammen" in label and not label.startswith("Einzelvorschläge"):
            continue
        if s in (None, "x", ".", "-"):
            continue
        if INT_RE.match(s):
            total += int(s)
        else:
            ok = False
    return total if ok else None


# --------------------------------------------------------------------------- Sachsen
SN_KREIS = {  # Landkreis block label in the compiled xlsx -> AGS prefix (2008+ Kreise)
    "LANDKREIS BAUTZEN": "14625", "ERZGEBIRGSKREIS": "14521", "LANDKREIS GÖRLITZ": "14626",
    "LANDKREIS LEIPZIG": "14729", "LANDKREIS MEIßEN": "14627", "LANDKREIS MITTELSACHSEN": "14522",
    "LANDKREIS NORDSACHSEN": "14730", "LANDKREIS SÄCHSISCHE SCHWEIZ-OSTERZGEBIRGE": "14628",
    "VOGTLANDKREIS": "14523", "LANDKREIS ZWICKAU": "14524",
}

LEGAL_SN = {8, 10, 12, 14, 16, 18, 22, 26, 30, 34, 38, 42, 48, 54, 60, 70}


def sn_rows_from_blocks(blocks, year, names, source_file, matcher_manual=None, note_txt=""):
    m = NameMatcher(names, year, matcher_manual)
    rows, unmatched, problems = [], [], []
    seen = collections.Counter()
    for b in blocks:
        if b.get("no_election"):
            problems.append(f"{year} {b['name']} ({b['page']}): {b['no_election']} -> no row")
            continue
        ags, how = m.match(b["name"], eligible=b.get("eligible"))
        if ags is None:
            unmatched.append((b["name"], how, b["page"]))
            continue
        ge = m.elig.get(ags)
        if b.get("eligible") is not None and pd.notna(ge) and int(ge) != b["eligible"]:
            ELIG_DIFF.append((year, ags, b["name"], b["eligible"], int(ge)))
        seen[ags] += 1
        lsum = summarize_lists(b["list_rows"])
        if b["seats_total"] is None:
            problems.append(f"{year} {b['name']} p{b['page']}: no seats_total parsed ({b.get('seats_total_raw')})")
            continue
        if lsum is not None and lsum != b["seats_total"]:
            problems.append(f"{year} {b['name']} ({ags}) p{b['page']}: total {b['seats_total']} != list sum {lsum}: {b['list_rows']}")
        rows.append(dict(state="14", ags=ags, ags_name=m.names.get(ags, b["name"]), election_year=year,
                         election_date={2004: "2004-06-13", 2009: "2009-06-07", 2014: "2014-05-25", 2019: "2019-05-26"}[year],
                         seats_total=b["seats_total"], seats_statutory="", seats_list_sum="" if lsum is None else lsum,
                         majority_vote="", source_kind="contributed", source_file=source_file,
                         source_locator=f"Tab. 2, p. {b['page']}", note=note_txt))
    dups = [a for a, c in seen.items() if c > 1]
    return rows, unmatched, problems, dups


def parse_sn_pdf(year):
    f = {2004: "Sachsen/Sitze_2004.pdf", 2009: "Sachsen/Sitze_2009.pdf"}[year]
    pdf = os.path.join(CONTRIB, f)
    dec = decode_shift29 if year == 2004 else None
    blocks = parse_sn_table2(pdf, year, decode=dec)
    return blocks, f


def parse_sn_2014_xls():
    f = "Sachsen/Sitze_2014.xls"
    d = pd.read_excel(os.path.join(CONTRIB, f), sheet_name="Tab. 2", header=None, dtype=object)
    blocks, cur = [], None
    for i in range(len(d)):
        r = d.iloc[i]
        c0 = str(r[0]).strip() if pd.notna(r[0]) else ""
        c3 = r[3]
        if not c0 and isinstance(c3, str) and c3.strip() and pd.isna(r[4]):
            if cur:
                blocks.append(cur)
            cur = dict(name=c3.strip(), seats_total=None, list_rows=[], page=f"row {i+1}", women=None)
            continue
        if cur is None:
            continue
        if c0.startswith("gültige Stimmen"):
            cur["seats_total"] = int(r[5]) if pd.notna(r[5]) and str(r[5]).strip().isdigit() else None
            cur["seats_total_raw"] = [r[5]]
            continue
        if c0.startswith("davon entf") or c0 in ("Wahlberechtigte", "Wähler") or c0.startswith(("ungültige", "gültige Stimmz")):
            if c0 == "Wahlberechtigte":
                v = r[3]
                if isinstance(v, str) and "keine Gemeinderatswahl" in v:
                    cur["no_election"] = v.strip()
                else:
                    cur["eligible"] = int(v) if pd.notna(v) and str(v).strip().isdigit() else None
            continue
        if c0:
            s = r[5]
            s = None if pd.isna(s) else str(s).strip().replace(".0", "")
            cur["list_rows"].append((c0, s))
    if cur:
        blocks.append(cur)
    return blocks, f


def parse_sn_compiled_xlsx():
    """Return {year: [(kreis_label, name, seats_total, list_sum, wv_count)]} and Kreis subtotal checks."""
    f = "Sachsen/Sitze_2014_2019.xlsx"
    out = {}
    checks = []
    for sheet in ("2014", "2019"):
        d = pd.read_excel(os.path.join(CONTRIB, f), sheet_name=sheet, header=None, dtype=object)
        kreis, hdr, recs = None, None, []
        k_expect = {}
        for i in range(len(d)):
            r = [d.iloc[i, j] for j in range(d.shape[1])]
            c0 = str(r[0]).strip() if pd.notna(r[0]) else ""
            if c0 in SN_KREIS:
                kreis = c0
                n_g = int(re.search(r"(\d+)", str(r[7])).group(1))
                n_s = int(str(r[8]).split(":")[1].strip().replace(".", ""))
                k_expect[kreis] = (n_g, n_s)
                continue
            if c0 == "Gemeinde":
                hdr = [str(x).strip() if pd.notna(x) else "" for x in r]
                continue
            if kreis is None or not c0 or c0.startswith(("Legende", "[Anm")):
                continue
            tot = r[1]
            if pd.isna(tot) or not str(tot).strip().replace(".0", "").isdigit():
                continue
            tot = int(float(tot))
            lsum, wv_n = 0, None
            for j in range(2, 9):
                v = r[j]
                if pd.isna(v):
                    continue
                s = str(v).strip()
                if s in ("-", ""):
                    continue
                mm = re.match(r"^(\d+)(?:\.0)?\s*(?:\((\d+)[,)\s].*)?$", s) or re.match(r"^(\d+)(?:\.0)?\s*\((.*)\).*$", s)
                if not mm:
                    checks.append(f"{sheet} {c0}: unparsed cell {hdr[j] if hdr else j}={s!r}")
                    continue
                lsum += int(mm.group(1))
                if mm.group(2) and mm.group(2).isdigit():
                    wv_n = int(mm.group(2))
                if "(" in s and not re.match(r"^\d+(\.0)?\s*\(\d+\)$", s):
                    checks.append(f"{sheet} {c0}: annotated cell {hdr[j] if hdr else j}={s!r} (leading number used)")
            recs.append(dict(kreis=kreis, name=c0, seats_total=tot, list_sum=lsum, wv_n=wv_n, row=i + 1))
        # Kreis subtotal checks
        for k, (n_g, n_s) in k_expect.items():
            got = [x for x in recs if x["kreis"] == k]
            gs = sum(x["seats_total"] for x in got)
            if len(got) != n_g or gs != n_s:
                checks.append(f"{sheet} {k}: header says {n_g} Gemeinden / {n_s} Sitze, rows give {len(got)} / {gs}")
        out[int(sheet)] = recs
    return out, f, checks


SN_MANUAL = {
    # source label -> GERDA ags_name. Pins after inspection; the typos are the source's.
    "Ebersbach Riesa-Großenhain": "Ebersbach (Landkreis Riesa-Großenhain)",   # 2004 report
    "Ebersbach Döbeln": "Ebersbach (Landkreis Döbeln)",                       # 2004 report
    "Schematal": "Sehmatal",                                                  # compiled xlsx typo
    "Diera-Zehlen": "Diera-Zehren",                                           # compiled xlsx typo
    "Hartmannsdorf b. Kiirchberg": "Hartmannsdorf b. Kirchberg",              # compiled xlsx typo
    "Neustadt i. Sa.": "Neustadt in Sachsen, Stadt",
    "Krauschwitz/Krušwica": "Krauschwitz i.d. O.L.",
}


def build_sn():
    names = gerda_names("14")
    all_rows = []
    diag = {}
    # --- 2004, 2009 PDFs
    for year in (2004, 2009):
        blocks, f = parse_sn_pdf(year)
        rows, unmatched, problems, dups = sn_rows_from_blocks(
            blocks, year, names, f, matcher_manual=SN_MANUAL, note_txt="vorläufiges Ergebnis (preliminary)")
        note("SN", f"{year} PDF: {len(blocks)} Gemeinde blocks, {len(rows)} matched, "
                   f"{len(unmatched)} unmatched, {len(problems)} total/list mismatches, dup AGS {dups}")
        for u in unmatched:
            note("SN-unmatched", f"{year} PDF: {u}")
        for p in problems:
            note("SN-check", p)
        diag[f"pdf{year}"] = dict(n_blocks=len(blocks), sum_seats=sum(r["seats_total"] for r in rows))
        all_rows += rows
    # --- 2014 xls
    blocks, f = parse_sn_2014_xls()
    rows14, unmatched, problems, dups = sn_rows_from_blocks(
        blocks, 2014, names, f, note_txt="vorläufiges Ergebnis (preliminary)")
    for r in rows14:
        r["source_locator"] = r["source_locator"].replace("Tab. 2, p. ", "sheet 'Tab. 2', ")
    note("SN", f"2014 xls: {len(blocks)} blocks, {len(rows14)} matched, {len(unmatched)} unmatched, "
               f"{len(problems)} total/list mismatches, dup AGS {dups}")
    for u in unmatched:
        note("SN-unmatched", f"2014 xls: {u}")
    for p in problems:
        note("SN-check", p)
    all_rows += rows14
    # --- compiled xlsx 2014/2019
    comp, f, checks = parse_sn_compiled_xlsx()
    for c in checks:
        note("SN-check", f"compiled xlsx: {c}")
    for year, recs in comp.items():
        m = NameMatcher(names, year, SN_MANUAL)
        n_ok = 0
        seen = collections.Counter()
        for x in recs:
            ags, how = m.match(x["name"], kreis_prefix=SN_KREIS[x["kreis"]])
            if ags is None:
                note("SN-unmatched", f"{year} compiled xlsx: {x['name']!r} ({x['kreis']}): {how}")
                continue
            seen[ags] += 1
            n_ok += 1
            if x["list_sum"] != x["seats_total"]:
                note("SN-check", f"{year} compiled xlsx {x['name']} ({ags}): Sitze {x['seats_total']} != sum of list cells {x['list_sum']}")
            all_rows.append(dict(state="14", ags=ags, ags_name=m.names.get(ags, x["name"]), election_year=year,
                                 election_date={2014: "2014-05-25", 2019: "2019-05-26"}[year],
                                 seats_total=x["seats_total"], seats_statutory="", seats_list_sum=x["list_sum"],
                                 majority_vote="", source_kind="contributed", source_file=f,
                                 source_locator=f"sheet '{year}', row {x['row']}",
                                 note="compiled table by Landkreis (no kreisfreie Städte); provenance per source list: StaLA 'per Mail'"))
        dups = [a for a, c in seen.items() if c > 1]
        note("SN", f"{year} compiled xlsx: {len(recs)} rows, {n_ok} matched, dup AGS {dups}")
    validate_sn(all_rows, names)
    return all_rows


def population_lookup():
    p = os.path.join(REPO, "data/crosswalks/final/ags_crosswalks.csv")
    d = pd.read_csv(p, dtype={"ags": str}, usecols=["ags", "year", "population"])
    d["ags"] = d.ags.map(pad_ags)
    d = d.groupby(["ags", "year"], as_index=False).population.max()
    return {(a, y): p * 1000 for a, y, p in zip(d.ags, d.year, d.population)}


def size_outliers(rows, legal, pop, state_tag, tol_steps_below=1):
    """Flag sizes outside the legal set, and sizes two or more legal steps away from
    the median size of Gemeinden with similar population (+-15 %) in the same
    election year and source. One-step deviations are common and legal (Satzung
    reductions, seats left vacant for lack of candidates, transitional rules after
    mergers), so they are not flagged."""
    legal = sorted(legal)
    by = collections.defaultdict(list)
    for r in rows:
        p = pop.get((r["ags"], r["election_year"] - 1)) or pop.get((r["ags"], min(r["election_year"] - 1, 2020)))
        by[(r["election_year"], r["source_file"])].append((r, p))
    for (y, f), lst in sorted(by.items()):
        for r, p in lst:
            s = r["seats_total"]
            if s not in legal:
                note(f"{state_tag}-implausible", f"{y} {r['ags_name']} ({r['ags']}) [{os.path.basename(f)}]: {s} seats not a legal size {legal}"
                     + (f"; pop {int(p)}" if p else ""))
            if not p:
                continue
            peers = [x["seats_total"] for x, q in lst if q and abs(q - p) <= 0.15 * p and x is not r]
            if len(peers) < 5:
                continue
            med = sorted(peers)[len(peers) // 2]
            if med in legal and s in legal:
                step = legal.index(s) - legal.index(med)
                if abs(step) >= 2:
                    note(f"{state_tag}-outlier", f"{y} {r['ags_name']} ({r['ags']}) [{os.path.basename(f)}]: {s} seats vs median {med} "
                         f"of {len(peers)} Gemeinden with similar population (pop {int(p)})")


def validate_sn(rows, names):
    # Land totals from Table 1 of the reports
    for y in (2004, 2009):
        got = [r for r in rows if r["election_year"] == y and r["source_file"].endswith(".pdf")]
        land = LAND.get(y, {})
        note("SN-check", f"{y} Tab. 1 Land: {land.get('n_gem')} Gemeinden, {land.get('seats')} seats; "
                         f"parsed Tab. 2: {len(got)} Gemeinden, {sum(r['seats_total'] for r in got)} seats")
    # eligible voters vs GERDA (identification check of the AGS match)
    by = collections.Counter(y for y, *_ in ELIG_DIFF)
    for y in sorted(by):
        note("SN-check", f"{y}: {by[y]} matched Gemeinden whose Wahlberechtigte differ from GERDA eligible_voters "
                         f"(examples: {[(n, s, g) for yy, a, n, s, g in ELIG_DIFF if yy == y][:5]})")
    big = [(y, a, n, s, g) for y, a, n, s, g in ELIG_DIFF if abs(s - g) > max(20, 0.02 * g)]
    for y, a, n, s, g in big:
        note("SN-check", f"{y} {n} ({a}): Wahlberechtigte {s} vs GERDA {g} (>2 %): check the name match")
    # 2014: official xls vs compiled xlsx
    xls = {r["ags"]: r for r in rows if r["election_year"] == 2014 and r["source_file"].endswith(".xls")}
    cmp_ = {r["ags"]: r for r in rows if r["election_year"] == 2014 and r["source_file"].endswith(".xlsx")}
    both = set(xls) & set(cmp_)
    diff = sorted(a for a in both if xls[a]["seats_total"] != cmp_[a]["seats_total"])
    note("SN", f"2014 xls vs compiled xlsx: {len(both)} Gemeinden in both, {len(diff)} differ; "
               f"only in xls: {sorted(xls[a]['ags_name'] for a in set(xls) - set(cmp_))}; "
               f"only in compiled: {sorted(cmp_[a]['ags_name'] for a in set(cmp_) - set(xls))}")
    for a in diff:
        note("SN-disagree", f"2014 {xls[a]['ags_name']} ({a}): official B VII 3-1 xls {xls[a]['seats_total']} "
                            f"(list sum {xls[a]['seats_list_sum']}) vs compiled xlsx {cmp_[a]['seats_total']} "
                            f"(list cells {cmp_[a]['seats_list_sum']})")
    # 2009 report shows 2004 only as a Land total; 2004 PDF vs 2009 report's 2004 column (Land)
    # size outliers
    pop = population_lookup()
    size_outliers(rows, LEGAL_SN, pop, "SN")


# --------------------------------------------------------------------------- Saarland
SL_MANUAL = {  # source label -> GERDA ags_name
    "Großrosseln": "Grossrosseln", "Sulzbach/Saar": "Sulzbach", "Spies.-Elversb.": "Spiesen-Elversberg",
    "Dillingen": "Dillingen/Saar", "Rehl.-Siersb.": "Rehlingen-Siersburg", "St. Ingbert": "St.Ingbert",
}
SL_AGG_WORDS = ("SAARLAND", "RV ", "LK ", "Landkreis", "Regional", "Saarpfalz-Kreis", "Saarpfalz- Kreis", "Saarpfalz-Kreis")


def sl_is_agg(label):
    return label.upper() == "SAARLAND" or any(label.startswith(w) or w in label for w in SL_AGG_WORDS[1:]) or label.endswith("Kreis")


def sl_name_to_ags(sl_names, year):
    z = sl_names[sl_names.election_year == year]
    return {n: a for a, n in zip(z.ags, z.ags_name)}


def sl_lookup(label, n2a):
    nm = SL_MANUAL.get(label, label)
    if nm in n2a:
        return n2a[nm]
    norm = {norm_name(k): v for k, v in n2a.items()}
    return norm.get(norm_name(nm))


def pdftext_pages(pdf):
    cache = os.path.join(TMP, os.path.basename(pdf) + ".layout.txt")
    if not os.path.exists(cache):
        subprocess.run(["pdftotext", "-layout", pdf, cache], check=True)
    return open(cache, encoding="utf-8").read().split("\f")


def parse_sl_2014():
    """Tab. 10 spans 4 pages (columns continued); each page holds the same 59 rows
    (Land, 6 Kreise, 52 Gemeinden) in the same order; only the first page has labels."""
    f = "Saarland/Sitze_2014.pdf"
    pages = pdftext_pages(os.path.join(CONTRIB, f))
    tpages = [i for i, p in enumerate(pages) if "10 Sitzverteilung bei der Gemeinderatswahl 2014" in p]
    tables = []
    for i in tpages:
        rows = []
        for l in pages[i].splitlines():
            s = l.rstrip()
            if not s.strip() or "Sitzverteilung" in s or "Seite" in s or "Statistisches" in s or "Europawahl" in s:
                continue
            toks = s.split()
            nums = [t for t in toks if re.fullmatch(r"\d+", t)]
            if len(nums) < 3:
                continue
            label = " ".join(t for t in toks if not re.fullmatch(r"\d+", t)).strip()
            rows.append((label, [int(x) for x in nums]))
        tables.append((i + 1, rows))
    n0 = len(tables[0][1])
    for pno, rows in tables:
        if len(rows) != n0:
            note("SL-check", f"2014 Tab. 10 page {pno}: {len(rows)} rows vs {n0} on first page")
    out = []
    for k, (lab, nums) in enumerate(tables[0][1]):
        tot = nums[0]
        lsum = sum(nums[1:]) + sum(sum(rows[k][1]) for _, rows in tables[1:])
        # labels on later label-bearing pages must agree
        for pno, rows in tables[1:]:
            if rows[k][0] and rows[k][0] != lab:
                note("SL-check", f"2014 Tab. 10 page {pno} row {k}: label {rows[k][0]!r} vs {lab!r}")
        out.append(dict(label=lab, total=tot, list_sum=lsum))
    return out, f, [p for p, _ in tables]


def parse_sl_2019_pdf():
    """Tab. 22a-f: per-list seats per Gemeinde, no total column. Labels may wrap
    ('Spiesen-' / numbers / 'Elversberg'); aggregate (Kreis) rows are flagged."""
    f = "Saarland/Sitze_2019.pdf"
    pages = pdftext_pages(os.path.join(CONTRIB, f))
    out, pnos = [], []
    for i, p in enumerate(pages):
        if "Sitzverteilung bei den Gemeinderatswahlen 2019 nach Gemeinden" not in p:
            continue
        pnos.append(i + 1)
        lines = [l.rstrip() for l in p.splitlines()]
        kind = []
        for s in lines:
            toks = s.split()
            cells = [t for t in toks if re.fullmatch(r"\d+|-", t)]
            words = [t for t in toks if not re.fullmatch(r"\d+|-", t)]
            if len(cells) >= 5:
                kind.append(("num", " ".join(words), cells))
            elif s.strip() and not cells:
                kind.append(("txt", s.strip(), None))
            else:
                kind.append(("blank", "", None))
        for j, (k, lab, cells) in enumerate(kind):
            if k != "num":
                continue
            prev = kind[j - 1] if j > 0 else ("blank", "", None)
            nxt = kind[j + 1] if j + 1 < len(kind) else ("blank", "", None)
            if not lab:
                lab = (prev[1] if prev[0] == "txt" else "") + (nxt[1] if nxt[0] == "txt" else "")
            elif prev[0] == "txt" and prev[1].endswith("-"):
                lab = prev[1] + lab + ((" " + nxt[1]) if nxt[0] == "txt" else "")
            vals = [int(c) for c in cells if c != "-"]
            out.append(dict(label=lab.strip(), list_sum=sum(vals), n_cells=len(cells), page=i + 1))
    return out, f, pnos


def parse_sl_2019_gerda_raw():
    f = "data/municipal_elections/raw/saarland/GRW_Sitzverteilung_2019.xlsx"
    d = pd.read_excel(os.path.join(REPO, f), header=None, dtype=object)
    recs = []
    for i in range(3, len(d)):
        rs, name, tot = d.iloc[i, 0], d.iloc[i, 1], d.iloc[i, 2]
        if pd.isna(rs) or pd.isna(tot):
            continue
        vals = []
        for j in range(3, d.shape[1]):
            v = d.iloc[i, j]
            if pd.notna(v) and str(v).strip() not in ("-", ""):
                vals.append(int(float(v)))
        recs.append(dict(rs=str(rs).strip().replace(".0", ""), name=str(name).strip(), total=int(float(tot)),
                         list_sum=sum(vals), row=i + 1))
    return recs, f


def build_sl():
    names = gerda_names("10")
    rows = []
    LEGAL_SL = {27, 33, 39, 45, 51, 63}
    # ---- 2014 (contributed, vorläufig)
    recs, f, pnos = parse_sl_2014()
    n2a = sl_name_to_ags(names, 2014)
    a2n = {v: k for k, v in n2a.items()}
    agg, gem = [], []
    for r in recs:
        if sl_is_agg(r["label"]):
            agg.append(r)
            continue
        ags = sl_lookup(r["label"], n2a)
        if not ags:
            note("SL-unmatched", f"2014: {r['label']!r}")
            continue
        gem.append((ags, r))
    note("SL", f"2014 Tab. 10 (pages {pnos}): {len(gem)} Gemeinden, {len(agg)} Kreis/Land rows")
    for r in agg:
        note("SL", f"2014 aggregate row {r['label']!r}: Insgesamt {r['total']}, list sum {r['list_sum']}")
    land = [r for r in agg if r["label"].upper() == "SAARLAND"][0]
    s = sum(r["total"] for _, r in gem)
    note("SL-check", f"2014: sum of Gemeinde totals {s} vs SAARLAND row {land['total']} (Land list sum {land['list_sum']})")
    for ags, r in gem:
        if r["total"] != r["list_sum"]:
            note("SL-check", f"2014 {r['label']} ({ags}): Insgesamt {r['total']} != list sum {r['list_sum']}")
        if r["total"] not in LEGAL_SL:
            note("SL-implausible", f"2014 {r['label']} ({ags}): {r['total']} not in {sorted(LEGAL_SL)}")
        rows.append(dict(state="10", ags=ags, ags_name=a2n[ags], election_year=2014, election_date="2014-05-25",
                         seats_total=r["total"], seats_statutory="", seats_list_sum=r["list_sum"], majority_vote="0",
                         source_kind="contributed", source_file=f, source_locator=f"Tab. 10, pp. {pnos[0]}-{pnos[-1]}",
                         note="vorläufiges Ergebnis (preliminary)"))
    # ---- 2019 contributed PDF (list sums only)
    recs19, f19, pn19 = parse_sl_2019_pdf()
    n2a19 = sl_name_to_ags(names, 2019)
    a2n19 = {v: k for k, v in n2a19.items()}
    pdf19, agg19 = {}, []
    for r in recs19:
        if sl_is_agg(r["label"]):
            agg19.append(r)
            continue
        ags = sl_lookup(r["label"], n2a19)
        if not ags:
            note("SL-unmatched", f"2019 PDF: {r['label']!r} (p{r['page']})")
            continue
        if ags in pdf19:
            note("SL-check", f"2019 PDF: duplicate {r['label']!r}")
        pdf19[ags] = r
    note("SL", f"2019 Tab. 22a-f (pages {pn19}): {len(pdf19)} Gemeinden matched, {len(agg19)} Kreis rows")
    # Kreis rows vs sums of their Gemeinden
    kreis_of = {"Regional": "10041", "Merzig": "10042", "Neunkirchen": "10043", "Saarlouis": "10044",
                "Saarpfalz": "10045", "Wendel": "10046"}
    for r in agg19:
        pref = next((v for k, v in kreis_of.items() if k in r["label"]), None)
        s = sum(x["list_sum"] for a, x in pdf19.items() if pref and a.startswith(pref))
        note("SL-check", f"2019 PDF Kreis row {r['label']!r}: {r['list_sum']} vs sum of its Gemeinden {s}")
    # ---- 2019 gerda_raw
    raw, fr = parse_sl_2019_gerda_raw()
    raw_g = {}
    for r in raw:
        if len(r["rs"]) < 4:   # Land / Kreis rows
            note("SL", f"2019 gerda_raw aggregate {r['rs']} {r['name']}: {r['total']} (list sum {r['list_sum']})")
            continue
        ags = pad_ags("10" + r["rs"].zfill(6))
        if ags not in a2n19:
            note("SL-unmatched", f"2019 gerda_raw: {r['rs']} {r['name']} -> {ags} not in GERDA 2019")
            continue
        raw_g[ags] = r
        if r["total"] != r["list_sum"]:
            note("SL-check", f"2019 gerda_raw {r['name']} ({ags}): Sitze insgesamt {r['total']} != list sum {r['list_sum']}")
    note("SL", f"2019 gerda_raw: {len(raw_g)} Gemeinden")
    n_agree = 0
    for ags in sorted(set(pdf19) | set(raw_g)):
        p, g = pdf19.get(ags), raw_g.get(ags)
        if p and g:
            if p["list_sum"] != g["total"]:
                note("SL-disagree", f"2019 {a2n19[ags]} ({ags}): contributed PDF list sum {p['list_sum']} vs GERDA raw total {g['total']}")
            else:
                n_agree += 1
        if p is None:
            note("SL-check", f"2019 {a2n19.get(ags)} ({ags}): missing in contributed PDF parse")
        if g is None:
            note("SL-check", f"2019 {a2n19.get(ags)} ({ags}): missing in GERDA raw")
        tot = g["total"] if g else p["list_sum"]
        if tot not in LEGAL_SL:
            note("SL-implausible", f"2019 {a2n19[ags]} ({ags}): {tot} not in {sorted(LEGAL_SL)}")
        if p:
            rows.append(dict(state="10", ags=ags, ags_name=a2n19[ags], election_year=2019, election_date="2019-05-26",
                             seats_total=p["list_sum"], seats_statutory="", seats_list_sum=p["list_sum"], majority_vote="0",
                             source_kind="contributed", source_file=f19, source_locator=f"Tab. 22a-f, p. {p['page']}",
                             note="no total column in source: seats_total = sum of all lists"))
        if g:
            rows.append(dict(state="10", ags=ags, ags_name=a2n19[ags], election_year=2019, election_date="2019-05-26",
                             seats_total=g["total"], seats_statutory="", seats_list_sum=g["list_sum"], majority_vote="0",
                             source_kind="gerda_raw", source_file=fr, source_locator=f"sheet 'Tabelle1', row {g['row']}",
                             note=""))
    note("SL", f"2019: contributed PDF and GERDA raw agree in {n_agree} of {len(set(pdf19) & set(raw_g))} Gemeinden")
    s19 = sum(r["seats_total"] for r in rows if r["election_year"] == 2019 and r["source_kind"] == "gerda_raw")
    note("SL-check", f"2019: sum of GERDA-raw Gemeinde totals {s19}; report text p. 45 says 1758 seats in total")
    # 2014 vs 2019 changes in size (Satzung changes are legal; list for review)
    t14 = {r["ags"]: r["seats_total"] for r in rows if r["election_year"] == 2014}
    t19 = {r["ags"]: r["seats_total"] for r in rows if r["election_year"] == 2019 and r["source_kind"] == "gerda_raw"}
    for a in sorted(t14):
        if a in t19 and t14[a] != t19[a]:
            note("SL-change", f"{a2n19[a]} ({a}): 2014 {t14[a]} -> 2019 {t19[a]}")
    size_outliers(rows, LEGAL_SL, population_lookup(), "SL")
    # GERDA municipal_unharm named-party seats must not exceed seats_total
    p = os.path.join(REPO, "data/municipal_elections/final/municipal_unharm.csv")
    g = pd.read_csv(p, dtype={"ags": str, "state": str})
    g = g[g.state == "10"]
    sc = [c for c in g.columns if c.startswith("seats_") and not c.startswith("seats_total")]
    g["named_sum"] = g[sc].sum(axis=1, min_count=1)
    g["ags"] = g.ags.map(pad_ags)
    for y in (2014, 2019):
        gy = g[g.election_year == y].set_index("ags")
        n_cmp = 0
        for r in rows:
            if r["election_year"] != y or r["source_kind"] != ("gerda_raw" if y == 2019 else "contributed"):
                continue
            ns = gy.named_sum.get(r["ags"])
            if pd.isna(ns):
                continue
            n_cmp += 1
            if ns > r["seats_total"]:
                note("SL-check", f"{y} {r['ags_name']} ({r['ags']}): GERDA named-party seats {int(ns)} > seats_total {r['seats_total']}")
        note("SL", f"{y}: GERDA municipal_unharm has named-party seats for {n_cmp} Gemeinden; all <= seats_total unless listed")
    return rows


if __name__ == "__main__":
    which = sys.argv[1:] or ["sn", "sl"]
    if "sl" in which:
        sl = build_sl()
        write_rows(sl, "sl")
    if "sn" in which:
        sn = build_sn()
        write_rows(sn, "sn")
    with open(os.path.join(DIAG, "notes_" + "_".join(which) + ".json"), "w", encoding="utf-8") as fh:
        json.dump(NOTES, fh, ensure_ascii=False, indent=1)
