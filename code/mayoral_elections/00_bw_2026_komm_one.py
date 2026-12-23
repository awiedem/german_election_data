#!/usr/bin/env python3
"""Stage-0: Baden-Württemberg Bürgermeister- und Oberbürgermeisterwahlen of
2026 after GERDA's last BW date (11.01.2026), from Komm.ONE's result pages.

In 2026 Komm.ONE moved its results off the votemanager folders that
00_bw_komm_one_scrape.py reads (those return 404 for every 2026 folder, and the
Gemeinden's termine.json list none). The 2026 pages sit at

  https://wahlergebnisse.komm.one/<2+Regierungsbezirk digit>/produktion/
      <AGS without the leading 0>/<id chosen by the Gemeinde>/<YYYYMMDD>/
      buergermeisterwahl_gemeinde/index.html

with no index, so the pages used are listed in the tracked
metadata/bw_2026_komm_one_pages.csv (found by probing; no names). Each page is
either static HTML with the result table, or a JSON app whose table sits in
ergebnisse_*.json.gz (index_metadata.json -> <ptr>_metadata.json -> file).
Both link (presse.html) a CSV with one row per area; its GEMEINDE row gives
A (electorate), B (voters), C (invalid), D (valid) and D1..Dn in ballot order,
then named write-in persons and D999. The script requires the page table and
the CSV to agree on every count and every named candidate's votes.

Output (layout of bw_komm_one_augmented.csv, read by 01/01b next to it):
  raw/baden_wuerttemberg/komm_one_2026/bw_2026_komm_one_parsed.csv     public
  raw/baden_wuerttemberg/komm_one_2026/bw_2026_komm_one_names_restricted.csv
      losing candidates' names (gitignored)
The fetched files stay in komm_one_2026/cache/ (gitignored), with SHA-256 in
komm_one_2026/bw_2026_komm_one_manifest.csv.

Rules (CLAUDE.md, BW Komm.ONE and votemanager supplement):
  * results only where the page says "Amtliches Endergebnis" or
    "vorläufiges Endergebnis" (all districts in); interim counts are left out;
  * a cycle enters only with its decisive round (cycle_complete): a runoff, or
    a first round whose leader has more than half of the valid votes; there is
    no StaLA row to fall back on;
  * write-in votes ("Sonstige", "Wählerbenannte Personen") count in the valid
    votes but are no candidate rows (as in the supplement);
  * the elected person's name is public; every other name goes to the
    restricted file only (newly collected non-winners, user decision 2026-10-29);
  * a runoff candidate is linked to the same person's first-round row by the
    printed name (pair_id); office from bw_parsed.csv (StaLA) for the Gemeinde.

Re-run: python3 code/mayoral_elections/00_bw_2026_komm_one.py
"""
import csv
import datetime
import gzip
import hashlib
import html
import io
import json
import re
import sys
import time
import urllib.error
import urllib.request
from collections import defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RAW = ROOT / "data/mayoral_elections/raw/baden_wuerttemberg"
OUTDIR = RAW / "komm_one_2026"
CACHE = OUTDIR / "cache"
PAGES = ROOT / "data/mayoral_elections/metadata/bw_2026_komm_one_pages.csv"
OUT = OUTDIR / "bw_2026_komm_one_parsed.csv"
OUT_NAMES = OUTDIR / "bw_2026_komm_one_names_restricted.csv"
MANIFEST = OUTDIR / "bw_2026_komm_one_manifest.csv"
STALA = RAW / "bw_parsed.csv"
CUTOFF = "2026-01-11"
UA = "GERDA-research/1.0 (academic)"

FIELDS = ["ags", "election_date", "round", "ags_name", "state", "eligible_voters",
          "number_voters", "valid_votes", "invalid_votes", "ballot_position",
          "candidate_name", "candidate_last_name", "candidate_first_name",
          "candidate_party", "candidate_votes", "is_aggregate", "is_no",
          "candidate_voteshare", "election_type", "source_url", "name_was_public",
          "candidate_rank", "n_candidates", "is_winner", "winner_evidence",
          "cycle_start", "pair_id", "flag_superseded", "flag_decisive_round_missing",
          "cycle_winner", "name_withheld", "election_year", "state_name", "turnout",
          "source", "cycle_complete", "result_status"]
TITLES = re.compile(r"^(Dr\.|Prof\.|Dipl\.-?\w*\.?|apl\.|med\.|rer\.|nat\.|jur\.|phil\.|h\.\s?c\.)$")
WRITE_IN = re.compile(r"^Sonstige$|^Sonstiger Bewerber$|benannte Person", re.I)
COUNT_LABELS = {"Wahlberechtigte": "A", "Wählende": "B", "Wähler": "B",
                "Ungültige Stimmen": "C", "Gültige Stimmen": "D"}


# --------------------------------------------------------------------- fetch
def fetch(url, path):
    """GET once into the cache (never overwritten); back off on 429/503."""
    if path.exists():
        return path.read_bytes()
    for attempt in range(4):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": UA})
            with urllib.request.urlopen(req, timeout=30) as r:
                b = r.read()
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b)
            time.sleep(0.3)
            return b
        except urllib.error.HTTPError as e:
            if e.code in (429, 503):
                time.sleep(15 * (attempt + 1))
                continue
            raise
        except (urllib.error.URLError, TimeoutError):
            time.sleep(10 * (attempt + 1))
    raise RuntimeError(f"could not fetch {url}")


def num(s):
    s = (s or "").strip().replace(".", "").replace("\xa0", "").replace(" ", "")
    if s in ("", "-"):
        return None
    return int(float(s.replace(",", "."))) if re.fullmatch(r"\d+(,\d+)?", s) else None


# --------------------------------------------------------------------- parse
def parse_static(t):
    """Static page: title block and the table holding 'Gültige Stimmen'."""
    k = t.find('class="wahl__name"')
    title = re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", t[k:k + 1500]))).split("Menü")[0]
    for m in re.finditer("<table", t):
        seg = t[m.start():t.find("</table>", m.start())]
        if "Gültige Stimmen" in html.unescape(seg):
            rows = re.findall(r"<tr.*?</tr>", seg, re.S)
            break
    else:
        return title, None
    table = []
    for r in rows[1:]:
        cells = [re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", "", c))).strip()
                 for c in re.findall(r"<t[hd][^>]*>.*?</t[hd]>", r, re.S)]
        if len(cells) >= 2:
            table.append((cells[0], num(cells[1])))
    return title, table


def parse_json_app(gzbytes):
    d = json.loads(gzip.decompress(gzbytes))
    s = json.dumps(d["templates"], ensure_ascii=False)
    title = " | ".join(re.findall(r'"(?:header|subHeader|subSubHeader)": "([^"]*)"', s))
    comp = []

    def find(x):
        if comp:
            return
        if isinstance(x, dict):
            if "footerRows" in x and "bodyRows" in x and any(
                    "ltige Stimmen" in json.dumps(r, ensure_ascii=False) for r in x["footerRows"]):
                comp.append(x)
                return
            for v in x.values():
                find(v)
        elif isinstance(x, list):
            for v in x:
                find(v)
    find(d["templates"])
    if not comp:
        return title, None
    table = []
    for r in comp[0]["bodyRows"] + comp[0]["footerRows"]:
        c = r["cells"]
        # some pages print the name only in the cell's politicalParty block
        lab = (c[0].get("content") or "").strip() or ((c[0].get("politicalParty") or {}).get("name") or "").strip()
        sv = c[1].get("sortValue")
        if isinstance(sv, (int, float)) and not isinstance(sv, bool):
            assert float(sv).is_integer() and sv >= 0, (lab, sv, "count is not a whole number")
            v = int(sv)
        else:
            v = num(str(sv or c[1]["content"]))
        table.append((lab, v))
    sub = " | ".join((comp[0].get("caption") or {}).get("subHeaders") or [])
    return sub + " | " + title, table


def parse_csv(b):
    t = b.decode("utf-8-sig") if not b.startswith(b"\xff\xfe") else b.decode("utf-16")
    rows = list(csv.reader(io.StringIO(t), delimiter=";"))
    h = rows[0]
    gem = [r for r in rows[1:] if len(r) > 3 and r[3] == "GEMEINDE"]
    if len(gem) != 1:
        return None
    r = dict(zip(h, gem[0]))
    col = {k: next((c for c in h if c.endswith(f"({k})")), None) for k in "ABCD"}
    out = {k: num(r[c]) if c else None for k, c in col.items()}
    dcols = sorted((c for c in h if re.fullmatch(r"D\d+", c) and c != "D999"), key=lambda c: int(c[1:]))
    out["D_list"] = [num(r[c]) or 0 for c in dcols]
    out["D999"] = num(r.get("D999", "")) or 0
    return out


def split_label(label):
    """'Dr. Nachname, Vorname' -> (last, first); titles stay in candidate_name."""
    if "," in label:
        last, first = [x.strip() for x in label.split(",", 1)]
    else:
        toks = label.split()
        last, first = toks[-1], " ".join(toks[:-1])
    last = " ".join(t for t in last.split() if not TITLES.match(t))
    first = " ".join(t for t in first.split() if not TITLES.match(t))
    return last, first


def status_of(title):
    if re.search(r"Amtliches Endergebnis", title, re.I):
        return "Amtliches Endergebnis"
    if re.search(r"vorl[äa]ufiges? Endergebnis", title, re.I):
        return "vorläufiges Endergebnis"
    if re.search(r"vorl[äa]ufig", title, re.I):
        return "vorläufig"
    return "Zwischenstand"


def read_page(ags, date, url):
    base = url.rsplit("/", 1)[0] + "/"
    pid = url.split("/")[-4]
    cdir = CACHE / f"{ags}_{date.replace('-', '')}_{re.sub(r'[^0-9A-Za-z-]', '_', pid)}"
    files = []
    t = fetch(url, cdir / "index.html").decode("utf-8")
    files.append(("index.html", url))
    if "Gültige Stimmen" in html.unescape(t):
        title, table = parse_static(t)
    else:
        try:
            meta = json.loads(fetch(base + "index_metadata.json", cdir / "index_metadata.json"))
        except urllib.error.HTTPError as e:
            if e.code != 404:
                raise
            # an empty page shell: the Gemeinde published no result here
            return dict(title="", table=None, csv=None, files=files_paths(files, cdir))
        ptr = meta["metaDataFilePointer"]
        m2 = json.loads(fetch(base + f"{ptr}_metadata.json", cdir / f"{ptr}_metadata.json"))
        f = m2["gebieteMap"][ptr]["file"] + ".json.gz"
        files += [("index_metadata.json", base + "index_metadata.json"),
                  (f"{ptr}_metadata.json", base + f"{ptr}_metadata.json"), (f, base + f)]
        title, table = parse_json_app(fetch(base + f, cdir / f))
    try:
        presse = fetch(base + "presse.html", cdir / "presse.html").decode("utf-8")
        files.append(("presse.html", base + "presse.html"))
    except urllib.error.HTTPError as e:
        if e.code != 404:
            raise
        presse = ""
    links = re.findall(r'href="([^"/#]+\.csv)"', presse)
    gem = None
    for name in ["Ergebnisse_gruppiert_Wahlgebiet.csv", "wahlergebnis-gebietsebenen.csv"]:
        # the JSON app's presse.html is a script shell without links; its
        # pages serve Ergebnisse_gruppiert_Wahlgebiet.csv under the same name
        if name in links or not links:
            try:
                gem = parse_csv(fetch(base + name, cdir / name))
            except urllib.error.HTTPError as e:
                if e.code != 404:
                    raise
                continue
            files.append((name, base + name))
            break
    return dict(title=title, table=table, csv=gem, files=files_paths(files, cdir))


def files_paths(files, cdir):
    return [(n, u, cdir / n) for n, u in files]


def check_page(p):
    """Counts from the table, cross-checked with the CSV. Returns dict or reason.

    The ballot candidates are the named rows before the first write-in row
    ("Sonstige", "Sonstiger Bewerber", "Wählerbenannte Personen"). Write-in
    persons, named or not, are added to the write-in votes, as in the
    votemanager supplement; a page on which a write-in person leads is left
    out for review rather than guessed."""
    if not p["table"]:
        return "no Gemeinde result table"
    counts, named, write_in, named_wi, in_wi = {}, [], 0, [], False
    for lab, v in p["table"]:
        if lab in COUNT_LABELS:
            counts[COUNT_LABELS[lab]] = v
        elif WRITE_IN.search(lab):
            in_wi = True
            write_in += v or 0          # a header row without a number adds 0
        elif not lab:
            return "unlabelled row"
        elif v is None:
            return "named row without votes"
        elif in_wi:
            named_wi.append(v)
        else:
            named.append((lab, v))
    if any(counts.get(k) is None for k in "ABCD") or not named:
        return "incomplete table"
    if named_wi and max(named_wi) >= max(v for _, v in named):
        return "a write-in person leads: review by hand"
    write_in += sum(named_wi)
    A, B, C, D = (counts[k] for k in "ABCD")
    if not D:
        return "no votes counted yet"
    if C + D != B or B > A or sum(v for _, v in named) + write_in != D:
        return "table does not add up"
    g = p["csv"]
    if g is None or not g["D"]:
        p["check"] = "page only (no Gemeinde CSV row with counts)"
    else:
        if (g["A"], g["B"], g["C"], g["D"]) != (A, B, C, D):
            return "page and CSV counts differ"
        # every candidate's votes in its own CSV column; the rest = write-ins
        pool = list(g["D_list"]) + [g["D999"]]
        for _, v in named:
            if v not in pool:
                return "page and CSV candidate votes differ"
            pool.remove(v)
        if sum(pool) != write_in:
            return "page and CSV write-in votes differ"
        p["check"] = "page = CSV"
    return dict(A=A, B=B, C=C, D=D, named=named, write_in=write_in, check=p["check"])


# ---------------------------------------------------------------------- main
def main():
    pages = list(csv.DictReader(open(PAGES, encoding="utf-8")))
    office, names = {}, {}
    with open(STALA, encoding="utf-8") as fh:
        for r in csv.DictReader(fh):
            office[r["ags"]] = r["election_type"]
            names.setdefault(r["ags"], r["ags_name"])
    # Round = order within the Gemeinde: a page 1-6 weeks after another listed
    # page of the Gemeinde is that election's runoff (as in the Komm.ONE
    # scraper: the titles cannot tell, since first-round pages carry a
    # "Teilnehmende an der Stichwahl" block and some runoff pages no word
    # "Stichwahl"). A page with no partner counts as a runoff only if its main
    # heading says so; round_of is read below, after the page is fetched.
    by_ags = defaultdict(list)
    for pg in pages:
        by_ags[pg["ags"]].append(pg["election_date"])
    round_of, lone = {}, set()
    for ags, ds in by_ags.items():
        ds.sort()
        for i, d in enumerate(ds):
            prev = i > 0 and 7 <= (datetime.date.fromisoformat(d) - datetime.date.fromisoformat(ds[i - 1])).days <= 42
            nxt = i + 1 < len(ds) and 7 <= (datetime.date.fromisoformat(ds[i + 1]) - datetime.date.fromisoformat(d)).days <= 42
            assert not (prev and nxt), (ags, d, "three rounds within six weeks")
            round_of[(ags, d)] = "stichwahl" if prev else "hauptwahl"
            if not prev and not nxt:
                lone.add((ags, d))
    rounds, report, manifest = defaultdict(list), [], []
    for pg in pages:
        ags, date, url = pg["ags"], pg["election_date"], pg["page_url"]
        assert re.fullmatch(r"08\d{6}", ags) and date > CUTOFF, pg
        assert datetime.date.fromisoformat(date).weekday() == 6, (ags, date, "not a Sunday")
        assert url.endswith(f"/{date.replace('-', '')}/buergermeisterwahl_gemeinde/index.html") and \
            f"/produktion/{ags.lstrip('0')}/" in url, pg
        assert ags in office, (ags, "Gemeinde not in the StaLA table: office unknown")
        p = read_page(ags, date, url)
        for n, u, path in p["files"]:
            manifest.append(dict(ags=ags, election_date=date, file=n, url=u,
                                 sha256=hashlib.sha256(path.read_bytes()).hexdigest()))
        st = status_of(p["title"])
        # A page with no partner is typed by date as a first round. If its heading
        # names a runoff, list its first round (or review it): typed a runoff, a
        # first-round leader without a majority would be crowned. Headings are
        # unreliable both ways (see above), so this stops instead of guessing.
        # (the whole title: JSON pages without a caption have an empty first part)
        assert not ((ags, date) in lone and re.search(r"[Ss]tichwahl|Neuwahl|2\. Wahlgang", p["title"])), \
            (ags, date, "page without a first round in the list is headed as a runoff")
        rnd = round_of[(ags, date)]
        res = check_page(p)
        if isinstance(res, str):
            report.append((ags, date, rnd, f"left out: {res}"))
            continue
        if st not in ("Amtliches Endergebnis", "vorläufiges Endergebnis"):
            report.append((ags, date, rnd, f"left out: {st}"))
            continue
        if res["check"] != "page = CSV":
            report.append((ags, date, rnd, f"accepted: {res['check']}"))
        rounds[ags].append(dict(date=date, round=rnd, url=url, status=st, **res))
    rows = []
    for ags, rr in sorted(rounds.items()):
        rr.sort(key=lambda r: r["date"])
        assert len({r["date"] for r in rr}) == len(rr), (ags, "two pages on one date")
        # cycles: a runoff belongs to the first round before it within 42 days
        cycles, cur = [], None
        for r in rr:
            if r["round"] == "stichwahl" and cur and cur[-1]["round"] == "hauptwahl" and \
                    (datetime.date.fromisoformat(r["date"]) - datetime.date.fromisoformat(cur[-1]["date"])).days <= 42:
                cur.append(r)
            else:
                cur = [r]
                cycles.append(cur)
        for cyc in cycles:
            last = cyc[-1]
            lead = max(last["named"], key=lambda c: c[1])
            ties = sum(1 for c in last["named"] if c[1] == lead[1])
            complete = ties == 1 and lead[1] > last["write_in"] and (
                last["round"] == "stichwahl" or 2 * lead[1] > last["D"])
            assert cyc[0]["round"] == "hauptwahl", (ags, cyc[0]["date"], "runoff without its first round")
            if not complete:
                report.append((ags, last["date"], last["round"], "no decisive round: cycle_complete FALSE"))
            cycle_start = cyc[0]["date"]
            first_ids = {}
            for r in cyc:
                order = sorted(range(len(r["named"])), key=lambda i: -r["named"][i][1])
                rank = {i: k + 1 for k, i in enumerate(order)}
                decisive = r is last
                for i, (lab, v) in enumerate(r["named"]):
                    if r is cyc[0]:
                        pid = f"{ags}_{cycle_start}_{i + 1}"
                        first_ids[lab] = pid
                    else:
                        # a label that differs between rounds would split the elected
                        # person into two rows (the Brandenburg defect): stop for a pin
                        assert lab in first_ids, (ags, r["date"], "runoff candidate not in the first round by name")
                        pid = first_ids[lab]
                    elected = complete and lab == lead[0]
                    last_n, first_n = split_label(lab)
                    rows.append({
                        "ags": ags, "election_date": r["date"], "round": r["round"],
                        "ags_name": names[ags], "state": "08", "eligible_voters": r["A"],
                        "number_voters": r["B"], "valid_votes": r["D"], "invalid_votes": r["C"],
                        "ballot_position": i + 1, "candidate_name": lab,
                        "candidate_last_name": last_n, "candidate_first_name": first_n,
                        "candidate_party": "", "candidate_votes": v, "is_aggregate": "FALSE",
                        "is_no": "FALSE", "candidate_voteshare": v / r["D"],
                        "election_type": office[ags], "source_url": r["url"],
                        "name_was_public": "FALSE", "candidate_rank": rank[i],
                        "n_candidates": len(r["named"]),
                        "is_winner": "TRUE" if (decisive and complete and lab == lead[0]) else "FALSE",
                        "winner_evidence": "votes", "cycle_start": cycle_start, "pair_id": pid,
                        "flag_superseded": "FALSE", "flag_decisive_round_missing": "FALSE",
                        "cycle_winner": "TRUE" if elected else "FALSE",
                        "name_withheld": "FALSE" if elected else "TRUE",
                        "election_year": r["date"][:4], "state_name": "Baden-Württemberg",
                        "turnout": round(r["B"] / r["A"], 6), "source": "komm.one_2026",
                        "cycle_complete": "TRUE" if complete else "FALSE",
                        "result_status": r["status"]})
    # every complete cycle seats exactly one person
    seats = defaultdict(int)
    for r in rows:
        if r["is_winner"] == "TRUE":
            seats[(r["ags"], r["cycle_start"])] += 1
    for k in {(r["ags"], r["cycle_start"]) for r in rows if r["cycle_complete"] == "TRUE"}:
        assert seats[k] == 1, (k, "winners", seats[k])
    restricted = [{k: r[k] for k in ["ags", "election_date", "round", "ballot_position", "candidate_name",
                                     "candidate_last_name", "candidate_first_name"]}
                  for r in rows if r["name_withheld"] == "TRUE"]
    for r in rows:
        if r["name_withheld"] == "TRUE":
            r["candidate_name"] = r["candidate_last_name"] = r["candidate_first_name"] = ""
    with open(OUT, "w", encoding="utf-8", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=FIELDS)
        w.writeheader()
        w.writerows(rows)
    with open(OUT_NAMES, "w", encoding="utf-8", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=["ags", "election_date", "round", "ballot_position",
                                           "candidate_name", "candidate_last_name", "candidate_first_name"])
        w.writeheader()
        w.writerows(restricted)
    with open(MANIFEST, "w", encoding="utf-8", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=["ags", "election_date", "file", "url", "sha256"])
        w.writeheader()
        w.writerows(manifest)
    cyc = {(r["ags"], r["cycle_start"]) for r in rows}
    comp = {(r["ags"], r["cycle_start"]) for r in rows if r["cycle_complete"] == "TRUE"}
    nr = {(r["ags"], r["election_date"]) for r in rows}
    print(f"{len(pages)} pages listed; {len(nr)} rounds accepted; {len(cyc)} cycles, {len(comp)} complete; "
          f"{len(rows)} candidate rows, {len(restricted)} names withheld -> {OUT.relative_to(ROOT)}")
    for a, d, rnd, msg in report:
        print(f"  {a} {d} {rnd}: {msg}")


if __name__ == "__main__":
    sys.exit(main())
