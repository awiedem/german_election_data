#!/usr/bin/env python3
"""Niedersachsen 2026: Landrat/OB runoffs of 27.09.2026 and Gifhorn's
Landratswahl of 26.10.2025, from the Kreis and city result portals.

The LSN publishes the Hauptwahl of 13.09.2026 (KW2026/reports/DW/DW_Einzel.pdf,
read by 01/01b) but no runoff file. The runoffs come from the portals the
Kreise and kreisfreie Städte run themselves:
  - votemanager (votemanager.kdo.de and four self-hosted copies): JSON under
    <base>/daten/api/termin.json -> wahl_<id>/ergebnis_<gebiet>_<stimmentyp>.json
  - Landkreis Uelzen: an HTML page (wahlen.landkreis-uelzen.de/lrwsw2026/)
  - Region Hannover: no counts anywhere; the amtliches Wahlergebnis (Wahlbericht
    Band 2) prints only the shares and the turnout, pinned in the manifest.

Input : data/mayoral_elections/metadata/ni_2026_votemanager_pages.csv
Output: data/mayoral_elections/raw/niedersachsen/votemanager_2026/
          cache/                      responses as served (never overwritten)
          ni_2026_portal_manifest.csv URL, file, SHA-256, retrieval time
          ni_2026_portal_parsed.csv   one row per candidate and round

Usage: python3 -P code/mayoral_elections/00_ni_2026_runoffs.py [--offline]
Stops on any round whose candidate votes do not add up to its valid votes,
whose voters differ from valid + invalid, or whose reporting is incomplete.
"""
import csv
import hashlib
import html
import json
import os
import re
import sys
import time
import urllib.error
import urllib.request
from datetime import datetime, timezone

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
PAGES = os.path.join(ROOT, "data/mayoral_elections/metadata/ni_2026_votemanager_pages.csv")
OUT = os.path.join(ROOT, "data/mayoral_elections/raw/niedersachsen/votemanager_2026")
CACHE = os.path.join(OUT, "cache")
UA = "Mozilla/5.0 (research data collection)"
OFFLINE = "--offline" in sys.argv

# Region Hannover runoff: amtliches Wahlergebnis, Wahlbericht Kommunalwahl 2026
# Band 2, text p. "Stichwahl am 27. September 2026" (shares and turnout only).
RH_SHARES = {"SPD": 0.694, "CDU": 0.306}
RH_TURNOUT = 0.421

manifest = []


def fetch(url, fname, binary=False):
    """Cached GET with back-off on errors, 429 and 503; never overwrites."""
    path = os.path.join(CACHE, fname)
    if os.path.exists(path):
        with open(path, "rb") as fh:
            data = fh.read()
    else:
        if OFFLINE:
            sys.exit(f"offline and not cached: {fname}")
        data, wait = None, 2.0
        for attempt in range(5):
            try:
                req = urllib.request.Request(url, headers={"User-Agent": UA})
                with urllib.request.urlopen(req, timeout=40) as r:
                    data = r.read()
                break
            except urllib.error.HTTPError as e:
                if e.code in (429, 503) or e.code >= 500:
                    time.sleep(wait)
                    wait *= 2
                    continue
                sys.exit(f"HTTP {e.code} for {url}")
            except Exception:
                time.sleep(wait)
                wait *= 2
        if data is None:
            # Some Kreis hosts send a certificate chain Python's store cannot
            # complete (Heidekreis); curl uses the system keychain.
            import subprocess
            r = subprocess.run(["curl", "-sfL", "--max-time", "60", "-A", UA, url],
                               capture_output=True)
            if r.returncode != 0 or not r.stdout:
                sys.exit(f"failed after retries: {url}")
            data = r.stdout
        with open(path, "wb") as fh:
            fh.write(data)
        time.sleep(1.0)
    manifest.append({
        "file": "cache/" + fname, "url": url,
        "sha256": hashlib.sha256(data).hexdigest(), "bytes": len(data),
        "retrieved": datetime.fromtimestamp(os.path.getmtime(path), timezone.utc)
                     .strftime("%Y-%m-%dT%H:%M:%SZ"),
    })
    return data


def g_int(s):
    s = str(s or "").strip().replace(".", "").replace(" ", "")
    return int(s) if re.fullmatch(r"\d+", s) else None


def vm_round(p):
    base, wid = p["base_url"].rstrip("/"), int(p["wahl_id"])
    stem = f"{p['ags']}_{p['election_date']}_{p['round']}"
    termin = json.loads(fetch(f"{base}/daten/api/termin.json", stem + "_termin.json"))
    ent = [w for w in termin["wahleintraege"] if w["wahl"]["id"] == wid]
    if len(ent) != 1:
        sys.exit(f"{stem}: wahl_id {wid} not unique in termin.json")
    ent = ent[0]
    title = ent["wahl"]["titel"]
    gid, st = ent["gebiet_link"]["id"], ent["stimmentyp"]["id"]
    res = json.loads(fetch(f"{base}/daten/api/wahl_{wid}/ergebnis_{gid}_{st}.json",
                           stem + "_ergebnis.json"))
    k = res["Komponente"]
    info = {}
    for z in k["info"]["tabelle"]["zeilen"]:
        lbl, val = z["label"]["labelKurz"].lower(), g_int(z.get("zahl"))
        if "wahlberechtigt" in lbl:
            info["eligible_voters"] = val
        elif lbl.startswith("wähler"):
            info["number_voters"] = val
        elif "ungültig" in lbl:
            info["invalid_votes"] = val
        elif "gültig" in lbl:
            info["valid_votes"] = val
    hinweis = " | ".join(k["info"].get("hinweis") or [])
    m = re.search(r"(\d+) von (\d+)", hinweis)
    if not m or m.group(1) != m.group(2):
        sys.exit(f"{stem}: reporting incomplete ({hinweis!r})")
    longs = {b["bezeichnung"]: b.get("bezeichnungAusfuehrlich", "")
             for b in (k.get("grafik") or {}).get("balken", [])}
    elected = "; ".join(i["label"] for i in (k.get("gewaehlte_kandidaten") or {}).get("items", []))
    cands = []
    for z in k["tabelle"]["zeilen"]:
        short = z["label"]["labelKurz"].strip()
        cands.append({"label_short": short, "label_long": longs.get(short, ""),
                      "candidate_votes": g_int(z.get("zahl")),
                      "candidate_voteshare": None})
    if expect_round(title) != p["round"]:
        sys.exit(f"{stem}: title {title!r} does not match round {p['round']}")
    return title, info, cands, hinweis, res.get("zeitstempel", ""), elected


def expect_round(title):
    return "stichwahl" if re.search(r"stichwahl", title, re.I) else "hauptwahl"


def ok_html_round(p):
    stem = f"{p['ags']}_{p['election_date']}_{p['round']}"
    t = fetch(p["base_url"], stem + ".html").decode("utf-8")
    body = re.sub(r"(?s)<script.*?</script>|<style.*?</style>", "", t)
    txt = html.unescape(re.sub(r"<[^>]+>", "\n", body))
    toks = [x.strip() for x in txt.split("\n") if x.strip()]
    i = toks.index("Anteil")
    j = toks.index("Wahlberechtigte")
    cands = []
    for a in range(i + 1, j, 4):
        party, name, votes, share = toks[a:a + 4]
        cands.append({"label_short": f"{name.split(',')[0]}, {party}",
                      "label_long": f"{name}, {party}",
                      "candidate_votes": g_int(votes), "candidate_voteshare": None})
    info = {"eligible_voters": g_int(toks[j + 1])}
    for lbl, key in (("Wähler", "number_voters"), ("Ungültige Stimmen", "invalid_votes"),
                     ("Gültige Stimmen", "valid_votes")):
        info[key] = g_int(toks[toks.index(lbl) + 1])
    if "Endergebnis" not in t:
        sys.exit(f"{stem}: page not labelled Endergebnis")
    # "vorläufiges Endergebnis" is kept, but marked as such (decision 2 of the
    # overnight hand-over: preliminary results with every district counted).
    status = ("vorläufiges Endergebnis" if re.search(r"vorl(ä|&auml;|a)ufig", t, re.I)
              else "Endergebnis")
    title = re.search(r"<title>(.*?)</title>", t).group(1)
    return title, info, cands, status, "", ""


def share_only_round(p):
    stem = f"{p['ags']}_{p['election_date']}_{p['round']}"
    path = os.path.join(CACHE, stem + ".pdf")
    if os.path.exists(path) or not OFFLINE:
        data = fetch(p["base_url"], stem + ".pdf")
        # The pinned shares must still be in the report's text.
        try:
            import pdfplumber
            with pdfplumber.open(path) as pdf:
                text = "\n".join((pg.extract_text() or "") for pg in pdf.pages[:12])
            text = re.sub(r"\s+", " ", text)
            for pat in (r"mit 69,4 Prozent der Stimmen", r"30,6 Prozent der Stimmen",
                        r"noch 42,1 Prozent der Wahlberechtigten"):
                if not re.search(pat, text):
                    sys.exit(f"{stem}: pinned value not found in report: {pat}")
            # Each pinned share must follow its own party: the party named last
            # in the 160 characters before the share.
            for party, share in RH_SHARES.items():
                pct = f"{share * 100:.1f}".replace(".", ",") + " Prozent der Stimmen"
                m = re.search(re.escape(pct), text)
                ctx = text[max(0, m.start() - 160):m.start()] if m else ""
                last = max(("SPD", "CDU", "GRÜNE", "AfD", "FDP"), key=ctx.rfind)
                if not m or ctx.rfind(last) < 0 or last != party:
                    sys.exit(f"{stem}: share {pct} is not tied to {party} in the report")
        except ImportError:
            sys.exit("pdfplumber needed (run with python3 -P)")
    else:
        print(f"  note: {stem}.pdf is not cached (gitignored); the pinned shares "
              "are used without re-checking the report", file=sys.stderr)
    cands = [{"label_short": f", {party}", "label_long": "", "candidate_votes": None,
              "candidate_voteshare": share} for party, share in RH_SHARES.items()]
    info = {"turnout": RH_TURNOUT}
    return "Stichwahl Regionspräsident/in", info, cands, "amtliches Wahlergebnis (shares only)", "", ""


def main():
    os.makedirs(CACHE, exist_ok=True)
    with open(PAGES, encoding="utf-8") as fh:
        pages = list(csv.DictReader(fh))
    rows = []
    for p in pages:
        fn = {"votemanager": vm_round, "ok_html": ok_html_round,
              "share_only": share_only_round}[p["kind"]]
        title, info, cands, status, stamp, elected = fn(p)
        valid = info.get("valid_votes")
        if p["kind"] != "share_only":
            missing = [k for k in ("eligible_voters", "number_voters", "invalid_votes",
                                   "valid_votes") if info.get(k) is None]
            if missing:
                sys.exit(f"{p['ags']} {p['round']}: totals not read: {', '.join(missing)}")
        if valid is not None:
            s = sum(c["candidate_votes"] for c in cands)
            if s != valid:
                sys.exit(f"{p['ags']} {p['round']}: candidate votes {s} != valid {valid}")
            if info["number_voters"] != valid + info["invalid_votes"]:
                sys.exit(f"{p['ags']} {p['round']}: voters != valid + invalid")
        if p["round"] == "stichwahl" and len(cands) != 2:
            sys.exit(f"{p['ags']}: runoff with {len(cands)} candidates")
        for n, c in enumerate(cands, 1):
            rows.append({"ags": p["ags"], "unit_name": p["unit_name"], "office": p["office"],
                         "round": p["round"], "election_date": p["election_date"],
                         "source_kind": p["kind"], "source_title": title,
                         "source_status": status, "source_timestamp": stamp,
                         "source_elected": elected, "ballot_position": n,
                         **{k: info.get(k) for k in ("eligible_voters", "number_voters",
                                                     "invalid_votes", "valid_votes", "turnout")},
                         **c})
    cols = list(rows[0].keys())
    with open(os.path.join(OUT, "ni_2026_portal_parsed.csv"), "w", encoding="utf-8",
              newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=cols, lineterminator="\n")
        w.writeheader()
        w.writerows(rows)
    with open(os.path.join(OUT, "ni_2026_portal_manifest.csv"), "w", encoding="utf-8",
              newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=list(manifest[0].keys()), lineterminator="\n")
        w.writeheader()
        w.writerows(sorted(manifest, key=lambda r: r["file"]))
    print(f"{len(pages)} rounds, {len(rows)} candidate rows, {len(manifest)} files")


if __name__ == "__main__":
    main()
