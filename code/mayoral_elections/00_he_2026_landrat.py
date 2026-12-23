#!/usr/bin/env python3
"""Hessen 2026: Landratswahl Schwalm-Eder-Kreis (08.11.2026, Stichwahl
29.11.2026), from the Kreis's votemanager (ekom21, Kassel host).

Neither the HSL workbook (Stand 17.07.2026) nor its table of 09.10.2026 can
hold this election. The Kreis publishes it in the ekom21 votemanager:
  <base>/daten/api/termin.json -> wahl_<id>/ergebnis_<gebiet>_<stimmentyp>.json

Output: data/mayoral_elections/raw/hessen/votemanager_landrat_2026/
          cache/                          responses as served (never overwritten)
          he_2026_landrat_manifest.csv    URL, file, SHA-256, retrieval time
          he_2026_landrat_parsed.csv      one row per candidate and round

Usage: python3 -P code/mayoral_elections/00_he_2026_landrat.py [--offline]
Stops on any round whose candidate votes do not add up to its valid votes,
whose voters differ from valid + invalid, or whose reporting is incomplete.
"""
import csv
import hashlib
import json
import os
import re
import sys
import time
import urllib.error
import urllib.request
from datetime import datetime, timezone

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
OUT = os.path.join(ROOT, "data/mayoral_elections/raw/hessen/votemanager_landrat_2026")
CACHE = os.path.join(OUT, "cache")
UA = "Mozilla/5.0 (research data collection)"
OFFLINE = "--offline" in sys.argv
BASE = "https://votemanager-ks.ekom21cdn.de/2026-11-08/06634000"
ROUNDS = [  # (round, date, wahl id)
    ("hauptwahl", "2026-11-08", 563),
    ("stichwahl", "2026-11-29", 572),
]
AGS, UNIT = "06634000", "Schwalm-Eder-Kreis"

manifest = []


def fetch(url, fname):
    """Cached GET with back-off on errors, 429 and 503; never overwrites."""
    path = os.path.join(CACHE, fname)
    if os.path.exists(path):
        with open(path, "rb") as fh:
            data = fh.read()
    else:
        if OFFLINE:
            sys.exit(f"offline and not cached: {fname}")
        data, wait = None, 2.0
        for _ in range(5):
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
            # Python's certificate store cannot complete this host's chain;
            # curl uses the system keychain.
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


def main():
    os.makedirs(CACHE, exist_ok=True)
    termin = json.loads(fetch(f"{BASE}/daten/api/termin.json", "termin.json"))
    rows = []
    for rnd, date, wid in ROUNDS:
        ent = [w for w in termin["wahleintraege"] if w["wahl"]["id"] == wid]
        if len(ent) != 1:
            sys.exit(f"wahl {wid} not unique in termin.json")
        ent = ent[0]
        title = ent["wahl"]["titel"]
        if ("stichwahl" in title.lower()) != (rnd == "stichwahl") or "Landr" not in title:
            sys.exit(f"title {title!r} does not match {rnd}")
        gid, st = ent["gebiet_link"]["id"], ent["stimmentyp"]["id"]
        res = json.loads(fetch(f"{BASE}/daten/api/wahl_{wid}/ergebnis_{gid}_{st}.json",
                               f"{AGS}_{date}_{rnd}_ergebnis.json"))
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
            sys.exit(f"{rnd}: reporting incomplete ({hinweis!r})")
        longs = {b["bezeichnung"]: b.get("bezeichnungAusfuehrlich", "")
                 for b in (k.get("grafik") or {}).get("balken", [])}
        elected = "; ".join(i["label"] for i in (k.get("gewaehlte_kandidaten") or {}).get("items", []))
        cands = [{"label_short": z["label"]["labelKurz"].strip(),
                  "candidate_votes": g_int(z.get("zahl"))} for z in k["tabelle"]["zeilen"]]
        if None in info.values() or len(info) != 4:
            sys.exit(f"{rnd}: totals incomplete {info}")
        if sum(c["candidate_votes"] for c in cands) != info["valid_votes"]:
            sys.exit(f"{rnd}: candidate votes do not add up to valid votes")
        if info["number_voters"] != info["valid_votes"] + info["invalid_votes"]:
            sys.exit(f"{rnd}: voters != valid + invalid")
        if rnd == "stichwahl" and len(cands) != 2:
            sys.exit("runoff without exactly two candidates")
        for i, c in enumerate(cands, 1):
            rows.append({
                "ags": AGS, "unit_name": UNIT, "office": "Landrat", "round": rnd,
                "election_date": date, "source_title": title, "source_status": hinweis,
                "source_timestamp": res.get("zeitstempel", ""), "source_elected": elected,
                "ballot_position": i, **info,
                "turnout": round(info["number_voters"] / info["eligible_voters"], 6),
                "label_short": c["label_short"], "label_long": longs.get(c["label_short"], ""),
                "candidate_votes": c["candidate_votes"],
                "candidate_voteshare": round(c["candidate_votes"] / info["valid_votes"], 6),
            })
    with open(os.path.join(OUT, "he_2026_landrat_parsed.csv"), "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)
    with open(os.path.join(OUT, "he_2026_landrat_manifest.csv"), "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=["file", "url", "sha256", "bytes", "retrieved"])
        w.writeheader()
        w.writerows(manifest)
    print(f"{len(ROUNDS)} rounds, {len(rows)} candidate rows, {len(manifest)} files")


if __name__ == "__main__":
    main()
