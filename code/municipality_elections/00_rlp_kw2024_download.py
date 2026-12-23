#!/usr/bin/env python3
"""Mirror the results app of the Landeswahlleiter Rheinland-Pfalz for the
Kommunalwahlen of 9 June 2024 (https://rlp-kw24.wahlen.23degrees.eu/).

The app is a static Angular site on a CDN. Its data are plain JSON files:
  /assets/wahlart.json, /assets/wahlstatus.json, /assets/parties.json
  /assets/wahlen-vec-tree.json   geography tree; each node lists its elections
                                 as (electionType, rootGeoId)
  /assets/json/wahlen/<electionType>/<rootGeoId>.json   one file per election
For a council election of a Landkreis the file holds the results of every
Gemeinde, Verbandsgemeinde and verbandsfreie Gemeinde below it as well.

Usage:  python3 -I 00_rlp_kw2024_download.py <new_output_dir>
The output directory must not exist yet (raw folders are never overwritten).
Writes the JSON files under the same relative paths plus _manifest.csv
(url, path, bytes, sha256, http status, retrieved_utc).

The files name candidates (Ortsbuergermeister) and some list labels name a
person, so the mirror is gitignored; only README.md and _manifest.csv are
tracked. See data/municipal_elections/raw/rlp/kw2024_23degrees/README.md.
"""
import csv
import hashlib
import json
import os
import sys
import time
import urllib.error
import urllib.request
from datetime import datetime, timezone

BASE = "https://rlp-kw24.wahlen.23degrees.eu"
META = ["assets/wahlart.json", "assets/wahlstatus.json", "assets/parties.json",
        "assets/wahlen-vec-tree.json"]
UA = "Mozilla/5.0 (academic research; election statistics)"
PAUSE = 0.15          # seconds between requests (static CDN files)
MAX_TRIES = 6


def fetch(url):
    """GET with backoff on errors, 429 and 5xx. Returns (status, bytes)."""
    wait = 5.0
    for attempt in range(1, MAX_TRIES + 1):
        req = urllib.request.Request(url, headers={"User-Agent": UA})
        try:
            with urllib.request.urlopen(req, timeout=60) as r:
                return r.status, r.read()
        except urllib.error.HTTPError as e:
            if e.code == 404:
                return 404, b""
            if e.code not in (429, 500, 502, 503, 504) or attempt == MAX_TRIES:
                raise
            retry_after = e.headers.get("Retry-After")
            delay = float(retry_after) if retry_after and retry_after.isdigit() else wait
        except (urllib.error.URLError, TimeoutError, ConnectionError):
            if attempt == MAX_TRIES:
                raise
            delay = wait
        print(f"  backoff {delay:.0f}s ({url})", flush=True)
        time.sleep(delay)
        wait = min(wait * 2, 300)
    raise RuntimeError(url)


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    out = sys.argv[1]
    if os.path.exists(out):
        sys.exit(f"{out} exists; raw folders are never overwritten. Choose a new folder.")
    os.makedirs(out)
    rows = []

    def save(rel):
        url = f"{BASE}/{rel}"
        status, body = fetch(url)
        path = os.path.join(out, rel)
        if status == 200:
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "wb") as f:
                f.write(body)
        rows.append({
            "url": url, "path": rel, "http_status": status, "bytes": len(body),
            "sha256": hashlib.sha256(body).hexdigest() if status == 200 else "",
            "retrieved_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        })
        time.sleep(PAUSE)
        return body if status == 200 else None

    for rel in META:
        save(rel)
    tree = json.loads(open(os.path.join(out, "assets/wahlen-vec-tree.json"), "rb").read())
    pairs = sorted({(e["id"], e["rootGeoId"]) for node in tree for e in node["electionTypes"]})
    print(f"{len(pairs)} election files", flush=True)
    for i, (etype, root) in enumerate(pairs, 1):
        save(f"assets/json/wahlen/{etype}/{root}.json")
        if i % 250 == 0:
            print(f"  {i}/{len(pairs)}", flush=True)

    with open(os.path.join(out, "_manifest.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)
    bad = [r for r in rows if r["http_status"] != 200]
    print(f"done: {len(rows)} requests, {len(bad)} not 200", flush=True)
    for r in bad:
        print("  ", r["http_status"], r["path"])


if __name__ == "__main__":
    main()
