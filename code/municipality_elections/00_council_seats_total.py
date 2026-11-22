#!/usr/bin/env python3
"""Council size (seats_total) per Gemeinde-election, November 2026.

Builds data/municipal_elections/processed/council_seats_total.csv, which
01_municipal_unharm.R joins onto municipal_unharm (columns seats_total,
seats_total_source).

Inputs
- GERDA's own raw files (data/municipal_elections/raw/<land>/...).
- The contributed collection of statistical-office files received on
  2026-11-21 (data/municipal_elections/raw/contributed_council_seats_2026-11/,
  gitignored). Without it the script stops: the tracked processed CSV is then
  the copy to use.

Steps
1. Run the parsers in code/municipality_elections/council_seats/. Each writes
   one CSV per Land into a temporary work folder (common.OUT_DIR).
2. Contributed files that are byte-identical to a GERDA raw file count as that
   GERDA file (checked by SHA-1 here).
3. Every row gets a source_id from metadata/council_seats_sources.csv
   (file_pattern); a row must match exactly one pattern.
4. Rows are left out where the value is not one council: RP codes that cover
   several Gemeinden of the election year (the StaLA back-casts onto 2025
   boundaries), RP 1984/1989 (an older size scale, definition unchecked), and
   sources marked used = no.
5. One value per Gemeinde-election: GERDA's own raw file first, then the
   contributed files. Every key where two sources disagree is written to
   council_seats_total_disagreements.csv. The key is (ags, election_year)
   outside Sachsen-Anhalt and (ags, election_year, election_date) in it,
   where a code can hold two council elections in one year (34 codes voted
   on 07.06.2009 and again, enlarged, later in 2009). election_date is
   therefore filled for Sachsen-Anhalt rows only; 01_municipal_unharm.R
   joins on the same key.

Run: python3 code/municipality_elections/00_council_seats_total.py
"""
import glob
import hashlib
import os
import re
import subprocess
import sys

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
PKG = os.path.join(HERE, "council_seats")
sys.path.insert(0, PKG)
from common import CONTRIB, REPO, OUT_DIR  # noqa: E402

PARSERS = ["parse_by_nw.py", "parse_east.py", "parse_ni.py", "parse_sn_sl.py", "parse_he_rp_bw.py",
           "parse_gerda_extra.py"]
STATES = ["sh", "ni", "nw", "he", "rp", "bw", "by", "sl", "bb", "mv", "sn", "st", "th", "gerda_extra"]
PROC = os.path.join(REPO, "data", "municipal_elections", "processed")
META = os.path.join(REPO, "data", "municipal_elections", "metadata", "council_seats_sources.csv")

# Contributed files that GERDA already holds byte for byte.
IDENTICAL = {
    "Brandenburg/DL_BB_GV2008.xlsx": "data/municipal_elections/raw/brandenburg/Originals/brandenburg_2008.xlsx",
    "Brandenburg/DL_BB_GV2014.xlsx": "data/municipal_elections/raw/brandenburg/Originals/brandenburg_2014.xlsx",
    "Brandenburg/DL_BB_GV2019.xlsx": "data/municipal_elections/raw/brandenburg/Originals/brandenburg_2019.xlsx",
    "Brandenburg/DL_BB_GVW2024.xlsx": "data/municipal_elections/raw/brandenburg/Originals/brandenburg_2024.xlsx",
    "MV/MV Mandate 2014.xlsx":
        "data/municipal_elections/raw/mecklenburg_vorpommern/original/mecklenburg_vorpommern_kommunalwahlen_2014.xlsx",
    # Downloaded from the Landeswahlleitung on 2026-12-01 for the Sachsen-Anhalt
    # council fix (GERDA's votes of 07.06.2009 come from gw09dat1).
    "Sachsen-Anhalt/gw09dat1(1).csv":
        "data/municipal_elections/raw/sachsen_anhalt/landeswahlleitung_gemeinderat/gw09dat1.csv",
    "Sachsen-Anhalt/gw10dat1.csv":
        "data/municipal_elections/raw/sachsen_anhalt/landeswahlleitung_gemeinderat/gw10dat1.csv",
    "Sachsen-Anhalt/gw14dat1.csv":
        "data/municipal_elections/raw/sachsen_anhalt/landeswahlleitung_gemeinderat/gw14dat1.csv",
}

# Key of one Gemeinde-election (see step 5 of the docstring).
KEY = ["ags", "election_year", "date_key"]


def sha1(path):
    h = hashlib.sha1()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def run_parsers():
    os.makedirs(OUT_DIR, exist_ok=True)
    for st in STATES:
        p = os.path.join(OUT_DIR, f"{st}.csv")
        if os.path.exists(p):
            os.remove(p)
    for p in PARSERS:
        print(f"--- {p}", flush=True)
        subprocess.run([sys.executable, os.path.join(PKG, p)], check=True, cwd=REPO)


def load():
    frames = []
    for st in STATES:
        p = os.path.join(OUT_DIR, f"{st}.csv")
        if not os.path.exists(p):
            sys.exit(f"parser output missing: {p}")
        frames.append(pd.read_csv(p, dtype=str, keep_default_na=False))
    d = pd.concat(frames, ignore_index=True)
    d["election_year"] = d["election_year"].astype(int)
    d["seats_total"] = pd.to_numeric(d["seats_total"].replace("", None))
    assert d.ags.str.fullmatch(r"\d{8}").all(), d.loc[~d.ags.str.fullmatch(r"\d{8}"), "ags"].unique()[:10]
    assert (d.ags.str[:2] == d.state).all()
    st = d.state == "15"
    assert d.loc[st, "election_date"].str.fullmatch(r"\d{4}-\d{2}-\d{2}").all(), "Sachsen-Anhalt row without date"
    assert (d.loc[st, "election_date"].str[:4].astype(int) == d.loc[st, "election_year"]).all()
    d["date_key"] = d.election_date.where(st, "")
    return d


def relabel_identical(d):
    for c, g in IDENTICAL.items():
        a, b = os.path.join(CONTRIB, c), os.path.join(REPO, g)
        if sha1(a) != sha1(b):
            sys.exit(f"{c} is no longer byte-identical to {g}")
        m = (d.source_kind == "contributed") & (d.source_file == c)
        d.loc[m, "source_kind"] = "gerda_raw"
        d.loc[m, "note"] = (d.loc[m, "note"] + "; also in the contributed collection").str.lstrip("; ")
        d.loc[m, "source_file"] = g
    return d


def add_source_id(d, meta):
    pats = [(r.source_id, re.compile(r.file_pattern)) for r in meta.itertuples()]
    ids = []
    for f in d.source_file:
        hit = [sid for sid, rx in pats if rx.search(f)]
        if len(hit) != 1:
            sys.exit(f"source file matches {len(hit)} patterns: {f} {hit}")
        ids.append(hit[0])
    d["source_id"] = ids
    kind = dict(zip(meta.source_id, meta.origin))
    bad = d[d.source_id.map(kind) != d.source_kind]
    if len(bad):
        sys.exit(f"origin in metadata does not match source_kind: {bad[['source_id', 'source_kind']].drop_duplicates()}")
    return d


def remap_keys(d):
    # NRW 2009: the Landesdatenbank keys Kreis Aachen under its pre-reform code
    # 05354 (the StädteRegion 05334 began on 21.10.2009); GERDA uses 05334.
    m = (d.state == "05") & (d.election_year == 2009) & d.ags.str.startswith("05354")
    d.loc[m, "ags"] = "05334" + d.loc[m, "ags"].str[5:]
    # Aachen: GERDA keys the city as 05334002 from 2014 on.
    m = (d.ags == "05313000") & (d.election_year >= 2014)
    d.loc[m, "ags"] = "05334002"
    return d


def exclusions(d, meta):
    used = dict(zip(meta.source_id, meta.used))
    d["excluded"] = ""
    d.loc[d.seats_total.isna(), "excluded"] = "no total in source"
    d.loc[(d.state == "07") & d.note.str.contains("BACK-CAST SUM", regex=False),
          "excluded"] = "RP code covers several Gemeinden of the election year"
    d.loc[(d.state == "07") & (d.election_year < 1994), "excluded"] = "RP before 1994: older size scale"
    d.loc[d.source_id.map(used) == "no", "excluded"] = "source not used"
    # Sachsen-Anhalt: two council elections under one code in one year (the
    # old Gemeinde on 07.06.2009, the merged Einheitsgemeinde later) are two
    # keys, since the key includes the date there (step 5). Until December
    # 2026 GERDA held only the later one, and a data-file row of the same code
    # and year but another date was left out here.
    # Rogätz 2019: the Nachwahl of 10.11.2019 filled 5 of the 14 seats.
    d.loc[(d.source_id == "st_lwl_datenfiles") & (d.note == "Nachwahl"), "excluded"] = \
        "Nachwahl for part of the council"
    return d


def main():
    if not os.path.isdir(CONTRIB):
        sys.exit("Contributed folder missing: " + CONTRIB +
                 "\nThe tracked data/municipal_elections/processed/council_seats_total.csv is the copy to use.")
    meta = pd.read_csv(META, dtype=str, keep_default_na=False)
    assert meta.source_id.is_unique
    run_parsers()
    d = load()
    d = relabel_identical(d)
    d = add_source_id(d, meta)
    d = remap_keys(d)
    d = exclusions(d, meta)

    c = d[d.excluded == ""].copy()
    c["seats_total"] = c["seats_total"].astype(int)
    # One source must not give two totals for one Gemeinde-election (it would
    # mean two elections or a duplicate row; resolve it in exclusions()).
    dup = c.groupby(KEY + ["source_id"]).seats_total.nunique()
    if (dup > 1).any():
        sys.exit("one source gives two totals for one Gemeinde-election:\n" + dup[dup > 1].to_string())
    # Only sources marked used = yes supply values; validation sources are
    # compared (n_values, disagreements) but never published.
    c["role"] = c.source_id.map(dict(zip(meta.source_id, meta.used)))
    assert c.role.isin(["yes", "validation"]).all()
    c["kind_rank"] = (c.source_kind != "gerda_raw").astype(int)
    # Sachsen-Anhalt: where the StaLA workbook and GERDA's Landeswahlleitung
    # files both give a value, the workbook is used, as before December 2026
    # (GERDA's votes of those elections come from it); the files fill the 687
    # Gemeinden of 07.06.2009 the workbook lacks.
    c["src_rank"] = (c.source_id == "st_lwl_gemeinderat_raw").astype(int)
    c = c.sort_values(KEY + ["kind_rank", "src_rank", "source_id", "source_file"])
    stats = c.groupby(KEY).agg(
        n_sources=("source_id", "nunique"), n_values=("seats_total", "nunique")).reset_index()
    best = c[c.role == "yes"].groupby(KEY, as_index=False).first()
    best = best.merge(stats, on=KEY)
    best["sources_agree"] = best.n_values == 1

    dis_keys = best.loc[~best.sources_agree, KEY]
    dis = c.merge(dis_keys, on=KEY)
    dis = dis.merge(best[KEY + ["seats_total", "source_id"]].rename(
        columns={"seats_total": "seats_total_used", "source_id": "source_used"}), on=KEY)
    dis = dis[["state", "ags", "ags_name", "election_year", "election_date", "source_id", "source_kind",
               "source_file", "source_locator", "seats_total", "seats_list_sum", "seats_total_used",
               "source_used", "note"]].sort_values(["state", "ags", "election_year", "election_date",
                                                    "source_id"])

    # election_date: the key's date, filled for Sachsen-Anhalt only (step 5).
    out = best[["ags", "election_year", "date_key", "state", "ags_name", "seats_total", "source_id",
                "n_sources", "sources_agree"]].rename(
        columns={"source_id": "seats_total_source", "date_key": "election_date"})
    out = out.sort_values(["state", "election_year", "ags", "election_date"])
    out.to_csv(os.path.join(PROC, "council_seats_total.csv"), index=False)
    srcs = d.drop(columns=[]).sort_values(["state", "election_year", "ags", "source_id"])
    srcs[["state", "ags", "ags_name", "election_year", "election_date", "seats_total", "seats_statutory",
          "seats_list_sum", "majority_vote", "source_id", "source_kind", "source_file", "source_locator",
          "excluded", "note"]].to_csv(os.path.join(PROC, "council_seats_total_sources.csv"), index=False)
    dis.to_csv(os.path.join(PROC, "council_seats_total_disagreements.csv"), index=False)

    print(f"\nsource rows: {len(d)}, used: {len(c)}, keys: {len(out)}, "
          f"keys with disagreeing sources: {(~out.sources_agree).sum()}")
    print(out.groupby("seats_total_source").size().to_string())
    print("excluded:", d.excluded.replace("", "kept").value_counts().to_dict())


if __name__ == "__main__":
    main()
