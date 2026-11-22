"""Bayern + NRW council sizes from GENESIS flat files (contributed) and GERDA's own raw files."""
import csv, glob, os, re
from collections import defaultdict
import pandas as pd
import sys; sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from common import CONTRIB, REPO, write_rows, pad_ags

RAW = os.path.join(REPO, "data/municipal_elections/raw")


def num(x):
    x = str(x).strip()
    if x in ("", "-", ".", "x", "X", "...", "…"):
        return None
    return int(float(x.replace(",", ".")))


def genesis_rows(path, enc, level="GEMEIN", value_var=None):
    """Yield dicts of a GENESIS flat-file CSV."""
    with open(path, encoding=enc, newline="") as fh:
        rd = csv.DictReader(fh, delimiter=";")
        for r in rd:
            if r["1_variable_code"] != level:
                continue
            if value_var and r["value_variable_code"] != value_var:
                continue
            yield r


def by_contrib():
    p = os.path.join(CONTRIB, "Bayern/14431-005r_alle_stichtage.csv")
    tot, lists, names = {}, defaultdict(int), {}
    nlist = defaultdict(int)
    for r in genesis_rows(p, "utf-8", value_var="SITZE"):
        key = (pad_ags(r["1_variable_attribute_code"]), r["time"])
        names[key] = r["1_variable_attribute_label"]
        v = num(r["value"])
        if r["2_variable_attribute_code"] == "":
            if key in tot and tot[key] != v:
                raise ValueError(f"two totals for {key}")
            tot[key] = v
        else:
            if v is not None:
                lists[key] += v
                nlist[key] += 1
    rows = []
    for key, v in tot.items():
        ags, date = key
        rows.append(dict(state="09", ags=ags, ags_name=names[key], election_year=int(date[:4]),
                         election_date=date, seats_total=v, seats_statutory="",
                         seats_list_sum=lists.get(key, 0) if nlist.get(key) else "",
                         majority_vote="", source_kind="contributed",
                         source_file="Bayern/14431-005r_alle_stichtage.csv",
                         source_locator="GENESIS-Online Bayern 14431-005r, GEMEIN, Insgesamt",
                         note=""))
    return rows


def by_gerda_2026():
    tot, names = {}, {}
    for p in sorted(glob.glob(os.path.join(RAW, "bayern/genesis_2026/by2026_gemeinderat_sitze_batch*.csv"))):
        for r in genesis_rows(p, "cp1252"):
            if r["2_variable_attribute_code"] != "":
                continue
            key = pad_ags(r["1_variable_attribute_code"])
            v = num(r["value"])
            if key in tot and tot[key] != v:
                raise ValueError(f"batch totals disagree {key}")
            tot[key] = v
            names[key] = r["1_variable_attribute_label"]
    return [dict(state="09", ags=a, ags_name=names[a], election_year=2026, election_date="2026-03-08",
                 seats_total=v, seats_statutory="", seats_list_sum="", majority_vote="",
                 source_kind="gerda_raw",
                 source_file="data/municipal_elections/raw/bayern/genesis_2026/by2026_gemeinderat_sitze_batch*.csv",
                 source_locator="GENESIS 14431-005r, GEMEIN, Insgesamt", note="")
            for a, v in tot.items()]


def nw_contrib():
    p = os.path.join(CONTRIB, "NRW/14431-02i_nrw.csv")
    tot, lists, nlist, names = {}, defaultdict(int), defaultdict(int), {}
    for r in genesis_rows(p, "utf-8", value_var="WAHL25"):
        key = (pad_ags(r["1_variable_attribute_code"]), r["time"])
        names[key] = r["1_variable_attribute_label"]
        v = num(r["value"])
        if r["2_variable_attribute_code"] == "":
            if key in tot and tot[key] != v:
                raise ValueError(f"two totals for {key}")
            tot[key] = v
        elif v is not None:
            lists[key] += v
            nlist[key] += 1
    rows = []
    for key, v in tot.items():
        ags, date = key
        rows.append(dict(state="05", ags=ags, ags_name=names[key], election_year=int(date[:4]),
                         election_date=date, seats_total=v, seats_statutory="",
                         seats_list_sum=lists[key] if nlist.get(key) else "",
                         majority_vote="0", source_kind="contributed",
                         source_file="NRW/14431-02i_nrw.csv",
                         source_locator="Landesdatenbank NRW 14431-02i, GEMEIN, Gewählte Vertreter, Insgesamt",
                         note=""))
    return rows


NW_DATES = {1994: "1994-10-16", 1999: "1999-09-12", 2004: "2004-09-26", 2009: "2009-08-30",
            2014: "2014-05-25", 2020: "2020-09-13", 2025: "2025-09-14"}


def nw_gerda():
    rows = []
    for y in (1994, 1999, 2004, 2009, 2014, 2020):
        f = f"data/municipal_elections/raw/nrw/nrw_{y}_sitze.xlsx"
        df = pd.read_excel(os.path.join(REPO, f), dtype=str)
        assert df.columns[0] == "Bezirksnummer" and df.columns[2] == "Zusammen", (y, df.columns[:3])
        for _, r in df.iterrows():
            code = str(r["Bezirksnummer"]).strip()
            if not code.isdigit():
                continue
            ags = "05" + code[-6:] if len(code) in (6, 7) else pad_ags(code)
            v = num(r["Zusammen"])
            rows.append(dict(state="05", ags=ags, ags_name=r["Bezirksname"], election_year=y,
                             election_date=NW_DATES[y], seats_total=v, seats_statutory="",
                             seats_list_sum="", majority_vote="0", source_kind="gerda_raw",
                             source_file=f, source_locator="column Zusammen", note=""))
    f = "data/municipal_elections/raw/nrw/nrw_2025_sitze.csv"
    with open(os.path.join(REPO, f), encoding="utf-8") as fh:
        lines = fh.read().splitlines()
    for l in lines[5:]:
        parts = l.split(";")
        if not parts or not parts[0].strip().isdigit():
            continue
        code = parts[0].strip()
        ags = "05" + code[-6:]
        rows.append(dict(state="05", ags=ags, ags_name=parts[1], election_year=2025,
                         election_date=NW_DATES[2025], seats_total=num(parts[2]), seats_statutory="",
                         seats_list_sum="", majority_vote="0", source_kind="gerda_raw",
                         source_file=f, source_locator="column Insgesamt/Zusammen", note=""))
    return rows


if __name__ == "__main__":
    by = by_contrib() + by_gerda_2026()
    write_rows(by, "by")
    nw = nw_contrib() + nw_gerda()
    write_rows(nw, "nw")
