"""Council sizes from GERDA raw files no contributed file covers:
Hessen 2026 (23degrees portal, column "Sitze insgesamt"),
Mecklenburg-Vorpommern 2024 (Statistischer Bericht, "Mandate" rows),
the kreisfreie Städte of Thüringen 2024 and Sachsen 2024, and the council
elections before 1990 transcribed from the printed volumes in December 2026
(Nordrhein-Westfalen 1969-1989, Baden-Württemberg 1975-1984, the four
kreisfreie Städte of Schleswig-Holstein 1974-1990)."""
import csv
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pandas as pd  # noqa: E402
from common import REPO, write_rows  # noqa: E402

HE26 = "data/municipal_elections/raw/Hessen_2026_portal/Wahlergebnisse_Gemeindewahl2026_Hessen.csv"
MV24 = "data/municipal_elections/raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2024.xlsx"


def row(state, ags, name, year, date, total, f, loc, lsum="", mv="", note=""):
    return dict(state=state, ags=ags, ags_name=name, election_year=year, election_date=date,
                seats_total=total, seats_statutory="", seats_list_sum=lsum, majority_vote=mv,
                source_kind="gerda_raw", source_file=f, source_locator=loc, note=note)


def he_2026():
    with open(os.path.join(REPO, HE26), encoding="utf-8-sig", newline="") as fh:
        rows = list(csv.reader(fh, delimiter=";"))
    h = rows[1]                       # line 1 = title, line 2 = header, data from line 3
    ti = h.index("Sitze insgesamt")
    sc = [j for j, c in enumerate(h) if c.endswith(" Sitze") and c != "Sitze insgesamt"]
    out = []
    for r in rows[2:]:
        if len(r) <= ti or not r[0].strip().isdigit():
            continue
        key = r[0].strip()[-6:]
        ags = "06" + ("435014" if key == "415000" else key)   # Hanau, see 01_municipal_unharm.R
        if r[3] == "Mehrheitswahl":
            assert r[ti].strip() == "", r[:4]
            continue
        tot = int(r[ti])
        ls = sum(int(r[j]) for j in sc if r[j].strip().isdigit())
        assert tot == ls, (r[:4], tot, ls)
        out.append(row("06", ags, r[1], 2026, "2026-03-15", tot, HE26, "column 'Sitze insgesamt'", lsum=ls, mv="0"))
    assert len(out) == 419, len(out)
    return out


def mv_2024():
    d = pd.read_excel(os.path.join(REPO, MV24), sheet_name="3. Ergebnisse nach Gemeinden", header=None, dtype=str)
    out, cur = [], None
    for _, r in d.iterrows():
        c0 = str(r[0]).strip()
        if re.fullmatch(r"130\d{5}", c0) and not c0.endswith("000"):
            cur = (c0, str(r[1]).strip())
        elif re.fullmatch(r"130\d{5}", c0):
            cur = None                      # Landkreis row
        if cur and str(r[2]).strip() == "2024" and str(r[3]).strip() == "Mandate":
            vals = [str(v).strip() for v in r[8:17]]
            seats = [int(v) for v in vals if v.isdigit()]
            assert all(v in ("-", "x") or v.isdigit() for v in vals), (cur, vals)
            out.append(row("13", cur[0], cur[1], 2024, "2024-06-09", sum(seats), MV24,
                           "sheet '3. Ergebnisse nach Gemeinden', sum of the 2024 Mandate row",
                           lsum=sum(seats), note="no total column: sum of the seats of all lists"))
            cur = None
    assert len(out) > 700, len(out)
    return out


TH24_CITIES = "data/municipal_elections/raw/thueringen/tls_gw2024_kreisfreie_staedte/TH_GW2024_Stadtrat_0{}.html"
TH24_NAMES = {"51": "Erfurt, Stadt", "52": "Gera, Stadt", "53": "Jena, Stadt", "54": "Suhl, Stadt",
              "55": "Weimar, Stadt"}


def th_2024_cities():
    """Stadtrat 2024 of the five kreisfreie Städte (TLS pages; read the same way as in 01)."""
    out = []
    for k, name in TH24_NAMES.items():
        f = TH24_CITIES.format(k)
        html = open(os.path.join(REPO, f), "rb").read().decode("windows-1252")
        assert "Stadtratswahl 2024 in Thüringen - endgültiges Ergebnis" in html, f
        cells = []
        for r in re.split(r"<tr[ >]", html)[1:]:
            parts = r.split("<td")[1:]
            cells.append([re.sub(r"\s+", " ", re.sub(r"<[^>]*>", "", re.sub(r"^[^>]*>", "", p))
                                 .replace("&nbsp;", " ")).strip() for p in parts])
        tot = [c for c in cells if len(c) >= 2 and c[0] == "Zu vergebene Sitze"]
        assert len(tot) == 1, (f, tot)
        total = int(re.sub(r"\D", "", tot[0][1]))
        lists = [c for c in cells if len(c) >= 5 and re.fullmatch(r"\d{1,2}", c[0])]
        ls = sum(int(re.sub(r"\D", "", c[3])) for c in lists if re.sub(r"\D", "", c[3]))
        assert lists and ls == total, (f, total, ls)
        out.append(row("16", "160" + k + "000", name, 2024, "2024-05-26", total, f,
                       "row 'Zu vergebene Sitze'", lsum=ls))
    return out


SN24 = "data/municipal_elections/raw/sachsen/statistik-sachsen_GR24_Sitze_SN_LK_KS_GE.xlsx"


def sn_2024():
    """Gemeinderäte of 9 June 2024, final results: SZ = seats filled (used; equals
    the sum of the list seats), SITZE = seats to be filled (seats_statutory). The
    preliminary 2004-2014 reports print almost only legal council sizes, so they
    seem to count seats that stayed empty; in 2024, 137 of 418 councils are smaller
    than their legal size."""
    d = pd.read_excel(os.path.join(REPO, SN24), sheet_name="GR24_EE_KS_GE", header=None, dtype=str)
    head = [re.sub(r"\s+", " ", str(v)) for v in d.iloc[1]]
    lists = [j for j, h in enumerate(head) if h.startswith("SZ_")]
    assert len(lists) == 17 and str(d.iloc[2, 8]).strip() == "SZ" and str(d.iloc[0, 7]).strip() == "SITZE", head
    out = []
    for _, r in d.iterrows():
        if not re.fullmatch(r"14\d{6}", str(r[5]).strip()):
            continue
        vals = [str(r[j]).strip() for j in lists]
        assert all(v == "x" or v.isdigit() for v in vals), (r[5], vals)
        ls, tot, legal = sum(int(v) for v in vals if v.isdigit()), int(r[8]), int(r[7])
        assert ls == tot and tot <= legal, (r[5], ls, tot, legal)
        x = row("14", str(r[5]).strip(), str(r[6]).strip(), 2024, "2024-06-09", tot, SN24,
                "sheet 'GR24_EE_KS_GE', column SZ", lsum=ls, mv="")
        x["seats_statutory"] = legal
        out.append(x)
    assert len(out) == 418 and sum(x["seats_total"] for x in out) == 6768, len(out)
    assert sum(x["seats_statutory"] for x in out) == 7016
    return out


HIST_NW = "data/municipal_elections/raw/nrw/historical_1969_1989/nrw_councils_1969_1989.csv"
HIST_BW = "data/municipal_elections/raw/baden_wuerttemberg/historical_1975_1984/bw_councils_1975_1984.csv"
HIST_SH = ["data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/sh_councils_1974_1982.csv",
           "data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/sh_councils_1986_1990.csv"]
HIST_BW_FIX = "data/municipal_elections/metadata/bw_1980_neufeststellung.csv"
HIST_DATES = {("05", 1969): "1969-11-09", ("05", 1975): "1975-05-04", ("05", 1979): "1979-09-30",
              ("05", 1984): "1984-09-30", ("05", 1989): "1989-10-01", ("08", 1975): "1975-04-20",
              ("08", 1980): "1980-06-22", ("08", 1984): "1984-10-28", ("01", 1974): "1974-03-24",
              ("01", 1978): "1978-03-05", ("01", 1982): "1982-03-07", ("01", 1986): "1986-03-02",
              ("01", 1990): "1990-03-25"}


def hist_councils():
    """Gemeinde councils before 1990 (the rows of municipal_unharm built by
    code/municipality_elections/historical_councils_1969_1990.R). The tables
    print the council size (seats_total) next to the party seats; it equals
    their sum in every row. BW 1980 takes the re-determined seats of
    Karlsruhe and Winden im Elztal (14.07.1981), as municipal_unharm does."""
    def num(v):
        return None if pd.isna(v) else int(v)

    def party_sum(r, cols):
        vals = [r[c] for c in cols if not pd.isna(r[c])]
        return int(sum(vals)) if vals else None

    out = []
    n = pd.read_csv(os.path.join(REPO, HIST_NW), dtype={"ags": str})
    n = n[n.unit_level != "Kreis"]
    cols = [c for c in n.columns if c.startswith("seats_") and not c.startswith("seats_women")
            and c != "seats_total"]
    for _, r in n.iterrows():
        tot, ls = num(r.seats_total), party_sum(r, cols)
        assert tot is not None and tot == ls, (r.ags, r.election_year, tot, ls)
        out.append(row("05", r.ags, r.ags_name, int(r.election_year), HIST_DATES[("05", int(r.election_year))],
                       tot, HIST_NW, "column seats_total", lsum=ls))
    assert len(out) == 2855, len(out)

    b = pd.read_csv(os.path.join(REPO, HIST_BW), dtype={"ags": str})
    fx = pd.read_csv(os.path.join(REPO, HIST_BW_FIX), dtype={"ags": str})
    assert len(fx) == 30
    for _, f in fx[fx.column.str.startswith("seats_")].iterrows():
        i = b.index[(b.ags == f.ags) & (b.election_year == f.election_year)]
        assert len(i) == 1 and b.at[i[0], f.column] == f.published_value, (f.ags, f.column)
        b.at[i[0], f.column] = f.corrected_value
    cols = ["seats_cdu_csu", "seats_spd", "seats_fdp", "seats_gruene", "seats_other",
            "seats_joint_lists", "seats_voter_groups"]
    k = 0
    for _, r in b.iterrows():
        mw = not pd.isna(r.votes_majority)
        tot = num(r.seats_total)
        ls = num(r.seats_majority) if mw else party_sum(r, cols)
        assert tot is not None and tot == ls, (r.ags, r.election_year, tot, ls)
        x = row("08", r.ags, r.ags_name, int(r.election_year), HIST_DATES[("08", int(r.election_year))],
                tot, HIST_BW, "column seats_total (incl. Ausgleichssitze)", lsum=ls, mv="1" if mw else "0")
        if not pd.isna(r.seats_to_elect):
            x["seats_statutory"] = int(r.seats_to_elect)
        out.append(x)
        k += 1
    assert k == 3311, k

    k = 0
    for f in HIST_SH:
        h = pd.read_csv(os.path.join(REPO, f), dtype={"ags": str})
        h = h[h.ags.isin(["01001000", "01002000", "01003000", "01004000"])]
        cols = [c for c in h.columns if c.startswith("seats_") and not c.startswith("seats_women")
                and c not in ("seats_total", "seats_direct")]
        for _, r in h.iterrows():
            tot, ls = num(r.seats_total), party_sum(r, cols)
            assert tot is not None and tot == ls, (r.ags, r.election_year, tot, ls)
            out.append(row("01", r.ags, r.ags_name, int(r.election_year), HIST_DATES[("01", int(r.election_year))],
                           tot, f, "column seats_total (Ratsversammlung)", lsum=ls))
            k += 1
    assert k == 20, k
    return out


if __name__ == "__main__":
    write_rows(he_2026() + mv_2024() + th_2024_cities() + sn_2024() + hist_councils(), "gerda_extra")
