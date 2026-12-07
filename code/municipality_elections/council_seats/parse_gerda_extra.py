"""Council sizes from GERDA raw files no contributed file covers:
Hessen 2026 (23degrees portal, column "Sitze insgesamt") and
Mecklenburg-Vorpommern 2024 (Statistischer Bericht, "Mandate" rows)."""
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


if __name__ == "__main__":
    write_rows(he_2026() + mv_2024() + th_2024_cities(), "gerda_extra")
