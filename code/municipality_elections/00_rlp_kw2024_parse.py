#!/usr/bin/env python3
"""Stage 0: Rheinland-Pfalz Kommunalwahl of 9 June 2024 (runoffs 23 June 2024).

Source: the Landeswahlleiter's results app https://rlp-kw24.wahlen.23degrees.eu/,
mirrored by 00_rlp_kw2024_download.py into
data/municipal_elections/raw/rlp/kw2024_23degrees/ (gitignored apart from its
README and _manifest.csv: the JSON files name the Ortsbuergermeister candidates).

Writes three tracked, name-free tables that the R stages read, so a clone
without the mirror rebuilds the same outputs:

  data/municipal_elections/raw/rlp/kw2024_gemeinderat_parsed.csv
      Gemeinde- and Stadtratswahlen (GD, VF, KS): one row per (unit, list);
      one row per unit without lists for Mehrheitswahl Gemeinden and units
      without a published result.
  data/county_elections/raw/Kreistagswahlen/Rheinland-Pfalz/rlp_kw2024_kreistag_parsed.csv
      Kreistagswahlen at Gemeinde level (GD and VF rows of the LK files; LK
      rows = the Kreis totals, kept for the R check) and the Stadtratswahlen
      of the kreisfreie Staedte (KS).
  data/mayoral_elections/raw/rlp/rlp_kw2024_ortsbuergermeister_public.csv
      Ortsbuergermeisterwahlen (ehrenamtlich): one row per (Gemeinde, round,
      Wahlvorschlag), no names, no titles; one row per Gemeinde without a
      result (council elects, or no result published).

and one gitignored table:

  data/mayoral_elections/raw/rlp/kw2024_ortsbuergermeister_restricted.csv
      the candidates' names and the printed list labels, keyed on pair_key.

List labels: real parties keep their short name. Local lists (Waehlergruppe,
Einzelbewerber, gemeinsamer Wahlvorschlag) get their list type only, because
many of their printed names contain a person's name. A printed label "Ja"
(the ballot option, not a Wahlvorschlag) gets no label at all.

Winner rule (checked against the app's own winner flags and states):
  * a runoff decides (top votes; a tie is decided by lot, flagged isLot);
  * otherwise a candidate is elected with more than half of the valid votes;
  * a single candidate is a Ja/Nein ballot (votes = Ja, valid = Ja + Nein)
    and is elected only with more than half of the valid votes; a rejected
    candidate is never seated (flag_decisive_round_missing, the council then
    elects);
  * a first round without a majority and without a runoff in the app gets
    flag_decisive_round_missing.

Usage: python3 -I code/municipality_elections/00_rlp_kw2024_parse.py [mirror_dir]
"""

import csv
import json
import sys
from collections import Counter, defaultdict
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MIRROR = REPO / "data/municipal_elections/raw/rlp/kw2024_23degrees"
OUT_COUNCIL = REPO / "data/municipal_elections/raw/rlp/kw2024_gemeinderat_parsed.csv"
OUT_KREISTAG = (REPO / "data/county_elections/raw/Kreistagswahlen/Rheinland-Pfalz/"
                "rlp_kw2024_kreistag_parsed.csv")
OUT_MAYOR = REPO / "data/mayoral_elections/raw/rlp/rlp_kw2024_ortsbuergermeister_public.csv"
OUT_MAYOR_RESTRICTED = (REPO / "data/mayoral_elections/raw/rlp/"
                        "kw2024_ortsbuergermeister_restricted.csv")

ELECTION_DATE = "2024-06-09"
RUNOFF_DATE = "2024-06-23"

# Global party ids of the app (assets/parties.json) that are real parties.
REAL_PARTIES = {
    "1": "CDU", "2": "SPD", "3": "GRÜNE", "4": "FDP", "5": "REP", "6": "ÖDP",
    "7": "APD", "8": "Graue Panther", "9": "DIE LINKE", "10": "NATURG.",
    "11": "CM", "12": "PBC", "13": "NPD", "20": "Tierschutzpartei",
    "25": "FREIE WÄHLER", "38": "DKP", "89": "PIRATEN", "97": "AfD",
    "100": "Die PARTEI", "102": "III. Weg", "118": "BIG", "129": "Volt",
    "130": "BASISDEMOKRATIE", "132": "Klimaliste", "133": "dieBasis",
    "160": "BSW", "162": "KLIMALISTE", "165": "ABG",
}
# Slot ids for local lists (the prefix of a local party id "<slot>_<electionId>").
SLOT_TYPE = {}
for s in ("28", "29", "30", "31", "32", "33", "73", "74", "75", "76"):
    SLOT_TYPE[s] = "Wählergruppe"
for s in ("42", "43", "44", "45", "46", "68", "69", "70", "71", "72"):
    SLOT_TYPE[s] = "Einzelbewerber"
for s in ("56", "78"):
    SLOT_TYPE[s] = "gemeinsamer Wahlvorschlag"
JA_LABELS = {"ja", "nein", "ja/nein"}
# Ortsbuergermeister results whose app winner flag contradicts the app's own
# votes; the votes are confirmed by the official notice of the result. Keyed
# on the contradiction: if the app is corrected the run stops here.
WINNER_FLAG_ERRORS = {
    # Trimport: the app flags the candidate with 51 of 185 votes (27.6 %); the
    # notice of the Wahlleiter (Bitburger Landbote 25/2024, 10.06.2024,
    # ol.wittich.de, titel 705) gives the winner 72.4 %, as the votes do.
    "2320812600": (134, 185),
}
# Ortsbuergermeister files with votes but no Wahlvorschlag/candidate list.
NO_LIST_GEOS = {"1400800800", "1400801200"}

COUNCIL_TYPES = ["GD_GEMEINDERATSWAHL", "VF_VERBANDSFREIEGEMEINDERATSWAHL",
                 "KS_STADTRATSWAHL"]
KREISTAG_TYPE = "LK_KREISTAGSWAHL"
MAYOR_TYPE = "GD_ORTSBUERGERMEISTERWAHL"


def fail(msg):
    sys.exit(f"00_rlp_kw2024_parse.py: STOP: {msg}")


def ags_of(geo):
    """geoId = region(1) Kreis(2) VG(2) Gemeinde(3) "00"; the VG digits are not
    part of the AGS (as in the StaLA Schluessel)."""
    if len(geo) != 10 or not geo.isdigit() or not geo.endswith("00"):
        fail(f"unexpected geoId {geo!r}")
    return "07" + geo[0:3] + geo[5:8]


def clean_name(name):
    for suffix in (", Ortsgemeinde", ", Stadt", ", Verbandsfreie Gemeinde",
                   ", Landkreis", ", Kreisfreie Stadt", ", Verbandsgemeinde",
                   ", Große kreisangehörige Stadt", ", Verbandsfreie Stadt", ", VG"):
        if name.endswith(suffix):
            return name[: -len(suffix)]
    return name


def load(path):
    with open(path, encoding="utf-8") as fh:
        return json.load(fh)


def list_info(party_id, local_parties):
    """(list_type, list_label, party_id_out) for a suggestion's partyId."""
    if party_id is None:
        return None, None, ""
    pid = str(party_id)
    if pid in REAL_PARTIES:
        return "Partei", REAL_PARTIES[pid], pid
    if pid in local_parties:
        slot = pid.split("_")[0]
        printed = (local_parties[pid].get("name") or "").strip()
        if printed.lower() in JA_LABELS:
            return None, None, slot
        if slot in REAL_PARTIES:          # e.g. a local Die PARTEI list ("100_...")
            return "Partei", REAL_PARTIES[slot], slot
        if slot in SLOT_TYPE:
            return SLOT_TYPE[slot], SLOT_TYPE[slot], slot
    fail(f"party id {pid!r} is neither a known party nor a known local slot")


def num(x):
    return "" if x is None else x


def main():
    mirror = Path(sys.argv[1]) if len(sys.argv) > 1 else MIRROR
    assets = mirror / "assets"
    wahlen = assets / "json" / "wahlen"
    if not wahlen.is_dir():
        fail(f"no mirror at {wahlen}")

    # The global party table must still say what REAL_PARTIES assumes.
    parties = {p["id"]: p for p in load(assets / "parties.json")}
    for pid, short in REAL_PARTIES.items():
        if pid not in parties or parties[pid]["name"] != short:
            fail(f"parties.json no longer has {short} under id {pid}")
    for slot, kind in SLOT_TYPE.items():
        want = {"Wählergruppe": "WG", "Einzelbewerber": "EBW",
                "gemeinsamer Wahlvorschlag": "gemWV"}[kind]
        if parties.get(slot, {}).get("name") != want:
            fail(f"parties.json slot {slot} is no longer {want}")

    tree = {x["slug"]: x for x in load(assets / "wahlen-vec-tree.json")}
    counts = Counter()

    # ------------------------------------------------------------------
    # 1. Councils: Gemeinderat (GD), verbandsfreie Gemeinde (VF), Stadtrat (KS)
    # ------------------------------------------------------------------
    council_cols = [
        "ags", "geo_id", "unit_name", "unit_type", "app_state", "updated_at",
        "result_status", "majority_vote", "election_date",
        "eligible_voters", "number_voters", "valid_ballots", "invalid_ballots",
        "valid_votes_individual", "seats_total",
        "eligible_voters_2019", "number_voters_2019", "valid_ballots_2019",
        "invalid_ballots_2019", "valid_votes_individual_2019", "seats_total_2019",
        "list_position", "list_type", "list_label", "list_party_id",
        "votes_individual", "votes_weighted", "seats",
        "votes_individual_2019", "votes_weighted_2019", "seats_2019",
    ]

    def unit_counts(r):
        v, pp = r["votes"], r["papers"]
        return {
            "eligible_voters": num(v["total"]), "number_voters": num(v["count"]),
            "valid_ballots": num(pp["valid"]["count"]),
            "invalid_ballots": num(pp["invalid"]["count"]),
            "valid_votes_individual": num(v["valid"]["count"]),
            "seats_total": num((r.get("seats") or {}).get("count")),
            "eligible_voters_2019": num(v.get("total_last")),
            "number_voters_2019": num(v.get("count_last")),
            "valid_ballots_2019": num(pp["valid"].get("count_last")),
            "invalid_ballots_2019": num(pp["invalid"].get("count_last")),
            "valid_votes_individual_2019": num(v["valid"].get("count_last")),
            "seats_total_2019": num((r.get("seats") or {}).get("last")),
        }

    def check_council_result(r, where, seats_expected=True):
        pv = r["papers"]["valid"]["count"]
        va = r["votes"]["valid"]["count"]
        w = sum(x["weighted"] or 0 for x in r["data"])
        a = sum(x["absolute"] or 0 for x in r["data"])
        if w != pv:
            fail(f"{where}: weighted votes {w} != valid ballots {pv}")
        if a != va:
            fail(f"{where}: individual votes {a} != valid votes {va}")
        if r["votes"]["count"] != pv + r["papers"]["invalid"]["count"]:
            fail(f"{where}: voters != valid + invalid ballots")
        if not (pv <= r["votes"]["count"] <= r["votes"]["total"]):
            fail(f"{where}: valid <= voters <= eligible fails")
        if seats_expected:
            s = sum(x["seats"] or 0 for x in r["data"])
            if s != r["seats"]["count"]:
                fail(f"{where}: list seats {s} != seats {r['seats']['count']}")
        # 2019 comparison figures add up as well, where given
        wl = [x.get("weightedLast") for x in r["data"]]
        pvl = r["papers"]["valid"].get("count_last")
        if pvl is not None and any(v is not None for v in wl):
            if sum(v or 0 for v in wl) > pvl:
                fail(f"{where}: 2019 weighted votes exceed 2019 valid ballots")

    council_rows = []
    for etype in COUNCIL_TYPES:
        for path in sorted((wahlen / etype).glob("*.json")):
            d = load(path)
            geo = d["rootGeoId"]
            if path.stem != geo or d["electionType"] != etype:
                fail(f"{path.name}: file name/type mismatch")
            unit_type = etype[:2]
            node = tree.get(geo)
            # the tree files a kreisfreie Stadt as an LK node
            tree_type = "LK" if unit_type == "KS" else unit_type
            if node is None or node["geo_type"] != tree_type or \
                    (unit_type == "KS") != node["name"].endswith(", Kreisfreie Stadt"):
                fail(f"{geo}: not a {unit_type} node of the tree")
            state = d["state"]
            counts[(etype, state)] += 1
            local = {x["id"]: x for x in d.get("parties") or []}
            sug = {s["id"]: s for s in d["suggestions"]}
            base = {
                "ags": ags_of(geo), "geo_id": geo,
                "unit_name": clean_name(node["name"]), "unit_type": unit_type,
                "app_state": state, "updated_at": d.get("updatedAt") or "",
                "election_date": ELECTION_DATE,
            }
            results = [r for r in d["results"] if r["geoId"] == geo]
            if len(d["results"]) != len(results) or len(results) > 1:
                fail(f"{geo}: council file holds results of other units")
            if not results:
                if state == "RELATION_PRESTART_ONE_LIST":
                    mv = 1          # Mehrheitswahl: no or only one list admitted
                elif state == "RELATION_PRESTART":
                    mv = ""         # lists admitted, no result published
                else:
                    fail(f"{geo}: state {state} without a result")
                row = dict.fromkeys(council_cols, "")
                row.update(base, result_status="none", majority_vote=mv)
                council_rows.append(row)
                continue
            if state not in ("RELATION_RESULT_FINAL", "RELATION_RESULT_PRELIMINARY"):
                fail(f"{geo}: result under state {state}")
            r = results[0]
            if r["date"] != ELECTION_DATE or r["round"] != 1:
                fail(f"{geo}: unexpected date/round {r['date']}/{r['round']}")
            check_council_result(r, geo)
            uc = unit_counts(r)
            status = "final" if state.endswith("FINAL") else "preliminary"
            for x in r["data"]:
                s = sug.get(x["suggestionId"])
                if s is None:
                    fail(f"{geo}: result for unknown suggestion")
                ltype, label, pid = list_info(s["partyId"], local)
                if ltype is None:
                    fail(f"{geo}: council list without a type")
                row = dict.fromkeys(council_cols, "")
                row.update(base, **uc, result_status=status, majority_vote=0,
                           list_position=s["position"], list_type=ltype,
                           list_label=label, list_party_id=pid,
                           votes_individual=num(x["absolute"]),
                           votes_weighted=num(x["weighted"]), seats=num(x["seats"]),
                           votes_individual_2019=num(x.get("absoluteLast")),
                           votes_weighted_2019=num(x.get("weightedLast")),
                           seats_2019=num(x.get("seatsLast")))
                council_rows.append(row)

    # ------------------------------------------------------------------
    # 2. Kreistage at Gemeinde level, plus the KS Stadtratswahlen
    # ------------------------------------------------------------------
    kt_cols = ["kreis_ags", "kreis_geo_id"] + council_cols
    kt_rows = []
    for path in sorted((wahlen / KREISTAG_TYPE).glob("*.json")):
        d = load(path)
        root = d["rootGeoId"]
        if path.stem != root or tree[root]["geo_type"] != "LK":
            fail(f"{path.name}: not a Landkreis file")
        state = d["state"]
        counts[(KREISTAG_TYPE, state)] += 1
        if state not in ("RELATION_RESULT_FINAL", "RELATION_RESULT_PRELIMINARY"):
            fail(f"{root}: Kreistag state {state}")
        status = "final" if state.endswith("FINAL") else "preliminary"
        local = {x["id"]: x for x in d.get("parties") or []}
        sug = {s["id"]: s for s in d["suggestions"]}
        by_type = defaultdict(list)
        for r in d["results"]:
            node = tree.get(r["geoId"])
            if node is None:
                fail(f"{root}: result for a unit outside the tree")
            by_type[node["geo_type"]].append(r)
        if len(by_type["LK"]) != 1:
            fail(f"{root}: expected one Kreis total")
        kreis = by_type["LK"][0]
        check_council_result(kreis, root)
        gem = by_type["GD"] + by_type["VF"]
        # Every Gemeinde of the Kreis in the tree has a row, and the Gemeinde
        # rows add up to the Kreis total (postal votes are booked on Gemeinden).
        tree_gem = {k for k, v in tree.items()
                    if v["geo_type"] in ("GD", "VF") and k[:3] == root[:3]}
        if {r["geoId"] for r in gem} != tree_gem:
            fail(f"{root}: Gemeinde rows differ from the tree's Gemeinden")
        for key in ("total", "count"):
            if sum(r["votes"][key] for r in gem) != kreis["votes"][key]:
                fail(f"{root}: Gemeinden do not add up to the Kreis ({key})")
        for key in ("valid", "invalid"):
            if (sum(r["papers"][key]["count"] for r in gem)
                    != kreis["papers"][key]["count"]):
                fail(f"{root}: Gemeinden do not add up to the Kreis (papers {key})")
        # Individual votes of each list add up exactly. Weighted votes do not
        # (each unit weights its own ballots), so only their total is checked.
        per_list = Counter()
        for r in gem:
            for x in r["data"]:
                per_list[x["suggestionId"]] += x["absolute"] or 0
        for x in kreis["data"]:
            if per_list[x["suggestionId"]] != (x["absolute"] or 0):
                fail(f"{root}: votes of a list do not add up to the Kreis")
        if sum(x["weighted"] or 0 for r in gem for x in r["data"]) != \
                kreis["papers"]["valid"]["count"]:
            fail(f"{root}: weighted votes of the Gemeinden != Kreis valid ballots")
        for r in [kreis] + gem:
            geo = r["geoId"]
            node = tree[geo]
            if node["geo_type"] != "LK":
                check_council_result(r, geo, seats_expected=False)
            uc = unit_counts(r)
            for x in r["data"]:
                s = sug[x["suggestionId"]]
                ltype, label, pid = list_info(s["partyId"], local)
                row = dict.fromkeys(kt_cols, "")
                row.update(kreis_ags=ags_of(root), kreis_geo_id=root,
                           ags=ags_of(geo), geo_id=geo,
                           unit_name=clean_name(node["name"]),
                           unit_type=node["geo_type"], app_state=state,
                           updated_at=d.get("updatedAt") or "",
                           result_status=status, majority_vote=0,
                           election_date=ELECTION_DATE, **uc,
                           list_position=s["position"], list_type=ltype,
                           list_label=label, list_party_id=pid,
                           votes_individual=num(x["absolute"]),
                           votes_weighted=num(x["weighted"]),
                           seats=num(x["seats"]) if node["geo_type"] == "LK" else "",
                           votes_individual_2019=num(x.get("absoluteLast")),
                           votes_weighted_2019=num(x.get("weightedLast")),
                           seats_2019=num(x.get("seatsLast")) if node["geo_type"] == "LK" else "")
                kt_rows.append(row)
    # The kreisfreie Staedte elect a Stadtrat instead of a Kreistag; the county
    # dataset carries it as their Kreistag (as the StaLA 1964-2019 file does).
    for row in council_rows:
        if row["unit_type"] == "KS":
            kt = dict.fromkeys(kt_cols, "")
            kt.update(row, kreis_ags=row["ags"], kreis_geo_id=row["geo_id"])
            kt_rows.append(kt)

    # ------------------------------------------------------------------
    # 3. Ortsbuergermeister
    # ------------------------------------------------------------------
    mayor_cols = [
        "ags", "geo_id", "unit_name", "app_state", "updated_at", "result_status",
        "round", "election_date", "eligible_voters", "number_voters",
        "valid_votes", "invalid_votes", "n_candidates", "ja_nein",
        "list_position", "pair_key", "list_type", "list_label", "list_party_id",
        "candidate_votes", "candidate_voteshare", "nein_votes",
        "src_winner", "src_runoff", "src_lot", "is_winner",
        "flag_decisive_round_missing", "flag_rejected", "flag_preliminary",
    ]
    restricted_cols = ["pair_key", "ags", "geo_id", "titles", "first_name",
                       "last_name", "printed_list_label"]
    mayor_rows, restricted_rows = [], []
    winner_check = Counter()
    disagree = []
    for path in sorted((wahlen / MAYOR_TYPE).glob("*.json")):
        d = load(path)
        geo = d["rootGeoId"]
        node = tree.get(geo)
        if path.stem != geo or node is None or node["geo_type"] != "GD":
            fail(f"{path.name}: not a Gemeinde file")
        state = d["state"]
        counts[(MAYOR_TYPE, state)] += 1
        local = {x["id"]: x for x in d.get("parties") or []}
        sug = {s["id"]: s for s in d["suggestions"]}
        cand_by_party = {str(c["partyId"]): c for c in d["candidates"]}
        if len(cand_by_party) != len(d["candidates"]) or \
                set(cand_by_party) != {str(s["partyId"]) for s in d["suggestions"]}:
            fail(f"{geo}: candidates and Wahlvorschlaege do not pair by party id")
        base = {"ags": ags_of(geo), "geo_id": geo,
                "unit_name": clean_name(node["name"]), "app_state": state,
                "updated_at": d.get("updatedAt") or ""}
        results = sorted(d["results"], key=lambda r: r["round"])
        if any(r["geoId"] != geo for r in results):
            fail(f"{geo}: mayor file holds results of other units")
        if not results:
            if state not in ("DIRECT_PRESTART_NO_CANDIDATES",
                             "DIRECT_PRESTART_WITH_CANDIDATES"):
                fail(f"{geo}: state {state} without a result")
            row = dict.fromkeys(mayor_cols, "")
            row.update(base, result_status="none")
            mayor_rows.append(row)
            continue
        if [r["round"] for r in results] not in ([1], [1, 2]):
            fail(f"{geo}: rounds {[r['round'] for r in results]}")
        for r in results:
            want = ELECTION_DATE if r["round"] == 1 else RUNOFF_DATE
            if r["date"] != want:
                fail(f"{geo}: round {r['round']} dated {r['date']}")
        preliminary = state.endswith("PRELIMINARY")
        n_cand = len(results[0]["data"])
        if not d["suggestions"]:
            # Two Gemeinden publish votes without any Wahlvorschlag or candidate
            # (NO_LIST_GEOS): the votes stay, the list is unknown.
            if geo not in NO_LIST_GEOS:
                fail(f"{geo}: result without Wahlvorschlaege")
            sug = {x["suggestionId"]: {"id": x["suggestionId"], "partyId": None,
                                       "position": x["suggestionPosition"]}
                   for x in results[0]["data"]}
        elif n_cand != len(d["suggestions"]):
            fail(f"{geo}: first round does not list every Wahlvorschlag")
        single = n_cand == 1

        # Derive the winner of the election cycle.
        winner_sid, decisive_missing, rejected = None, False, False
        if len(results) == 2:
            r2 = results[1]
            if len(r2["data"]) != 2:
                fail(f"{geo}: runoff with {len(r2['data'])} candidates")
            top = max(x["absolute"] for x in r2["data"])
            leaders = [x for x in r2["data"] if x["absolute"] == top]
            if len(leaders) == 1:
                winner_sid = leaders[0]["suggestionId"]
            else:
                lot = [x for x in leaders if x["isLot"]]
                if len(lot) != 1:
                    fail(f"{geo}: runoff tie without a lot winner")
                winner_sid = lot[0]["suggestionId"]
            # The runoff pair must be the pair the app marks in the first round:
            # there it flags the eventual winner "winner" and the runoff loser
            # "isRunoff".
            q = {x["suggestionId"] for x in results[0]["data"]
                 if x["isRunoff"] or x["winner"]}
            if q != {x["suggestionId"] for x in r2["data"]}:
                fail(f"{geo}: runoff candidates differ from the qualifiers")
        else:
            r1 = results[0]
            valid = r1["votes"]["valid"]["count"]
            elected = [x for x in r1["data"] if 2 * x["absolute"] > valid]
            if len(elected) == 1:
                winner_sid = elected[0]["suggestionId"]
            elif single:
                rejected = True
                decisive_missing = True
            else:
                decisive_missing = True
        if winner_sid is not None and winner_sid not in sug:
            fail(f"{geo}: winner not a Wahlvorschlag")

        # Compare with the app's own verdict.
        if state.endswith("_FINAL"):
            last = results[-1]
            src = [x["suggestionId"] for x in last["data"] if x["winner"]]
            mine = [winner_sid] if winner_sid is not None else []
            if geo in WINNER_FLAG_ERRORS:
                won = [x for x in last["data"] if x["suggestionId"] == winner_sid]
                if src == mine or (won[0]["absolute"], last["votes"]["valid"]["count"]) \
                        != WINNER_FLAG_ERRORS[geo]:
                    fail(f"{geo}: pinned winner-flag error no longer matches the app")
                winner_check["pinned_flag_error"] += 1
            elif src != mine:
                disagree.append((geo, state, n_cand, len(results)))
            if ("NO_WIN" in state) != (winner_sid is None):
                fail(f"{geo}: state {state} disagrees with the derived winner")
            if ("SECOND_WIN" in state) != (len(results) == 2):
                fail(f"{geo}: state {state} disagrees with the rounds held")
            winner_check["final_agrees"] += 1
        else:
            winner_check[f"preliminary_{state}"] += 1

        for r in results:
            v = r["votes"]
            valid = v["valid"]["count"]
            if v["count"] != valid + v["invalid"]["count"]:
                fail(f"{geo}: voters != valid + invalid (round {r['round']})")
            if not (valid <= v["count"] <= v["total"]):
                fail(f"{geo}: valid <= voters <= eligible fails")
            s_abs = sum(x["absolute"] for x in r["data"])
            if single and r["round"] == 1:
                if s_abs > valid:
                    fail(f"{geo}: Ja votes exceed valid votes")
            elif s_abs != valid:
                fail(f"{geo}: candidate votes {s_abs} != valid {valid}")
            for x in r["data"]:
                s = sug[x["suggestionId"]]
                ltype, label, pid = list_info(s["partyId"], local)
                key = f"{geo}_{x['suggestionId']}"
                is_win = ""
                if not decisive_missing:
                    if len(results) == 2 and r["round"] == 1:
                        is_win = "FALSE"     # the runoff decides
                    else:
                        is_win = "TRUE" if x["suggestionId"] == winner_sid else "FALSE"
                row = dict.fromkeys(mayor_cols, "")
                row.update(base, result_status="preliminary" if preliminary else "final",
                           round=r["round"], election_date=r["date"],
                           eligible_voters=v["total"], number_voters=v["count"],
                           valid_votes=valid, invalid_votes=v["invalid"]["count"],
                           n_candidates=len(r["data"]),   # this round's ballot
                           ja_nein="TRUE" if (single and r["round"] == 1) else "FALSE",
                           list_position=s["position"], pair_key=key,
                           list_type=ltype or "", list_label=label or "",
                           list_party_id=pid, candidate_votes=x["absolute"],
                           candidate_voteshare=round(x["absolute"] / valid, 6) if valid else "",
                           nein_votes=(valid - x["absolute"]) if (single and r["round"] == 1) else "",
                           src_winner=str(bool(x["winner"])).upper(),
                           src_runoff=str(bool(x["isRunoff"])).upper(),
                           src_lot=str(bool(x["isLot"])).upper(),
                           is_winner=is_win,
                           flag_decisive_round_missing="TRUE" if decisive_missing else "FALSE",
                           flag_rejected="TRUE" if rejected else "FALSE",
                           flag_preliminary="TRUE" if preliminary else "FALSE")
                mayor_rows.append(row)
        for sid, s in sug.items():
            if s["partyId"] is None:
                continue
            c = cand_by_party[str(s["partyId"])]
            printed = (local.get(str(s["partyId"])) or {}).get("name") or \
                REAL_PARTIES.get(str(s["partyId"]), "")
            restricted_rows.append({
                "pair_key": f"{geo}_{sid}", "ags": ags_of(geo), "geo_id": geo,
                "titles": c.get("titles") or "", "first_name": c.get("firstName") or "",
                "last_name": c.get("lastName") or "", "printed_list_label": printed})

    if disagree:
        for x in disagree:
            print("winner flag disagrees:", x)
        fail(f"{len(disagree)} derived winners disagree with the app's flags")

    # ------------------------------------------------------------------
    # 4. Coverage checks (fixed by the app's final state; a re-issued app
    #    that changes them stops the run here and needs a look)
    # ------------------------------------------------------------------
    n_council_units = len({r["geo_id"] for r in council_rows})
    n_council_result = len({r["geo_id"] for r in council_rows if r["result_status"] != "none"})
    n_majority = len({r["geo_id"] for r in council_rows if r["majority_vote"] == 1})
    expect = {"council units": (n_council_units, 2260 + 29 + 12),
              "council units with a result": (n_council_result, 714 + 29 + 12),
              "Mehrheitswahl Gemeinden": (n_majority, 1544),
              "Kreistag files": (sum(v for k, v in counts.items() if k[0] == KREISTAG_TYPE), 24),
              "mayor rounds": (len({(r["geo_id"], r["round"]) for r in mayor_rows if r["round"] != ""}), 1749),
              "mayor files": (sum(v for k, v in counts.items() if k[0] == MAYOR_TYPE), 2260)}
    for what, (got, want) in expect.items():
        if got != want:
            fail(f"{what}: {got}, expected {want}")
    for r in council_rows + kt_rows:
        if r["ags"].startswith("07") is False or len(r["ags"]) != 8:
            fail(f"bad AGS {r['ags']}")

    def write(path, cols, rows):
        path.parent.mkdir(parents=True, exist_ok=True)
        with open(path, "w", encoding="utf-8", newline="") as fh:
            w = csv.DictWriter(fh, fieldnames=cols, lineterminator="\n")
            w.writeheader()
            w.writerows(rows)
        print(f"wrote {path.relative_to(REPO)}: {len(rows)} rows")

    write(OUT_COUNCIL, council_cols, council_rows)
    write(OUT_KREISTAG, kt_cols, kt_rows)
    write(OUT_MAYOR, mayor_cols, mayor_rows)
    write(OUT_MAYOR_RESTRICTED, restricted_cols, restricted_rows)
    print("app states:")
    for (etype, state), n in sorted(counts.items()):
        print(f"  {etype:36s} {state:48s} {n:5d}")
    print("winner check:", dict(winner_check))


if __name__ == "__main__":
    main()
