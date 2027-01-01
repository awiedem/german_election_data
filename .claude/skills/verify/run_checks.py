#!/usr/bin/env python3
"""Run the GERDA checks for one or more pipelines and report PASS / FAIL / NOT RUN.

    python3 .claude/skills/verify/run_checks.py --list
    python3 .claude/skills/verify/run_checks.py state municipal

NOT RUN means the inputs are not on disk (sparse checkout, Git LFS placeholder, or a
file that is never committed). It is not a pass. Exit code: 0 all passed, 1 a check
failed, 2 nothing failed but a check did not run. Standard library only.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
from fnmatch import fnmatch
import os
from pathlib import Path
import re
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[3]
C = "code/checks/"
MUNI = "data/municipal_elections/"
STATE = "data/state_elections/"
FED = "data/federal_elections/municipality_level/"
FED_CTY_RAW = "data/federal_elections/county_level/raw/*.csv"
FED_WKR = "data/federal_elections/wahlkreis_level/"
MAYOR = "data/mayoral_elections/"
LANDRAT = "data/landrat_elections/"
CW = "data/crosswalks/final/"
LEDGERS = [f"data/data_checks/harmonization/state_harm_{y}_{s}.csv"
           for y in (21, 23, 25) for s in ("source_ledger", "mapping")]

# script -> inputs. Globs are matched against tracked files ("*" also crosses "/");
# a plain path must exist even if git does not track it.
CHECKS = {
    C + "checks_federal_muni_21.R": [FED + "final/federal_muni_harm_21.rds", FED + "final/federal_muni_unharm.rds"],
    C + "check_federal_pre1990_harm.R": [FED + "final/*.rds", CW + "ags_1990_to_2025_crosswalk.rds", CW + "ags_crosswalks.csv"],
    C + "check_federal_first_votes.R": [FED + "final/*.rds", FED_CTY_RAW, FED_WKR + "final/federal_wkr_unharm_long.rds",
                                        FED_WKR + "raw/*kerg.csv", CW + "ags_crosswalks.csv"],
    C + "checks_mailin_issue12.R": [FED + "final/*.rds", FED + "raw/*_Zweitstimmen*.txt", FED + "raw/*wbz_zweitstimmen.csv", FED + "raw/*wbz_ergebnisse.csv",
                                    "data/european_elections/final/*.rds",
                                    "data/european_elections/raw/ew24_wbz/ew24_wbz_ergebnisse.csv"],
    "code/federal_elections_wahlkreis/99_audit.R": [FED_WKR + "final/*.rds"],
    C + "check_state_farright_postal.R": [STATE + "final/state_*.rds", STATE + "metadata/*.csv",
                                          STATE + "raw/Landtagswahlen/Mecklenburg-Vorpommern/*2021_2016*.xlsx",
                                          STATE + "raw/Landtagswahlen/Sachsen-Anhalt/*2006*.xlsx",
                                          STATE + "raw/Landtagswahlen/Schleswig-Holstein/*.xlsx"],
    C + "check_state_missingness.R": [STATE + "final/state_unharm.csv", STATE + "final/state_unharm.rds", STATE + "final/state_harm_2*.csv", STATE + "final/state_harm_2*.rds",
                                      STATE + "metadata/column_schema.csv", STATE + "raw/Landtagswahlen/Hessen/*.xlsx",
                                      STATE + "raw/Landtagswahlen/Rheinland-Pfalz/*.xlsx"],
    C + "check_harmonization_accounting.R": [STATE + "final/state_*.rds"] + LEDGERS,
    C + "checks_state_harm.R": [STATE + "final/state_*.rds"] + LEDGERS,
    C + "test_harmonization_audit.R": [STATE + "raw/Landtagswahlen/Sachsen-Anhalt/Sachsen-Anhalt_2011_Landtagswahl.xlsx"],
    "code/state_elections_wahlkreis/99_audit.R": [STATE + "final/ltw_wkr_unharm*.csv", STATE + "processed/wahlkreis/*",
                                                  STATE + "final/state_unharm.rds"],
    C + "checks_muni_plausibility.R": [MUNI + "final/municipal_unharm.rds"],
    C + "check_muni_harm_pooled_shares.R": [MUNI + "final/*.rds", MUNI + "metadata/*", CW + "*.rds"],
    C + "check_council_seats_total.R": [MUNI + "final/*.rds", MUNI + "metadata/*", MUNI + "processed/*"],
    C + "check_st_council_elections.R": [MUNI + "final/*.rds", MUNI + "metadata/*", MUNI + "raw/sachsen_anhalt/*.csv",
                                         MUNI + "raw/sachsen_anhalt/*.xlsx", MUNI + "raw/Gemeinderatswahlen-20251010T211103Z-1-001.zip"],
    C + "check_historical_councils.R": [MUNI + "raw/*/historical_*.csv",
                                        MUNI + "final/municipal_unharm.rds", MUNI + "metadata/*.csv", STATE + "final/state_unharm.rds",
                                        "data/county_elections/raw/Kreistagswahlen/*/historical_*",
                                        "data/county_elections/final/county_elec_unharm.rds"],
    C + "checks_council_cross_dataset.R": [MUNI + "final/municipal_unharm.rds", STATE + "final/state_unharm.rds",
                                           "data/county_elections/final/county_elec_unharm.rds"],
    "code/mayoral_elections/99_audit.R": [MAYOR + "final/*.rds", MAYOR + "final/*.csv", LANDRAT + "final/*.rds",
                                          LANDRAT + "final/*.csv", MAYOR + "raw/*.csv", MAYOR + "raw/*.xlsx"],
    "code/mayoral_elections/98_full_audit.R": [MAYOR + "final/*.rds", LANDRAT + "final/landrat_unharm.rds",
                                               MAYOR + "raw/sachsen_anhalt/st_stala_parsed.csv"],
    "code/landrat_elections/99_audit.R": [LANDRAT + "final/*.rds", LANDRAT + "raw/*.csv", MAYOR + "final/mayoral_unharm.rds"],
    C + "check_votemanager_supplement.py": [MAYOR + "raw/votemanager/*.csv", MAYOR + "raw/votemanager/source_candidates_public.csv",
                                            MAYOR + "raw/hessen/he_votemanager_parsed.csv", MAYOR + "raw/baden_wuerttemberg/*.csv",
                                            MAYOR + "metadata/*.csv", MAYOR + "final/mayoral_unharm.csv",
                                            MAYOR + "final/mayoral_candidates.csv", MAYOR + "final/mayor_panel.csv"],
    C + "test_he_hessami_names.py": [],
    C + "test_by_register_review.py": [MAYOR + "raw/bayern/lfstat_verzeichnisse/name_pins_restricted.csv"],
    C + "test_excel_export.py": ["code/shared/excel_template.xlsx"],
    C + "check_excel_exports.py": ["data/*/final/*.xlsx", "data/*/final/*.csv"],
}

FED_MUNI = [C + s for s in ("checks_federal_muni_21.R", "check_federal_pre1990_harm.R",
                            "check_federal_first_votes.R", "checks_mailin_issue12.R")]
STATE_MUNI = [C + s for s in ("check_state_farright_postal.R", "check_state_missingness.R",
                              "check_harmonization_accounting.R", "checks_state_harm.R", "test_harmonization_audit.R")]
CROSS = [C + "checks_council_cross_dataset.R", C + "check_historical_councils.R"]
MUNICIPAL = [C + s for s in ("checks_muni_plausibility.R", "check_muni_harm_pooled_shares.R",
                             "check_council_seats_total.R", "check_st_council_elections.R")] + CROSS
MAYORAL = ["code/mayoral_elections/99_audit.R", "code/mayoral_elections/98_full_audit.R",
           "code/landrat_elections/99_audit.R", C + "check_votemanager_supplement.py",
           C + "test_he_hessami_names.py", C + "test_by_register_review.py"]
STATE_WKR = ["code/state_elections_wahlkreis/99_audit.R"]
PIPELINES = {
    "federal-muni": FED_MUNI,
    "federal-wahlkreis": ["code/federal_elections_wahlkreis/99_audit.R", C + "check_federal_first_votes.R"],
    "european": [C + "checks_mailin_issue12.R"],
    "state": STATE_MUNI + STATE_WKR + CROSS,
    "state-wahlkreis": STATE_WKR,
    "municipal": MUNICIPAL,
    "county": CROSS,
    "mayoral": MAYORAL,
    "crosswalks": FED_MUNI + STATE_MUNI + MUNICIPAL + MAYORAL,
    "excel": [C + "test_excel_export.py", C + "check_excel_exports.py"],
}
MISSING_INPUT = re.compile(r"git-lfs\.github\.com|No such file|does not exist|cannot open (the )?(file|connection)")


def git(*args):
    return subprocess.run(["git", "-c", "core.quotePath=false", *args], cwd=ROOT,
                          capture_output=True, text=True, check=True).stdout


def on_disk(path):
    """True if the file holds data, False if it is absent or an LFS placeholder."""
    p = ROOT / path
    if not p.is_file():
        return False
    with p.open("rb") as f:
        return not f.read(40).startswith(b"version https://git-lfs")


def missing_inputs(needs, tracked):
    out = []
    for need in needs:
        paths = [t for t in tracked if fnmatch(t, need) and not t.endswith((".pdf", ".md"))] if "*" in need else [need]
        out += [p for p in paths if not on_disk(p)] if paths else [need + " (matches no tracked file)"]
    return sorted(set(out))


def missing_literals(script, tracked):
    """Tracked data files that a script, or a code/shared helper it names, spells out but that are not on disk."""
    text = (ROOT / script).read_text(errors="replace")
    for helper in set(re.findall(r"code/shared/\w+\.R", text)):
        if (ROOT / helper).is_file():
            text += (ROOT / helper).read_text(errors="replace")
    named = set(re.findall(r"data/[\w./-]+\.(?:csv|rds|xlsx|tsv|txt|json)", text))
    return sorted(p for p in named & set(tracked) if not on_disk(p))


def run(script, tracked, logs, timeout):
    if not (ROOT / script).is_file():
        return script, "NOT RUN", 0, "this checkout does not have the script"
    missing = missing_inputs(CHECKS[script], tracked)
    if missing:
        more = f" and {len(missing) - 1} more" if len(missing) > 1 else ""
        return script, "NOT RUN", 0, f"input not on disk: {missing[0]}{more}"
    log, start = logs / (script.replace("/", "_") + ".log"), time.time()
    env = dict(os.environ, OMP_NUM_THREADS="2", R_DATATABLE_NUM_THREADS="2")
    with log.open("w") as f:
        try:
            code = subprocess.run(["python3" if script.endswith(".py") else "Rscript", script], cwd=ROOT,
                                  stdout=f, stderr=subprocess.STDOUT, timeout=timeout, env=env).returncode
        except subprocess.TimeoutExpired:
            return script, "NOT RUN", timeout, f"stopped after {timeout} s; log: {log}"
    seconds = round(time.time() - start)
    if code == 0:
        return script, "PASS", seconds, ""
    missing = missing_literals(script, tracked)
    if missing:
        return script, "NOT RUN", seconds, f"input not on disk: {missing[0]}; log: {log}"
    text = log.read_text(errors="replace")
    if MISSING_INPUT.search(text):
        return script, "NOT RUN", seconds, f"probably a missing input, read the log: {log}"
    return script, "FAIL", seconds, f"exit {code}; log: {log}"


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("pipelines", nargs="*", metavar="pipeline", help=", ".join([*PIPELINES, "all"]))
    parser.add_argument("--list", action="store_true", help="show the checks of each pipeline and exit")
    parser.add_argument("--jobs", type=int, default=4, help="checks run at the same time (default 4)")
    parser.add_argument("--timeout", type=int, default=900, help="seconds per check (default 900)")
    args = parser.parse_args()
    if args.list or not args.pipelines:
        for name, scripts in PIPELINES.items():
            print(name, *("  " + s for s in scripts), sep="\n")
        return 0
    unknown = set(args.pipelines) - {*PIPELINES, "all"}
    if unknown:
        parser.error(f"unknown pipeline: {', '.join(sorted(unknown))}")
    scripts = list(CHECKS) if "all" in args.pipelines else list(
        dict.fromkeys(s for p in args.pipelines for s in PIPELINES[p]))
    tracked = git("ls-files", "-z", "data", "code/shared").split("\0")[:-1]
    before = set(git("status", "--short").splitlines())
    logs = Path(tempfile.mkdtemp(prefix="gerda-verify-"))
    results = []
    with ThreadPoolExecutor(args.jobs) as pool:
        for r in pool.map(lambda s: run(s, tracked, logs, args.timeout), scripts):
            results.append(r)
            print(f"{r[1]:<8} {r[2]:>4}s  {r[0]}  {r[3]}".rstrip(), flush=True)
    count = {k: sum(r[1] == k for r in results) for k in ("PASS", "FAIL", "NOT RUN")}
    print(f"\n{count['PASS']} passed, {count['FAIL']} failed, {count['NOT RUN']} not run")
    changed = sorted(set(git("status", "--short").splitlines()) - before)
    if changed:
        print("The checks changed these files:", *changed, sep="\n  ")
    return 1 if count["FAIL"] else 2 if count["NOT RUN"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
