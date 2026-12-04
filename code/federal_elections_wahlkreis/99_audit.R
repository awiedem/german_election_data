#### Bundestagswahlen at WAHLKREIS level — audit ####
## Deterministic checks over the four final outputs. Re-run after any pipeline
## change: Rscript code/federal_elections_wahlkreis/99_audit.R
## Exits non-zero on the first failure.

for (pkg in c("here", "data.table")) suppressMessages(library(pkg, character.only = TRUE))
here::i_am("code/federal_elections_wahlkreis/99_audit.R")
fin <- here("data", "federal_elections", "wahlkreis_level", "final")

pass <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat(sprintf("  PASS  %s\n", desc)) }
  else stop(sprintf("FAIL: %s", desc), call. = FALSE)
}

wide <- as.data.table(readRDS(file.path(fin, "federal_wkr_unharm.rds")))
long <- as.data.table(readRDS(file.path(fin, "federal_wkr_unharm_long.rds")))
cw   <- as.data.table(readRDS(file.path(fin, "wkr_2021_to_2025_crosswalk.rds")))
rec  <- as.data.table(readRDS(file.path(fin, "federal_wkr_2021_on_2025.rds")))

## Wahlkreise per election (each on its own boundaries; Berlin only from 1990,
## Saarland from 1957). 1949 had one vote (stimme = "einzelstimme").
n_wkr <- c("1949" = 242, "1953" = 242, "1957" = 247, "1961" = 247, "1965" = 248,
           "1969" = 248, "1972" = 248, "1976" = 248, "1980" = 248, "1983" = 248,
           "1987" = 248, "1990" = 328, "1994" = 328, "1998" = 328, "2002" = 299,
           "2005" = 299, "2009" = 299, "2013" = 299, "2017" = 299, "2021" = 299,
           "2025" = 299)
years <- as.integer(names(n_wkr))
n_stimmen <- ifelse(years == 1949, 1L, 2L)
n_rows <- sum(n_wkr * n_stimmen)   # 11,340
party_cols <- function(d) setdiff(names(d)[vapply(d, is.numeric, logical(1))],
  c("flag_no_valid_votes", "flag_naive_turnout_above_1", "election_year", "land_nr",
    "eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout",
    "cdu_csu", "other"))

cat("federal_wkr_unharm (wide):\n")
check("21 elections 1949-2025", setequal(unique(wide$election_year), years))
wk_n <- wide[, .(n = uniqueN(wkr_nr)), by = election_year]
check("Wahlkreise per election as expected (242 ... 328 ... 299)",
      all(wk_n$n == n_wkr[as.character(wk_n$election_year)]))
check("wkr_nr runs 001..n in every election",
      all(wide[, all(sort(unique(as.integer(wkr_nr))) == seq_len(uniqueN(wkr_nr))), by = election_year]$V1))
check("1949 einzelstimme only, other years erst + zweit",
      all(wide[election_year == 1949]$stimme == "einzelstimme") &&
        all(wide[election_year > 1949, sort(unique(stimme))] == c("erststimme", "zweitstimme")) &&
        all(wide[election_year > 1949, .N, by = .(election_year, wkr_nr)]$N == 2))
check(sprintf("row count %d", n_rows), nrow(wide) == n_rows)
check("Berlin and the five eastern Länder absent before 1990",
      !any(wide[election_year < 1990]$state %in% sprintf("%02d", 11:16)) &&
        all(sprintf("%02d", 11:16) %in% wide[election_year == 1990]$state))
check("Saarland absent before 1957", !any(wide[election_year < 1957]$state == "10") &&
        any(wide[election_year == 1957]$state == "10"))
check("unique (year,wkr,stimme) key", !any(duplicated(wide[, .(election_year, wkr_nr, stimme)])))
pc <- party_cols(wide)
ss <- wide[valid_votes > 0, rowSums(as.matrix(.SD), na.rm = TRUE), .SDcols = c(pc, "other")]
check("party+other shares sum to 1.0", all(abs(ss - 1) < 1e-6))
check("no share outside [0,1]", all(wide[, as.matrix(.SD) >= -1e-9 & as.matrix(.SD) <= 1 + 1e-9,
                                         .SDcols = c(pc, "other")], na.rm = TRUE))
check("turnout in [0.4, 0.95], none missing",
      "turnout" %in% names(wide) && !anyNA(wide$turnout) && all(wide$turnout > 0.4 & wide$turnout < 0.95))
check("no turnout>1 flagged", sum(wide$flag_naive_turnout_above_1) == 0)
check("every Direktmandat assigned", !any(is.na(wide[stimme != "zweitstimme"]$elected_party)))
check("elected_party the same on both rows of a Wahlkreis",
      all(wide[, uniqueN(elected_party), by = .(election_year, wkr_nr)]$V1 == 1))
# 1949: the Parteilose column pools independents and beats every party in four
# Wahlkreise; three elected an independent, Göppingen (169) the CDU candidate
# (Bundeswahlleiterin seat table 1949; Bundestag MdB-Stammdaten).
pins <- wide[election_year == 1949 & wkr_nr %in% c("002", "168", "169", "180"), .(wkr_nr, elected_party)]
check("1949 pinned winners: 002/168/180 independent, 169 cdu",
      identical(pins[order(wkr_nr)]$elected_party, c("independent", "independent", "cdu", "independent")))
check("'independent' only in the three pinned 1949 Wahlkreise",
      setequal(wide[elected_party == "independent", unique(paste(election_year, wkr_nr))],
               paste(1949, c("002", "168", "180"))))
# Direktmandate per party 1949-1998: table 10 ("Wahlkreissitze") of the
# Bundeswahlleiterin's "Ergebnisse früherer Bundestagswahlen" (June 2025). The
# winners also match that table per party and Land in every election 1949-2021
# (checked 2026-12-04). 1949 with the three pinned independents.
dm <- wide[stimme != "zweitstimme" & election_year < 2002, .N, by = .(election_year, elected_party)]
dm_expected <- data.table(
  election_year = c(rep(1949L, 7), rep(1953L, 6), rep(1957L, 5), rep(1961L, 3), rep(1965L, 3),
                    rep(1969L, 3), rep(1972L, 3), rep(1976L, 3), rep(1980L, 3), rep(1983L, 3),
                    rep(1987L, 3), rep(1990L, 5), rep(1994L, 4), rep(1998L, 4)),
  elected_party = c("spd", "cdu", "csu", "fdp", "bp", "dp", "independent",
                    "cdu", "spd", "csu", "fdp", "dp", "zentrum",
                    "cdu", "csu", "spd", "dp", "fdp", rep(c("cdu", "spd", "csu"), 8),
                    "cdu", "spd", "csu", "fdp", "linke_pds", "cdu", "spd", "csu", "linke_pds",
                    "spd", "cdu", "csu", "linke_pds"),
  N = c(96L, 91L, 24L, 12L, 11L, 5L, 3L, 130L, 45L, 42L, 14L, 10L, 1L, 147L, 47L, 46L, 6L, 1L,
        114L, 91L, 42L, 118L, 94L, 36L, 87L, 127L, 34L, 65L, 152L, 31L, 94L, 114L, 40L,
        81L, 127L, 40L, 136L, 68L, 44L, 124L, 79L, 45L, 192L, 91L, 43L, 1L, 1L,
        177L, 103L, 44L, 4L, 212L, 74L, 38L, 4L))
check("Direktmandate per party 1949-1998 match the published counts",
      nrow(dm) == nrow(dm_expected) &&
        isTRUE(all.equal(dm[order(election_year, elected_party)],
                         dm_expected[order(election_year, elected_party)], check.attributes = FALSE)))
# voters = invalid + valid votes in every row except two source rows (Sankt Wendel,
# Zweitstimmen, 1980: +80, 1983: +1), which the Bundeswahlleiterin publishes so.
gap <- wide[number_voters != invalid_votes + valid_votes,
            .(election_year, wkr_nr, stimme, gap = number_voters - invalid_votes - valid_votes)]
check("voters == invalid + valid except Sankt Wendel 1980/1983 Zweitstimmen",
      identical(gap[order(election_year)]$election_year, c(1980L, 1983L)) &&
        all(gap$wkr_nr == "247") && all(gap$stimme == "zweitstimme") && identical(gap$gap, c(80, 1)))
check("cdu_csu == cdu + csu, none missing",
      all(c("cdu", "csu") %in% pc) && "cdu_csu" %in% names(wide) && !anyNA(wide$cdu_csu) &&
        all(abs(wide$cdu_csu - (fcoalesce(wide$cdu, 0) + fcoalesce(wide$csu, 0))) < 1e-9))
check("state / state_name / election_date columns present",
      all(c("state", "state_name", "election_date") %in% names(wide)))
check("state is zero-padded 01-16", all(wide$state %in% sprintf("%02d", 1:16)))
# Structural absence is NA, not 0: a party absent from an entire election reads NA
check("AfD is NA before it existed (2002)",
      "afd" %in% pc && all(is.na(wide[election_year == 2002]$afd)))
check("Greens NA before 1980, PDS NA before 1990",
      all(c("gruene", "linke_pds") %in% pc) &&
        all(is.na(wide[election_year < 1980]$gruene)) && all(is.na(wide[election_year < 1990]$linke_pds)))
check("1980 Deutsche Union and 2017-2021 Die Urbane in separate columns",
      all(c("deutsche_union", "du") %in% pc) &&
        any(wide[election_year == 1980]$deutsche_union > 0, na.rm = TRUE) &&
        all(is.na(wide[election_year != 1980]$deutsche_union)) &&
        any(wide[election_year %in% c(2017, 2021)]$du > 0, na.rm = TRUE) &&
        all(is.na(wide[election_year < 2017]$du)))
# 1957 Saarland: the Christliche Volkspartei des Saarlandes stood as CSU/CVP
# against the CDU Saar; the source reports it in the CSU column.
check("CSU is a real 0 (not NA) outside Bavaria (except Saarland 1957, CSU/CVP)",
      all(wide[state != "09" & !(election_year == 1957 & state == "10")]$csu == 0, na.rm = TRUE) &&
        all(wide[election_year == 1957 & state == "10"]$csu > 0) &&
        !any(is.na(wide[election_year == 2021 & state != "09"]$csu)))

cat("\nfederal_wkr_unharm_long:\n")
check("long has 244768 rows", nrow(long) == 244768L)
check("long vote_share in [0,1]", all(long$vote_share >= -1e-9 & long$vote_share <= 1 + 1e-9, na.rm = TRUE))
check("long votes are non-negative integers", all(long$votes >= 0 & long$votes == round(long$votes), na.rm = TRUE))
check("long carries an 'other' residual row per wkr-year-stimme",
      long[party == "other", .N] == n_rows &&
        !anyDuplicated(long[party == "other", .(election_year, wkr_nr, stimme)]))
check("long and wide agree on the 2002-2025 row count kept from before (114702 / 4186)",
      long[election_year >= 2002, .N] == 114702L && wide[election_year >= 2002, .N] == 4186L)
# parties + other reconstruct valid_votes exactly in every (year,wkr,stimme)
agg <- long[, .(tot = sum(votes)), by = .(election_year, wkr_nr, stimme, valid_votes)]
check("long parties + other == valid_votes everywhere", all(agg$tot == agg$valid_votes))
# wide and long hold the same party columns, and every wide share is the long count
# over valid votes, so no party can be dropped or folded into `other` in one file only
lw <- dcast(long, election_year + wkr_nr + stimme ~ party, value.var = "votes",
            fun.aggregate = function(x) sum(x, na.rm = TRUE), fill = 0)
lp <- setdiff(names(lw), c("election_year", "wkr_nr", "stimme"))
wl <- merge(wide[, c("election_year", "wkr_nr", "stimme", "valid_votes", pc, "other"), with = FALSE],
            lw, by = c("election_year", "wkr_nr", "stimme"), suffixes = c("", "_long"))
check("wide and long: same parties and rows; share x valid_votes = long votes",
      !anyDuplicated(long[, .(election_year, wkr_nr, stimme, party)]) &&
        setequal(lp, c(pc, "other")) && nrow(wl) == nrow(wide) && nrow(lw) == nrow(wide) &&
        all(vapply(c(pc, "other"), function(p)
          all(abs(fcoalesce(wl[[p]], 0) * wl$valid_votes - wl[[paste0(p, "_long")]]) < 1e-6), logical(1))))

cat("\nwkr_2021_to_2025_crosswalk:\n")
check("299 Wahlkreise", nrow(cw) == 299L)
check("categories in {unchanged,redrawn,new}", all(cw$boundary_change %in% c("unchanged", "redrawn", "new")))
check("unchanged rows have zero eligible delta", all(cw[boundary_change == "unchanged"]$eligible_delta == 0))
check("new rows have no 2021 predecessor", all(is.na(cw[boundary_change == "new"]$prior_2021_name)))
check("matched rows have a 2021 predecessor", all(!is.na(cw[boundary_change != "new"]$prior_2021_name)))
check("category tally is 283 unchanged / 10 redrawn / 6 new",
      cw[boundary_change == "unchanged", .N] == 283 &&
        cw[boundary_change == "redrawn", .N] == 10 && cw[boundary_change == "new", .N] == 6)

cat("\nfederal_wkr_2021_on_2025 (recomputed):\n")
check("598 rows (299 x 2)", nrow(rec) == 598L)
rpc <- setdiff(names(rec)[vapply(rec, is.numeric, logical(1))], c("eligible_voters", "valid_votes", "cdu_csu"))
rss <- rec[valid_votes > 0, rowSums(as.matrix(.SD), na.rm = TRUE), .SDcols = rpc]
check("recomputed shares sum to 1.0", all(abs(rss - 1) < 1e-6))
check("boundary_change present for all", !any(is.na(rec$boundary_change)))

cat(sprintf("\nAll %d checks passed.\n", pass))
