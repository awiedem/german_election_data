# ============================================================================
# Nordrhein-Westfalen 1999-2004: the Kommunalwahlen of 12.09.1999 and 26.09.2004
# and the by-elections between them (sourced by 01 and 01b, NRW blocks)
# ============================================================================
#
# The IT.NRW workbooks start in 2009. The two files in
# data/mayoral_elections/raw/nrw/historical_1999_2004/ (README there) were
# transcribed from the final reports of the Landesamt für Datenverarbeitung und
# Statistik NRW, "Kommunalwahlen 1999 / 2004, Heft 3: Endgültige Ergebnisse"
# (Statistische Bibliothek), and checked against them in full (README):
#   * nrw_mayors_1999_2004.csv: every Bürgermeisterwahl of the kreisangehörige
#     Gemeinden (373 in 1999, 359 in 2004, 14 by-elections 2000-2003). The
#     reports print the elected person, the party and the share(s), no counts:
#     WINNER-ONLY, as for the BW StaLA report (n_candidates NA).
#   * nrw_ob_landrat_1999_2004.csv: every Oberbürgermeister- and Landratswahl,
#     per round with the counts and the round leader (153 rounds).
# No names are carried (the reports print the elected persons; GERDA's NRW
# data name only from 2009, and this addition does not change that).
#
# Rounds (mayoral_unharm convention):
#   * a Bürgermeisterwahl decided in the first round: one Hauptwahl row;
#   * one decided in a runoff: a Hauptwahl row whose winner_* stay NA (the
#     report names the elected person and their first-round share, not who led
#     the first round) and a Stichwahl row with the elected person;
#   * Vlotho 2003 (05758036): the report prints the runoff date only, so the
#     election is a runoff-only row (as the BB B VII 3-6 runoffs);
#   * OB/Landrat: one row per round, winner_* = that round's leader.
# Candidates (01b): the elected person only for the Bürgermeister (first-round
# share on the Hauptwahl side, rank only where the first round decided); for
# OB/Landrat each round's leader, the two rows of a runoff cycle linked by
# pair_key when the leader's party is the elected party (one person; the
# party labels here are distinct within a race), otherwise kept as two rows.

nrw_hist_dir <- "data/mayoral_elections/raw/nrw/historical_1999_2004"

nrw_hist_classify <- function(gemeinde) {
  # the CLAUDE.md rule of process_nrw_file(): the name column, not the AGS
  dplyr::case_when(
    grepl("^Kreis |[Kk]reis$|-Kreis|, Kreis|Städteregion|Stadtregion", gemeinde) ~ "Landratswahl",
    grepl("^Krfr\\. Stadt |^Kreisfreie Stadt ", gemeinde) ~ "Oberbürgermeisterwahl",
    TRUE ~ NA_character_
  )
}

nrw_hist_read <- function() {
  m <- data.table::fread(file.path(nrw_hist_dir, "nrw_mayors_1999_2004.csv"),
                         colClasses = list(character = c("ags", "state")),
                         encoding = "UTF-8", na.strings = c("", "NA"))
  o <- data.table::fread(file.path(nrw_hist_dir, "nrw_ob_landrat_1999_2004.csv"),
                         colClasses = list(character = c("ags", "state")),
                         encoding = "UTF-8", na.strings = c("", "NA"))
  for (d in c("date_hauptwahl", "date_stichwahl", "election_date")) m[[d]] <- as.Date(m[[d]])
  o$election_date <- as.Date(o$election_date)

  # ---- assertions: shape, codes, dates, shares, counts ----
  stopifnot(nrow(m) == 746, nrow(o) == 153,
            all(grepl("^05[0-9]{6}$", m$ags)), all(grepl("^05[0-9]{6}$", o$ags)),
            !anyDuplicated(m[, .(ags, election_date)]),
            !anyDuplicated(o[, .(ags, election_date)]),
            all(m$round %in% c("hauptwahl", "stichwahl")),
            all(o$round %in% c("hauptwahl", "stichwahl")))
  all_dates <- c(m$date_hauptwahl, m$date_stichwahl, o$election_date)
  all_dates <- all_dates[!is.na(all_dates)]
  if (any(format(all_dates, "%u") != "7")) stop("NRW 1999-2004: a date that is not a Sunday")
  # decided in the first round = absolute majority (§ 46c KWahlG NRW until 2007)
  stopifnot(all(m$elected_share_hauptwahl[m$round == "hauptwahl"] > 0.5),
            all(is.na(m$date_stichwahl[m$round == "hauptwahl"])),
            all(m$elected_share_stichwahl[m$round == "stichwahl"] > 0.5),
            # three runoffs follow a first round printed as 50,0 % (rounded down
            # from just under one half: Borgholzhausen 1999, Wesseling, Wickede 2004)
            all(m$elected_share_hauptwahl[m$round == "stichwahl"] <= 0.5, na.rm = TRUE),
            all(m$election_date == ifelse(m$round == "hauptwahl", m$date_hauptwahl, m$date_stichwahl)),
            # a runoff follows its first round by 14 days
            all(as.numeric(m$date_stichwahl - m$date_hauptwahl) == 14, na.rm = TRUE))
  # only Vlotho 2003 lacks its first-round date (the report prints the runoff only)
  stopifnot(identical(m$ags[m$round == "stichwahl" & is.na(m$date_hauptwahl)], "05758036"))
  stopifnot(all(o$number_voters <= o$eligible_voters), all(o$valid_votes <= o$number_voters),
            all(o$invalid_votes == o$number_voters - o$valid_votes),
            all(o$winner_votes <= o$valid_votes),
            all(abs(o$winner_voteshare - o$winner_votes / o$valid_votes) < 1e-9),
            all(abs(o$turnout - o$number_voters / o$eligible_voters) < 1e-9))
  # office: the name rule must agree with the file's own office column
  o$election_type <- nrw_hist_classify(o$ags_name)
  want <- c(Oberbürgermeister = "Oberbürgermeisterwahl", Landrat = "Landratswahl")[o$office]
  if (anyNA(o$election_type) || any(o$election_type != want)) {
    stop("NRW 1999-2004: office classifier disagrees with the office column")
  }
  # party totals of the reports' summary tables (1999 Tabelle 8, 2004 Tabelle 10)
  tot <- m[by_election == FALSE, .N, by = .(election_year, round, elected_party)]
  pin <- data.table::data.table(
    election_year = c(rep(1999L, 8), rep(2004L, 8)),
    round = c("hauptwahl", "hauptwahl", "hauptwahl", "stichwahl", "stichwahl", "stichwahl",
              "stichwahl", "stichwahl",
              "hauptwahl", "hauptwahl", "hauptwahl", "hauptwahl", "stichwahl", "stichwahl",
              "stichwahl", "stichwahl"),
    elected_party = c("CDU", "SPD", "Wählergruppe/Einzelbewerber", "CDU", "SPD", "GRÜNE", "FDP",
                      "Wählergruppe/Einzelbewerber",
                      "CDU", "SPD", "GRÜNE", "Wählergruppe/Einzelbewerber", "CDU", "SPD", "FDP",
                      "Wählergruppe/Einzelbewerber"),
    N_report = c(209L, 29L, 27L, 40L, 41L, 2L, 1L, 24L,
                 177L, 45L, 1L, 44L, 29L, 37L, 1L, 25L))
  chk <- merge(tot, pin, by = c("election_year", "round", "elected_party"), all = TRUE)
  if (any(is.na(chk$N) | is.na(chk$N_report) | chk$N != chk$N_report)) {
    print(chk)
    stop("NRW 1999-2004: elected mayors per party differ from the reports' summary tables")
  }
  # The reports' joint category "Wählergruppe/Einzelbewerber" is spelled as in
  # the IT.NRW workbooks from 2009 on, so the series carries one label for it
  # (party_family pins that label to NA: it mixes local lists and independents).
  joint <- "Wählergruppe/Einzelbewerber"
  m$elected_party[m$elected_party %in% joint] <- "Wählergr./Einzelbew."
  for (cl in intersect(c("winner_party", "elected_party"), names(o))) {
    o[[cl]][o[[cl]] %in% joint] <- "Wählergr./Einzelbew."
  }
  list(mayors = m, ob_lr = o)
}

# Round-level rows in the mayoral_unharm schema (01_mayoral_unharm.R).
nrw_hist_rounds <- function(h = nrw_hist_read()) {
  m <- h$mayors
  base <- function(x) x[, .(ags, ags_name, state = "05", state_name = "Nordrhein-Westfalen",
                            election_type = "Bürgermeisterwahl")]
  hw <- m[!is.na(date_hauptwahl)]
  hw_rows <- cbind(base(hw), hw[, .(
    election_date = date_hauptwahl, round = "hauptwahl",
    winner_party = ifelse(round == "hauptwahl", elected_party, NA_character_),
    winner_voteshare = ifelse(round == "hauptwahl", elected_share_hauptwahl, NA_real_))])
  sw <- m[round == "stichwahl"]
  sw_rows <- cbind(base(sw), sw[, .(
    election_date = date_stichwahl, round = "stichwahl",
    winner_party = elected_party, winner_voteshare = elected_share_stichwahl)])
  bm <- data.table::rbindlist(list(hw_rows, sw_rows))
  bm[, `:=`(eligible_voters = NA_real_, number_voters = NA_real_, valid_votes = NA_real_,
            invalid_votes = NA_real_, turnout = NA_real_, winner_votes = NA_real_)]
  o <- h$ob_lr
  ob <- o[, .(ags, ags_name, state = "05", state_name = "Nordrhein-Westfalen", election_type,
              election_date, round, eligible_voters = as.numeric(eligible_voters),
              number_voters = as.numeric(number_voters), valid_votes = as.numeric(valid_votes),
              invalid_votes = as.numeric(invalid_votes), turnout,
              winner_party, winner_votes = as.numeric(winner_votes), winner_voteshare)]
  out <- data.table::rbindlist(list(bm, ob), use.names = TRUE)
  out[, election_year := as.numeric(format(election_date, "%Y"))]
  out[order(ags, election_date)]
}

# Candidate-level long rows in the 01b schema (before standardise_candidates).
nrw_hist_candidates <- function(h = nrw_hist_read()) {
  m <- data.table::copy(h$mayors)
  m[, pk := paste0("nrwh_", ags, "_", format(election_date, "%Y%m%d"))]
  hw <- m[!is.na(date_hauptwahl), .(
    ags, ags_name, election_type = "Bürgermeisterwahl", election_date = date_hauptwahl,
    round = "hauptwahl", candidate_party = elected_party,
    candidate_votes = NA_real_, candidate_voteshare = elected_share_hauptwahl,
    # the elected person led the first round only where it decided the election
    candidate_rank = ifelse(round == "hauptwahl", 1L, NA_integer_),
    is_winner = round == "hauptwahl", pair_key = pk)]
  sw <- m[round == "stichwahl", .(
    ags, ags_name, election_type = "Bürgermeisterwahl", election_date = date_stichwahl,
    round = "stichwahl", candidate_party = elected_party,
    candidate_votes = NA_real_, candidate_voteshare = elected_share_stichwahl,
    candidate_rank = 1L, is_winner = TRUE, pair_key = pk)]
  bm <- data.table::rbindlist(list(hw, sw))
  bm[, `:=`(eligible_voters = NA_real_, number_voters = NA_real_, valid_votes = NA_real_,
            invalid_votes = NA_real_, turnout = NA_real_)]

  o <- data.table::copy(h$ob_lr)
  # cycle = the Hauptwahl and its runoff 14 days later
  o[, cycle_date := election_date]
  o[round == "stichwahl", cycle_date := election_date - 14]
  stopifnot(all(o[round == "stichwahl", paste(ags, cycle_date)] %in%
                  o[round == "hauptwahl", paste(ags, election_date)]))
  o[, decisive := round == "stichwahl" | !(paste(ags, election_date) %in%
                                             o[round == "stichwahl", paste(ags, cycle_date)])]
  # the leader of a decisive round is the elected person
  stopifnot(all(o[decisive == TRUE, winner_party == elected_party]))
  o[, pk := paste0("nrwh_", ags, "_", format(cycle_date, "%Y%m%d"))]
  # a first-round leader of another party lost the runoff: a person of their own
  o[round == "hauptwahl" & decisive == FALSE & winner_party != elected_party,
    pk := paste0(pk, "_lead")]
  # a leader linked to the runoff winner by label must carry a party's label:
  # two independents share "Wählergr./Einzelbew." and need not be one person
  stopifnot(!any(grepl("Einzelbew|Wählergr|parteilos", o[round == "hauptwahl" & decisive == FALSE &
                                                          winner_party == elected_party, winner_party])))
  ob <- o[, .(ags, ags_name, election_type, election_date, round,
              eligible_voters = as.numeric(eligible_voters), number_voters = as.numeric(number_voters),
              valid_votes = as.numeric(valid_votes), invalid_votes = as.numeric(invalid_votes),
              turnout, candidate_party = winner_party, candidate_votes = as.numeric(winner_votes),
              candidate_voteshare = winner_voteshare, candidate_rank = 1L,
              is_winner = decisive, pair_key = pk)]
  out <- data.table::rbindlist(list(bm, ob), use.names = TRUE)
  out[, `:=`(state = "05", state_name = "Nordrhein-Westfalen",
             election_year = as.numeric(format(election_date, "%Y")),
             candidate_name = NA_character_, candidate_last_name = NA_character_,
             candidate_first_name = NA_character_,
             n_candidates = NA_integer_)]
  out[order(ags, election_date)]
}
