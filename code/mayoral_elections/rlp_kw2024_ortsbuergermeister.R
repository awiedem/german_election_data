# Rheinland-Pfalz Ortsbürgermeister (ehrenamtlich), Kommunalwahl of 9 June 2024
# and the runoffs of 23 June 2024; shared by 01_mayoral_unharm.R and
# 01b_mayoral_candidates.R.
#
# Source: the Landeswahlleiter's results app (https://rlp-kw24.wahlen.23degrees.eu/),
# mirrored to data/municipal_elections/raw/rlp/kw2024_23degrees/ and parsed by
# code/municipality_elections/00_rlp_kw2024_parse.py into the tracked, name-free
# raw/rlp/rlp_kw2024_ortsbuergermeister_public.csv (one row per Gemeinde, round
# and Wahlvorschlag). The candidates' names stay in the gitignored mirror and
# the gitignored kw2024_ortsbuergermeister_restricted.csv; GERDA publishes no
# name of an Ortsbürgermeister candidate, winners included (decision of
# 2026-12-17), so they reach neither the public files nor the restricted twin.
#
# Hauptamtliche Bürgermeister and Landräte come from the StaLA Direktwahlen
# workbooks (rlp_direktwahlen.R); the app's Ortsbürgermeister files hold none.
#
# What the parser already settled (and checks against the app's own flags):
#   * winner: a runoff decides; otherwise more than half of the valid votes;
#     a single candidate is a Ja/Nein ballot (candidate_votes = Ja, valid votes
#     = Ja + Nein) and a rejected one is never seated. A first round without a
#     majority whose runoff the app lacks, and a rejected single candidate,
#     carry flag_decisive_round_missing (the council then elects).
#   * list labels: parties by name; local lists only by type ("Einzelbewerber",
#     "Wählergruppe", "gemeinsamer Wahlvorschlag"), because their printed names
#     often name a person; none where the app prints "Ja" instead of a
#     Wahlvorschlag, or no Wahlvorschlag at all.
# Here: eligible voters withheld where the app's count is impossible (VG
# Dierdorf prints twice the electorate), and two results of 5 votes in
# Gemeinden with about 100-160 electors dropped; pins in
# data/municipal_elections/metadata/rlp_2024_withheld_counts.csv.

RLP_KW2024_OBM_FILE <- "data/mayoral_elections/raw/rlp/rlp_kw2024_ortsbuergermeister_public.csv"
RLP_KW2024_WITHHELD_FILE <- "data/municipal_elections/metadata/rlp_2024_withheld_counts.csv"
RLP_KW2024_OFFICE <- "Ehrenamtliche(r) Bürgermeister*in"

rlp_kw2024_ortsbuergermeister <- function(file = RLP_KW2024_OBM_FILE,
                                          withheld_file = RLP_KW2024_WITHHELD_FILE) {
  x <- data.table::fread(
    file, encoding = "UTF-8",
    colClasses = list(character = c("ags", "geo_id", "pair_key", "list_party_id",
                                    "list_type", "list_label"))
  )
  x <- x[!is.na(round)]   # Gemeinden without a published result
  wh <- data.table::fread(withheld_file, colClasses = list(character = "ags"),
                          encoding = "UTF-8")[election == "ortsbuergermeister"]
  r1 <- x[round == 1L, .(eligible_voters = eligible_voters[1],
                         number_voters = number_voters[1]), by = ags]
  wi <- match(wh$ags, r1$ags)
  stopifnot(
    nrow(wh) == 7, !anyNA(wi),
    r1$eligible_voters[wi] == wh$published_eligible,
    r1$number_voters[wi] == wh$published_voters
  )
  x <- x[!ags %in% wh[action == "drop_result", ags]]
  x[ags %in% wh[action == "withhold_eligible", ags], eligible_voters := NA_integer_]

  x[, `:=`(
    state = "07", state_name = "Rheinland-Pfalz",
    ags_name = unit_name,
    election_date = as.Date(election_date),
    election_year = 2024L,
    election_type = "Bürgermeisterwahl",
    office_type = RLP_KW2024_OFFICE,
    round = ifelse(round == 2L, "stichwahl", "hauptwahl"),
    turnout = number_voters / eligible_voters,
    candidate_party = data.table::fifelse(!is.na(list_label) & nzchar(list_label),
                                          list_label, NA_character_),
    is_winner = as.logical(is_winner),
    flag_decisive_round_missing = as.logical(flag_decisive_round_missing)
  )]
  x[, candidate_rank := data.table::frank(-candidate_votes, ties.method = "min"),
    by = .(ags, round)]
  # The parser rounds shares to six decimals; use the exact quotient (for a
  # Ja/Nein ballot: Ja votes over Ja + Nein).
  stopifnot(all(abs(x$candidate_voteshare - x$candidate_votes / x$valid_votes) < 1e-6))
  x[, candidate_voteshare := candidate_votes / valid_votes]

  # One cycle per Gemeinde (no repeat election in the app), at most two rounds,
  # one row per Wahlvorschlag and round, one winner per cycle unless flagged.
  cyc <- x[, .(n_win = sum(is_winner %in% TRUE),
               flag = any(flag_decisive_round_missing),
               n_round = data.table::uniqueN(round),
               dup = anyDuplicated(paste(round, pair_key)) > 0), by = ags]
  stopifnot(
    data.table::uniqueN(x$ags) == 1715 - 2,
    nrow(unique(x[, .(ags, round)])) == 1749 - 2,
    !any(cyc$dup),
    all(cyc$n_win == ifelse(cyc$flag, 0L, 1L)),
    all(is.na(x$is_winner) == x$flag_decisive_round_missing),
    all(x$election_date %in% as.Date(c("2024-06-09", "2024-06-23"))),
    all((x$round == "stichwahl") == (x$election_date == as.Date("2024-06-23"))),
    all(x$candidate_votes <= x$valid_votes),
    all(substr(x$ags, 1, 2) == "07"), all(nchar(x$ags) == 8)
  )
  x[]
}
