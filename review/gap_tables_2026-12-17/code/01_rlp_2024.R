# RLP local elections 9 June 2024 from the Landeswahlleiter results app (JSON).
# Input:  D23_rlp_kw2024_app/   Output: tidy/rlp_2024_mayors.csv, tidy/rlp_2024_councils.csv
# Run from the staging folder. Candidate names are dropped (GERDA withholds losing candidates' names).
library(data.table); library(jsonlite)
set.seed(20261216)
root <- "D23_rlp_kw2024_app"
nz <- function(x) if (is.null(x)) NA else x
P <- as.data.table(fromJSON(file.path(root, "assets_parties.json")))
tree <- as.data.table(fromJSON(file.path(root, "assets_wahlen-vec-tree.json")))[, .(slug, name, geo_type)]
# geoId = 1 digit region + Kreis (2 digits) + VG (2) + Gemeinde (3) + 00; AGS = 07 + region + Kreis + Gemeinde
to_ags <- function(g) paste0("07", substr(g, 1, 3), substr(g, 6, 8))

# Type of list without the surname. The source also flags some entries that call themselves "Einzelbewerber" as groups.
# "Ja" is the yes option on a ballot with one candidate and says nothing about the party: set to missing
generic_label <- function(x, wg) fcase(grepl("einzelbewerb", tolower(x)), "Einzelbewerber", grepl("^(EB:)?FWG", x), "FWG",
  wg | grepl("^(EB:)?(WG|W.hlergruppe|B.rgerliste|Liste|Freie|FW) ", x), "Wählergruppe", default = "Einzelbewerber")
read_one <- function(f) {
  d <- read_json(f)
  sug <- rbindlist(lapply(d$suggestions, function(s) data.table(sid = s$id, pid = as.character(nz(s$partyId)))))
  loc <- rbindlist(lapply(d$parties, function(p) data.table(id = as.character(p$id), lname = nz(p$name), long = nz(p$longName), wg = isTRUE(p$isWaehlergruppe))), fill = TRUE)
  # Labels of independents are their surnames, alone or after "EB:" or "WG". person = label holds the candidate's own surname
  cnd <- rbindlist(lapply(d$candidates, function(p) data.table(id = as.character(nz(p$partyId)), last = nz(p$lastName))))
  if (nrow(loc)) loc[, person := mapply(function(i, lab) any(vapply(cnd$last[cnd$id %in% i], function(l) !is.na(l) && grepl(tolower(l), tolower(lab), fixed = TRUE), TRUE)), id, paste(lname, long))]
  # Two files have results without a candidate list: votes are kept, party stays missing
  if (!nrow(sug)) sug <- data.table(sid = integer(), pid = character())
  rbindlist(lapply(d$results, function(r) {
    x <- rbindlist(lapply(r$data, function(z) data.table(sid = z$suggestionId, votes = as.numeric(nz(z$absolute)),
      pct = as.numeric(nz(z$percentage)), seats = as.numeric(nz(z$seats)), winner = isTRUE(z$winner), runoff = isTRUE(z$isRunoff))))
    if (!nrow(x)) return(NULL)
    x <- merge(x, sug, by = "sid", all.x = TRUE)
    x[, party := P$name[match(pid, P$id)]]
    if (nrow(loc)) x[is.na(party), party := loc[match(pid, loc$id), fifelse(tolower(lname) == "ja", NA_character_, fifelse(person, generic_label(paste(lname, long), wg), lname))]]
    x[, `:=`(named = pid %in% P$id[!P$isWaehlergruppe], geo = r$geoId, date = substr(r$date, 1, 10), round = r$round, state_app = d$state,
      eligible_voters = nz(r$votes$total), number_voters = nz(r$votes$count), valid = nz(r$votes$valid$count), invalid = nz(r$votes$invalid$count),
      papers_valid = nz(r$papers$valid$count), valid_2019 = nz(r$papers$valid$count_last), eligible_2019 = nz(r$votes$total_last),
      seats_total = nz(r$seats$count))]
    x
  }))
}
grab <- function(type) {
  fs <- list.files(file.path(root, type), full.names = TRUE)
  x <- rbindlist(lapply(fs, read_one), fill = TRUE); x[, `:=`(type = type, ags = to_ags(geo), ags_name = tree$name[match(geo, tree$slug)])]; x
}

## Mayors: one row per municipality and round, GERDA mayoral_unharm columns
m <- grab("GD_ORTSBUERGERMEISTERWAHL")
stopifnot(m[, uniqueN(geo)] == 1715)
# Second pass: groups named after somebody else on the list and spellings that differ from the candidate entry.
# A label word that is a candidate surname anywhere in the RLP files, and is not part of a place name, makes the label generic
words <- function(x) strsplit(tolower(x), "[^[:alpha:]]+")
surn <- unique(unlist(lapply(list.files(root, "\\.json$", recursive = TRUE, full.names = TRUE), function(f) { d <- read_json(f); if (is.list(d) && !is.null(names(d))) lapply(d$candidates, function(p) tolower(nz(p$lastName))) })))
place <- unique(unlist(words(tree$name)))
generic <- c("freie", "bürger", "liste", "wähler", "gruppe", "für", "und", "wir", "stadt")
hasname <- vapply(words(m$party), function(w) any(w %in% setdiff(surn, c(place, generic)) & nchar(w) > 2), TRUE) & !m$named
m[hasname & !party %in% c("Einzelbewerber", "Wählergruppe"), party := generic_label(party, FALSE)]
# Third pass, for surnames that are also place words somewhere: "EB:...", one capitalised word alone, or group + one word that is not this municipality's name
core <- trimws(sub("^(WG|FWG|W.hlergruppe)( Dr\\.)? ", "", m$party)); one <- grepl("^[[:upper:]][[:lower:]]{3,}$", core)
own <- mapply(function(a, b) grepl(tolower(a), tolower(b), fixed = TRUE), core, m$ags_name)
grp <- grepl("^(WG|W.hlergruppe|FWG Dr\\.|FWG) ", m$party); ok <- c("Einzelbewerber", "W\u00e4hlergruppe", "B\u00fcrgerverein", "Dorfgemeinschaft", "FWG")
pl <- core %in% tree$name | vapply(words(core), function(w) any(w %in% place), TRUE)
m[!named & grepl("^EB:", party), party := generic_label(party, FALSE)]
m[!named & one & !own & !party %in% ok & (!grp | !grepl("^FWG", party) | !pl), party := generic_label(party, FALSE)]
setorder(m, ags, round, -votes)
may <- m[, .(ags_name = ags_name[1], state = "07", state_name = "Rheinland-Pfalz", election_year = 2024, election_date = date[1],
  election_type = "Ortsbürgermeisterwahl", round = fifelse(round[1] == 1, "hauptwahl", "stichwahl"),
  eligible_voters = eligible_voters[1], number_voters = number_voters[1], valid_votes = valid[1], invalid_votes = invalid[1],
  n_candidates = .N, winner_party = party[1], winner_votes = votes[1], sum_votes = sum(votes), tie_top = .N > 1 && votes[1] == votes[2],
  flag_candidate_rejected = grepl("SINGLE_CANDIDATE_NO_WIN", state_app[1]),
  flag_runoff_required = any(runoff) & round[1] == 1, flag_preliminary = grepl("PRELIM", state_app[1])), by = .(ags, rnd = round)][, rnd := NULL]
may[, `:=`(turnout = number_voters / eligible_voters, winner_voteshare = winner_votes / valid_votes)]
# 10 first rounds needed a runoff whose result is not in the app
may[, flag_runoff_result_missing := flag_runoff_required & .N == 1, by = ags]
# First rounds that went to a runoff carry the leading candidate's party, as in GERDA's other states.
# A single candidate below 50% was not elected, and a tie has no leader: no winner is recorded
may[flag_candidate_rejected == TRUE, winner_party := NA]
may[tie_top == TRUE, `:=`(winner_party = NA)]

## Councils: kreisfreie Staedte, verbandsfreie Gemeinden, Ortsgemeinden with list elections
k <- rbindlist(lapply(c("GD_GEMEINDERATSWAHL", "KS_STADTRATSWAHL", "VF_VERBANDSFREIEGEMEINDERATSWAHL"), grab), fill = TRUE)
map <- c(CDU = "cdu_csu", SPD = "spd", "DIE LINKE" = "linke_pds", "GRÜNE" = "gruene", AfD = "afd", PIRATEN = "piraten", FDP = "fdp",
  "Die PARTEI" = "die_partei", "FREIE WÄHLER" = "freie_wahler", BSW = "bsw", "III. Weg" = "iii_weg")
k[, col := fifelse(named & party %in% names(map), map[party], "other")]
k[, tot := sum(votes), by = geo]
long <- k[, .(share = sum(votes) / tot[1], seats = sum(seats)), by = .(geo, ags, col)]
id <- k[, .(ags_name = ags_name[1], state = "07", state_name = "Rhineland-Palatinate", election_year = 2024, election_date = date[1], election_type = "Gemeinderatswahl",
  eligible_voters = eligible_voters[1], number_voters = number_voters[1], valid_votes = papers_valid[1], personal_votes = valid[1], personal_votes_sum = tot[1],
  seats_total = seats_total[1], seats_sum = sum(seats), valid_2019 = valid_2019[1], eligible_2019 = eligible_2019[1],
  flag_preliminary = grepl("PRELIM", state_app[1])), by = .(geo, ags)]
w <- dcast(long, geo ~ col, value.var = c("share", "seats")); setnames(w, sub("^share_", "", names(w)))
cou <- merge(id, w, by = "geo")[, geo := NULL]; cou[, turnout := number_voters / eligible_voters]
setorder(may, ags, election_date); setorder(cou, ags)
stopifnot(!anyDuplicated(may[, .(ags, round)]), !anyDuplicated(cou$ags))
fwrite(may, "tidy/rlp_2024_mayors.csv"); fwrite(cou, "tidy/rlp_2024_councils.csv")

cat("contested rounds: votes sum to valid", may[n_candidates > 1, sum(sum_votes == valid_votes)], "of", may[n_candidates > 1, .N], "| single candidates: yes votes <= valid", may[n_candidates == 1, sum(sum_votes <= valid_votes)], "of", may[n_candidates == 1, .N], "| runoff result missing", sum(may$flag_runoff_result_missing), "| party missing", sum(is.na(may$winner_party)), "\n")
cat("mayors", nrow(may), "rows; votes sum to valid:", may[, sum(sum_votes == valid_votes, na.rm = TRUE)], "| mismatch", may[, sum(sum_votes != valid_votes, na.rm = TRUE)],
    "| valid+invalid=voters:", may[, sum(valid_votes + invalid_votes == number_voters, na.rm = TRUE)], "\n")
print(may[, .N, by = round]); print(may[, .(rejected = sum(flag_candidate_rejected), ties = sum(tie_top), prelim = sum(flag_preliminary), na_name = sum(is.na(ags_name)), single = sum(n_candidates == 1))])
cat("councils", nrow(cou), "| votes sum ok", cou[, sum(personal_votes_sum == personal_votes)], "| seats sum ok", cou[, sum(seats_sum == seats_total)], "\n")
