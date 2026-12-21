# Bayern, council elections of 15 March 2020: every list in every Gemeinde
# =============================================================================
# municipal_unharm has one column per named party and pools everything else in
# "other". In Bayern that hides most of the election: local voter groups and
# joint lists won more than half of the seats. This script writes one row per
# list, with votes and seats, for all 2,056 Gemeinden.
#
# Source: Bayerisches Landesamt fuer Statistik, Statistischer Bericht B VII 3-6/G
# 2020 (B7361C 202051), final results: table 9.1 (25 kreisfreie Staedte) and
# table 10 (2,031 kreisangehoerige Gemeinden). Download address and checksum:
# data/municipal_elections/raw/bayern/b7361c_2020/README.md. The PDF is not in
# the repository; without it the script stops and the tracked output is the
# copy to use.
#
# The parser of table 10 is by Hanno Hilbig (pull request 16, December 2026).
#
# Output: data/municipal_elections/final/municipal_lists_unharm.{rds,csv}
# Run after 01_municipal_unharm.R: the result is checked against it.
# Needs pdftotext (poppler).

pacman::p_load(data.table, stringr, here)
here::i_am("code/municipality_elections/04_municipal_lists_by_2020.R")

pdf <- here("data", "municipal_elections", "raw", "bayern", "b7361c_2020", "B7361C_202051.pdf")
if (!file.exists(pdf)) {
  stop("Source PDF missing: see data/municipal_elections/raw/bayern/b7361c_2020/README.md. ",
       "The tracked municipal_lists_unharm files are the copy to use.")
}
txt <- system2("pdftotext", c("-layout", "-enc", "UTF-8", shQuote(pdf), "-"), stdout = TRUE)
Encoding(txt) <- "UTF-8"

# Numbers print with a blank as thousands separator and "-" for zero.
num <- function(x) as.numeric(gsub(" ", "", fifelse(x == "-", "0", x)))
N <- "(\\d{1,3}(?: \\d{3})*|-)"
# one list: label, votes, share in %, seats, seats held by women
tail_re <- paste0("^(.*?)\\s+", N, "\\s+(\\d{1,3},\\d|-)\\s+(\\d+|-)\\s+(\\d+|-)\\s*$")

# table: "city" (9.1, codes of three digits = Kreis) or "town" (10, Gemeinde
# number within the Landkreis named above it)
parse_table <- function(L, table) {
  # Typesetting slips in table 10: "30, 8" for "30,8", "37 1" for "37,1", and
  # one line (Julbach) printed as "1.969,00"
  L <- gsub("(\\d), (\\d)(?=\\s)", "\\1,\\2", L, perl = TRUE)
  L <- gsub("(\\s{3}\\d{1,2}) (\\d)(?=\\s{4,}\\d{1,2}\\s+(\\d+|-)\\s*$)", "\\1,\\2", L, perl = TRUE)
  j <- grep("\\d\\.\\d{3},00", L)
  L[j] <- gsub("(\\d),(\\d)0\\b", "\\1,\\2", gsub("(\\d)\\.(\\d{3})", "\\1 \\2", gsub(",00\\b", "", L[j])))

  # second line of a Gemeinde: [(possible votes / used)] voters, invalid %
  # third line: turnout, seats/ of them women
  second <- if (table == "town") "^\\s*\\(\\d+ / [\\d ,]+\\)\\s+" else "^\\s{20,}"
  second <- paste0(second, N, "\\s+\\d{1,3},\\d(?:\\s+(.*))?$")
  third <- "^\\s{20,}\\d{1,3},\\d\\s+(\\d+)/\\s*(?:\\d+|-)(?:\\s+(.*))?$"
  regions <- "^ (Oberbayern|Niederbayern|Oberpfalz|Oberfranken|Mittelfranken|Unterfranken|Schwaben|Bayern)\\s"

  out <- list()
  hd <- list()
  lk <- NA
  cur <- NULL
  for (x in L) {
    m <- str_match(x, "Landkreis (\\d{3}) ")
    if (table == "town" && !is.na(m[1])) {
      lk <- m[2]
      next
    }
    # Landkreis, Regierungsbezirk and Land totals
    if (grepl("^\\s*Landkreis zusammen|^\\s*Regierungsbezirk|zusammen\\s+\\d", x) ||
        (table == "city" && grepl(regions, x))) {
      cur <- NULL
      next
    }
    h <- str_match(x, paste0("^ ?(\\d{3}) (\\S.*?)\\s{2,}", N, "\\s{2,}", N, "\\s+(.*)$"))
    if (!is.na(h[1])) {
      cur <- if (table == "town") paste0("09", lk, h[2]) else paste0("09", h[2], "000")
      stopifnot(is.null(hd[[cur]]))
      hd[[cur]] <- data.table(ags = cur, valid_votes = num(h[5]),
                              number_voters = NA_real_, seats_total = NA_real_)
      rest <- h[6]
    } else {
      if (is.null(cur)) next
      a <- str_match(x, second)
      b <- str_match(x, third)
      if (!is.na(b[1])) {
        hd[[cur]][, seats_total := as.numeric(b[2])]
        rest <- b[3]
      } else if (!is.na(a[1])) {
        hd[[cur]][, number_voters := num(a[2])]
        rest <- a[3]
      } else {
        rest <- trimws(x)
      }
    }
    if (is.na(rest) || !nzchar(rest)) next
    r <- str_match(rest, tail_re)
    if (!is.na(r[1])) {
      out[[length(out) + 1]] <- data.table(ags = cur, list_name = trimws(r[2]), votes = num(r[3]),
                                           pct = as.numeric(sub(",", ".", sub("^-$", "0", r[4]))),
                                           seats = num(r[5]))
    }
  }
  list(head = rbindlist(hd), lists = rbindlist(out))
}

at <- function(pattern, which) grep(pattern, txt)[which]   # 1 = table of contents
t91 <- at("9\\.1 Wahl der Stadträte in den kreisfreien Städten", 2)
t92 <- at("9\\.2 Wahl der Kreistage in den Landkreisen", 2)
t10 <- at("10\\. Wahl der Gemeinderäte in den kreisangehörigen Gemeinden in Bayern 2020 nach Gemeinden", 2)
stopifnot(!anyNA(c(t91, t92, t10)), t91 < t92, t92 < t10)
city <- parse_table(txt[t91:(t92 - 1)], "city")
town <- parse_table(txt[t10:length(txt)], "town")
hd <- rbind(city$head, town$head)
li <- rbind(city$lists, town$lists)
li[, list_nr := seq_len(.N), by = ags]
message(nrow(hd), " Gemeinden, ", nrow(li), " lists")

# Checks against the report itself: every Gemeinde once, the lists add up to
# its printed seats and (up to rounding of the weighted votes) valid ballots,
# and the printed share is the list's share.
stopifnot(
  nrow(city$head) == 25, nrow(town$head) == 2031, !anyDuplicated(hd$ags),
  !anyNA(hd), !anyNA(li), all(li$votes >= 0), all(li$seats >= 0)
)
chk <- merge(hd, li[, .(v = sum(votes), s = sum(seats)), by = ags], by = "ags", all = TRUE)
stopifnot(!anyNA(chk), chk[, all(s == seats_total)], chk[, all(abs(v - valid_votes) <= 3)])
li <- merge(li, hd[, .(ags, valid_votes)], by = "ags")
li[, vote_share := votes / valid_votes]
# Steinsfeld prints "-" instead of the shares of its two lists.
stopifnot(li[ags != "09571205", all(abs(100 * vote_share - pct) <= 0.051)], li[ags == "09571205", all(pct == 0)])

# A list gets a party only if its label is exactly the party's name. Joint
# lists ("CSU/Freie Wähler") and local groups are "other", as in municipal_unharm.
# Die PARTEI is named here; municipal_unharm leaves it in "other" for Bayern.
party_map <- c(CSU = "cdu_csu", SPD = "spd", "DIE LINKE" = "linke_pds", "GRÜNE" = "gruene",
               AfD = "afd", PIRATEN = "piraten", FDP = "fdp", "FREIE WÄHLER" = "freie_wahler",
               "Die PARTEI" = "die_partei")
li[, party := fifelse(list_name %in% names(party_map), party_map[list_name], "other")]

# State totals as printed (tables 9.1 and 1.5), ballots and seats per party.
tot <- rbind(
  data.table(city = TRUE, party = c("cdu_csu", "gruene", "freie_wahler", "afd", "spd", "fdp"),
             v = c(384406, 312393, 13879, 65860, 284497, 46376), s = c(343, 208, 28, 58, 218, 40)),
  data.table(city = FALSE, party = c("cdu_csu", "gruene", "freie_wahler", "afd", "spd", "fdp",
                                     "linke_pds", "die_partei"),
             v = c(1294875, 367882, 91917, 28887, 515126, 47485, 7171, 2074),
             s = c(8189, 1741, 562, 103, 2922, 205, 30, 8))
)
got <- li[, .(v = sum(votes), s = sum(seats)), by = .(city = substr(ags, 6, 8) == "000", party)]
stopifnot(
  nrow(fsetdiff(tot, got, all = TRUE)) == 0,
  got[city == TRUE, sum(v) == 1393786 && sum(s) == 1172],
  got[city == FALSE, sum(v) == 4515223 && sum(s) == 31780]
)

# Three labels consist of a private person's name ("Liste ..."). They are
# replaced (decision of Vincent Heddesheimer, 17 December 2026). Pinned on the
# list's votes and seats, not on the label, so that no name stands here.
named <- data.table(ags = c("09172114", "09275154", "09277139"), list_nr = c(8L, 8L, 4L),
                    votes = c(848, 404, 191), seats = c(3, 1, 2))
hit <- li[named, on = .(ags, list_nr, votes, seats), which = TRUE]
stopifnot(!anyNA(hit), length(hit) == nrow(named), all(li$party[hit] == "other"))
li[, flag_list_name_replaced := 0L]
li[hit, `:=`(list_name = "Wählergruppe", flag_list_name_replaced = 1L)]

# Checks against municipal_unharm: same Gemeinden, same ballots, same council
# size, and the same share and seats for every party it names.
mu <- as.data.table(readRDS(here("data", "municipal_elections", "final", "municipal_unharm.rds")))
mu <- mu[state == "09" & election_year == 2020]
stopifnot(setequal(mu$ags, hd$ags))
cmp <- merge(mu, hd, by = "ags", suffixes = c("", "_rep"))
stopifnot(cmp[, all(valid_votes == valid_votes_rep)], cmp[, all(seats_total == seats_total_rep)])
# number_voters differs in two Gemeinden, where GERDA keeps its source's count
# (Amorbach 1,865 against 1,869 here, Oberschwarzach 916 against 917; decision
# of Vincent Heddesheimer, 17 December 2026).
stopifnot(identical(
  cmp[number_voters != number_voters_rep][order(ags), as.numeric(c(number_voters, number_voters_rep))],
  c(1865, 916, 1869, 917)
), setequal(cmp[number_voters != number_voters_rep, ags], c("09676112", "09678164")))
for (p in setdiff(unname(party_map), "die_partei")) {
  z <- merge(mu[, .(ags, share = get(p), seats_gerda = as.numeric(get(paste0("seats_", p))))],
             li[party == p, .(v = sum(vote_share), s = sum(seats)), by = ags], by = "ags", all = TRUE)
  stopifnot(z[, all(is.na(share) == is.na(v))], z[!is.na(v), all(abs(share - v) < 1e-9)],
            identical(z$seats_gerda, z$s))
}

out <- merge(li, mu[, .(ags, election_year, election_date, ags_name, state_name, state)], by = "ags")
setorder(out, ags, list_nr)
out <- out[, .(ags, election_year, election_date, ags_name, state_name, state, list_nr, list_name,
               party, votes, vote_share, seats, flag_list_name_replaced)]
out[, list_name := enc2utf8(list_name)]
stopifnot(!anyDuplicated(out[, .(ags, election_year, list_nr)]), !anyNA(out), nrow(out) == nrow(li))

saveRDS(tibble::as_tibble(out), here("data", "municipal_elections", "final", "municipal_lists_unharm.rds"))
fwrite(out, here("data", "municipal_elections", "final", "municipal_lists_unharm.csv"))
message("written: ", nrow(out), " lists; ", sum(out$seats), " seats, ",
        sum(out$seats[out$party == "other"]), " of them outside the named parties")
