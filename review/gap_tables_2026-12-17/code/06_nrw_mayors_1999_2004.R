# NRW direct elections 1999 and 2004 (final results): mayors, Oberbuergermeister, Landraete.
# Input: OCR text (pdftotext -layout) of B839 (1999) and Heft 3 (2004), in B08_nrw_mayors/text/
# Output: tidy/nrw_mayors_1999_2004.csv (elected person's party and share, no counts), tidy/nrw_ob_landrat_1999_2004.csv (counts)
library(data.table); library(stringr)
set.seed(20261216)
rd <- function(f) gsub("\f", "", readLines(file.path("B08_nrw_mayors/text", f), encoding = "UTF-8"))
T99 <- rd("nrw_1999_final_B839.txt"); T04 <- rd("nrw_2004_final_heft3.txt")
PARTY <- "CDU|SPD|GR.NE|F\\.?D\\.?P\\.?|WGR?/EZB|WGr/E|WGr/EZB|WGR/E|PDS|UWG|FWG"
pc <- function(x) as.numeric(sub(",", ".", gsub(" ", "", x)))
cl <- function(x) gsub("[^a-zäöü]", "", gsub("ß", "ss", tolower(sub(",.*", "", x))))
key <- fread("code/nrw_ags.csv", colClasses = "character")
sect <- function(T, from, to) { a <- grep(from, T); a <- a[a > 1000][1]; b <- grep(to, T); b <- b[b > a][1]; T[a:(b - 1)] }

## Buergermeister tables: name, person, party, share round 1, share round 2
bm <- function(L) {
  q <- str_match(L, paste0("^\\s*(\\S.*?)\\s{2,}(\\S.*?)\\s+(", PARTY, ")\\s+(\\d{1,3}, ?\\d)(?:\\s+(\\d{1,3}, ?\\d))?(?:\\s+(\\d{2}\\.\\d{2}\\.\\d{4}).*)?\\s*\\S{0,2}\\s*$"))
  d <- as.data.table(q); hit <- !is.na(d$V1)
  setnames(d, c("all", "unit", "person", "party", "s1", "s2", "later")); d <- d[hit][, `:=`(s1 = pc(s1), s2 = pc(s2))]
  attr(d, "missed") <- L[!hit & grepl("\\d{1,2}, ?\\d", L)]; d
}
m99 <- bm(sect(T99, "5\\. Ergebnisse der Bürgermeisterwahlen 1999", "^\\s*6\\. Bürgermeisterwahlen nach"))
m04 <- bm(sect(T04, "^\\s*14\\. Gewählte", "15\\. Gewählte")); a04 <- bm(sect(T04, "15\\. Gewählte", "^\\s*16\\. Bürgermeisterwahlen nach"))
# by-elections between the two: the date stands in the line below the result
BY <- sect(T04, "^\\s*16\\. Bürgermeisterwahlen nach", "^\\s*17\\. Ergebnisse"); by <- as.data.table(as.list(bm(BY)))
by[, date := as.Date(str_match(grep("gewählt:", BY, value = TRUE), "(\\d{2}\\.\\d{2}\\.\\d{4})")[, 2], "%d.%m.%Y")]
# OCR slips in unit names
fix <- c("VVermelskirchen" = "Wermelskirchen", "Schwelur" = "Schwelm", "Naiver" = "Halver", "Ronnmerskirchen" = "Rommerskirchen", "Fröndenberg" = "Fröndenberg/Ruhr")
key <- rbind(key, data.table(ags = key$ags[match(cl(fix), cl(key$ags_name))], ags_name = names(fix)))
add <- function(x) { x <- copy(as.data.table(as.list(x))); x[, ags := key$ags[match(cl(unit), cl(key$ags_name))]]; stopifnot(!anyNA(x$ags), !anyDuplicated(x$ags)); x[] }
m99 <- add(m99); m04 <- add(m04); a04 <- add(a04); by <- add(by)
stopifnot(nrow(m99) == 373, nrow(a04) == 359, sum(!is.na(a04$s2)) == 92, nrow(by) == 14)
# 2004 is printed twice (by Kreis, alphabetically): the two readings have to agree
x <- merge(a04, m04, by = "ags", all = TRUE, suffixes = c("", "_k"))
cat("2004 lists: in both", x[!is.na(unit_k), .N], "of 359\n"); print(x[is.na(unit_k) | party != party_k | s1 != s1_k | !mapply(identical, s2, s2_k), .(ags, unit, party, party_k, s1, s1_k, s2, s2_k)])
norm <- function(p) { p[grepl("WG|UWG|FWG", p)] <- "Wählergruppe/Einzelbewerber"; p[grepl("^GR.NE$", p)] <- "GRÜNE"; p[grepl("^F", p) & grepl("D", p)] <- "FDP"; p }
nm <- key[!duplicated(ags)]
mk <- function(x, d1, d2) x[, .(ags, ags_name = nm$ags_name[match(ags, nm$ags)], state = "05", state_name = "Nordrhein-Westfalen", date_hauptwahl = as.Date(d1), date_stichwahl = as.Date(fifelse(is.na(s2), NA_character_, as.character(d2))),
  elected_party = norm(party), elected_share_hauptwahl = s1 / 100, elected_share_stichwahl = s2 / 100)]
by2 <- mk(by, by$date, by$date); by2[!is.na(date_stichwahl), date_hauptwahl := NA]   # Vlotho 2003: only the runoff date is printed
may <- rbind(mk(m99, "1999-09-12", "1999-09-26")[, by_election := FALSE], by2[, by_election := TRUE], mk(a04, "2004-09-26", "2004-10-10")[, by_election := FALSE])
may[, `:=`(election_date = fcoalesce(date_stichwahl, date_hauptwahl), round = fifelse(is.na(date_stichwahl), "hauptwahl", "stichwahl"), winner_voteshare = fcoalesce(elected_share_stichwahl, elected_share_hauptwahl))][, election_year := year(election_date)]
# an outright first-round win needs more than half of the votes, as does a runoff win
cat("decisive share below 50%:\n"); print(may[winner_voteshare < .5, .(ags, ags_name, election_date, elected_party, elected_share_hauptwahl, elected_share_stichwahl)]); cat("first-round share above 50% although a runoff followed:\n"); print(may[!is.na(elected_share_stichwahl) & elected_share_hauptwahl > .5, .(ags, ags_name, election_date, elected_share_hauptwahl)])
print(dcast(may[by_election == FALSE, .N, by = .(election_year, round, elected_party)], election_year + elected_party ~ round, value.var = "N", fill = 0))
fwrite(may[order(ags, election_date)], "tidy/nrw_mayors_1999_2004.csv")

## Oberbuergermeister and Landraete: blocks with counts; only the two leading candidates (or the winner) are printed
int <- function(x) as.numeric(gsub("[^0-9]", "", x))
blocks <- function(L, d1, d2) {
  st <- grep("Wahlberechtigte insgesamt", L)
  rbindlist(lapply(seq_along(st), function(i) {
    b <- L[st[i]:min(length(L), if (i < length(st)) st[i + 1] - 1 else length(L))]
    u <- L[max(1, st[i] - 4):(st[i] - 1)]; u <- tail(u[grepl("Krfr|Kreis|kreis", u) & !grepl("gewählt|Ergebnis|Verwaltungsbez", u)], 1); u <- trimws(sub("^\\s*\\d*\\s+", "", u))
    e <- grep("gewählt:", b)[1]; won <- b[e]; b <- b[1:(e - 1)]
    v <- function(x) { z <- str_extract_all(x, "\\d{1,3}(?:[.,]\\d{3})+|(?<=\\s)\\d{3}(?=\\s{4,})")[[1]]; int(z)[1:2] }
    g <- function(k) v(grep(k, b, value = TRUE)[1]); E <- g("Wahlberechtigte"); W <- g("W.hler/"); G <- g("Gültige")
    cd <- b[(grep("Gültige", b)[1] + 1):length(b)]; cd <- cd[grepl("\\d\\.\\d{3}", cd)]
    pty <- str_match(cd, "^[^0-9]*,\\s*([^,0-9]+?)\\s{2,}\\d")[, 2]; V <- t(sapply(cd, v)); wp <- str_match(won, ",\\s*([^,]+?)\\s*$")[, 2]; wd <- as.Date(str_match(won, "am (\\d{1,2}\\.\\d{1,2}\\.\\d{4})")[, 2], "%d.%m.%Y")
    two <- !is.na(E[2])
    rbindlist(lapply(if (two) 1:2 else 1, function(r) { o <- which.max(V[, r]); data.table(unit = u, round = c("hauptwahl", "stichwahl")[r],
      election_date = if (is.na(d1)) (if (two && r == 1) as.Date(NA) else wd) else as.Date(c(d1, d2)[r]), eligible_voters = E[r], number_voters = W[r], valid_votes = G[r],
      winner_party = pty[o], winner_votes = V[o, r], elected_party = wp, printed = sum(!is.na(V[, r])), printed_votes = sum(V[, r], na.rm = TRUE)) }))
  }))
}
ob <- rbind(blocks(sect(T99, "3\\.1 Wahlen der Ober", "^\\s*4\\. Oberbürgermeisterwahlen und"), "1999-09-12", "1999-09-26")[, by_election := FALSE],
  blocks(sect(T04, "^\\s*13\\. Oberbürgermeisterwahlen", "^\\s*14\\. Gewählte"), NA, NA)[, by_election := TRUE],
  blocks(sect(T04, "^\\s*11\\. Ergebnisse der Oberbürgermeisterwahlen", "^\\s*13\\. Oberbürgermeisterwahlen"), "2004-09-26", "2004-10-10")[, by_election := FALSE])
# Blocks with an independent: the label carries a digit ("WGR/EinzBew.1"), which the pattern above skips
ob[is.na(winner_party) & grepl("^WG", elected_party), winner_party := "WGR/EZB"]
ob[, `:=`(turnout = number_voters / eligible_voters, winner_voteshare = winner_votes / valid_votes)]
kr <- c(Kleve = "05154", Mettmann = "05158", Neuss = "05162", Viersen = "05166", "Viersee;" = "05166", Wesel = "05170", Aachen = "05354", Düren = "05358", Erft = "05362", "Rhein-Erft" = "05362", Euskirchen = "05366", Heinsberg = "05370",
  Oberbergischer = "05374", "Rheinisch-Bergischer" = "05378", "Rhein-Sieg" = "05382", Borken = "05554", Coesfeld = "05558", Recklinghausen = "05562", Steinfurt = "05566", Warendorf = "05570", Gütersloh = "05754", Herford = "05758",
  Höxter = "05762", Lippe = "05766", "Minden-Lübbecke" = "05770", Paderborn = "05774", "Ennepe-Ruhr" = "05954", Hochsauerland = "05958", Märkischer = "05962", Olpe = "05966", "Siegen-Wittgenstein" = "05970", Soest = "05974", Unna = "05978")
ob[, office := fifelse(grepl("Krfr", unit), "Oberbürgermeister", "Landrat")]
ob[, core := trimws(gsub("Krfr\\. Stadt |^Kreis | Kreis$|-?[Kk]reis$|^Rhein-Kreis ", "", unit))]
ob[office == "Landrat", ags := paste0(kr[core], "000")]; cs <- nm[substr(ags, 6, 8) == "000"]
ob[office == "Oberbürgermeister", ags := cs$ags[match(cl(core), cl(cs$ags_name))]]
stopifnot(!anyNA(ob$ags), !grepl("NA", ob$ags), !anyDuplicated(ob[, .(ags, round, election_date)]))
ob[, unit := gsub("Viersee;", "Viersen", unit)]
# the volume gives only the runoff date of the two by-elections with a runoff; first-round dates (both Sundays):
# Köln 3 Sep 2000 (the Sunday before Jungle World 36/2000, which reports this round with the same 47.3%), Mülheim 23 Mar 2003 (German Wikipedia, Dagmar Mühlenfeld and Mülheim local elections)
stopifnot(ob[is.na(election_date), .N] == 2); ob[is.na(election_date) & ags == "05315000", election_date := as.Date("2000-09-03")]; ob[is.na(election_date) & ags == "05117000", election_date := as.Date("2003-03-23")]; stopifnot(!anyNA(ob$election_date))
ob[, decisive := round == "stichwahl" | .N == 1, by = .(ags, by_election, yr = fifelse(by_election, 0L, year(election_date)))]
ob[, `:=`(winner_party = norm(winner_party), elected_party = norm(sub("\\s+Erneute Wahl.*", "", elected_party)))]
stopifnot(!anyNA(ob$winner_party), !anyNA(ob$elected_party))
cat("decisive round: leader = elected person's party in", ob[decisive == TRUE, sum(winner_party == elected_party)], "of", ob[decisive == TRUE, .N], "\n"); print(ob[decisive == TRUE & (winner_party != elected_party | winner_voteshare <= .5)])
cat("elected by office, year, round, party\n"); print(dcast(ob[decisive == TRUE & by_election == FALSE], office + year(election_date) + elected_party ~ round, fun.aggregate = length, value.var = "ags"))
cat("runoff votes of the two candidates differ from valid votes:\n"); print(ob[round == "stichwahl" & printed_votes != valid_votes, .(unit, election_date, valid_votes, printed_votes)])
out <- ob[order(ags, election_date), .(ags, ags_name = unit, state = "05", state_name = "Nordrhein-Westfalen", office, election_date, round, by_election, eligible_voters, number_voters, valid_votes, invalid_votes = number_voters - valid_votes, turnout, winner_party, winner_votes, winner_voteshare, elected_party)]
fwrite(out, "tidy/nrw_ob_landrat_1999_2004.csv"); cat(nrow(out), "rounds\n"); print(summary(out[, .(turnout, winner_voteshare, invalid_share = invalid_votes / number_voters)]))
cat("1999 mayors outside the 14 by-election municipalities (published: CDU 238, SPD 67, GRÜNE 2, FDP 1, Gruppen 51):\n"); print(may[election_year == 1999 & !ags %in% by$ags, .N, by = elected_party])
