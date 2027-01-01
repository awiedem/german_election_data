# Saarland direct elections on joint election days (2004, 2009, 2014), Sachsen mayors 2025, Sachsen council seats 2024.
# Output: tidy/saarland_direct_2004_2014.csv, tidy/sachsen_mayors_2001_2025.csv, tidy/sachsen_2024_seats.csv
library(data.table); library(readxl); library(stringr)
set.seed(20261216)
txt <- function(f) system2("pdftotext", c("-layout", shQuote(file.path("B10_sl_bulletins", f)), "-"), stdout = TRUE, stderr = FALSE)
num <- function(x) as.numeric(gsub("[^0-9]", "", x))

ags <- c("Saarbrücken" = "10041100", "Püttlingen" = "10041515", "Riegelsberg" = "10041517", "Kleinblittersdorf" = "10041514", "Neunkirchen" = "10043114",
  "Merchweiler" = "10043113", "Rehlingen-Siersburg" = "10044122", "Schmelz" = "10044114", "Saarlouis" = "10044115", "Gersheim" = "10045112", "Homburg" = "10045114",
  "Namborn" = "10046114", "Wadern" = "10042116",
  "Landkreis Merzig-Wadern" = "10042000", "Landkreis Neunkirchen" = "10043000", "Landkreis Saarlouis" = "10044000", "Saarpfalz-Kreis" = "10045000", "Regionalverband Saarbrücken" = "10041000")

## 2009 and 2014: blocks headed "Direktmandat ..."; party in column 1, votes and percent last
parse_block <- function(L, date) {
  L <- L[nzchar(trimws(L))]; st <- grep("Direktmandat", L); out <- list()
  for (i in seq_along(st)) {
    b <- L[st[i]:min(length(L), if (i < length(st)) st[i + 1] - 1 else st[i] + 14)]
    g <- function(k) { z <- grep(paste0("^\\s*", k), b, value = TRUE)[1]; num(str_match(z, "^\\s*\\S+\\s+(\\d[\\d ]*?)(\\s{2,}|\\s*$)")[, 2]) }
    j <- grep("^\\s*Gültige", b)[1]; cand <- b[(j + 1):length(b)]
    q <- str_match(cand, "^\\s*(\\S+(?: \\S+)?)\\s{2,}(.+?)\\s{2,}(\\d[\\d ]*?)\\s{2,}(\\d+,\\d)\\s*$"); q <- q[!is.na(q[, 1]), , drop = FALSE]
    out[[i]] <- data.table(unit = str_match(b[1], "(?:Direktmandat (?:in|der Landratswahl in) )(.+?):")[, 2], election_date = date, round = "hauptwahl",
      eligible_voters = g("Wahlberechtigte"), number_voters = g("Wähler"), invalid_votes = g("Ungültige"), valid_votes = g("Gültige"), party = q[, 2], votes = num(q[, 4]))
  }
  rbindlist(out)
}
t09 <- txt("SL_Einzelschrift_118_Wahlen_2009_vorlaeufig_Direktwahlen.pdf"); t09 <- t09[grep("18 Direktwahl: Regionalverbandsdirektor des", t09)[length(grep("18 Direktwahl: Regionalverbandsdirektor des", t09))]:length(t09)]
t09 <- t09[1:(grep("Bundesergebnisse", t09)[1] - 1)]
t14 <- txt("SL_Einzelschrift_126_Wahlen_2014_vorlaeufig_Direktwahlen.pdf"); s <- grep("Ergebnisse der Direktwahlen am 25.05.2014", t14); t14 <- t14[s:length(t14)]; t14 <- t14[1:(grep("Bundesergebnisse der Europawahl", t14)[1] - 1)]
d09 <- parse_block(t09, "2009-06-07"); d14 <- parse_block(t14, "2014-05-25")
d14[unit == "Homburg" & eligible_voters > 100000, unit := "Saarpfalz-Kreis"]

## 2004: final results with both rounds side by side
L <- txt("SL_Einzelschrift_113_Wahlen_2004_endgueltig.pdf"); st <- grep("^\\s+Direktwahl zum (Ober|Land)", L); st <- st[st > 5000]
names04 <- c("Saarlouis", "Landkreis Merzig-Wadern", "Landkreis Neunkirchen", "Landkreis Saarlouis", "Saarpfalz-Kreis", "Saarbrücken"); stopifnot(length(st) == 6)
d04 <- rbindlist(lapply(1:6, function(i) {
  b <- L[st[i]:(st[i] + 32)]; b <- b[1:grep("wurde gewählt", b)[1]]
  two <- function(line) { z <- str_extract_all(sub("^(\\S.*?)\\s{2,}", "", line), "\\d+(?:,\\d)?")[[1]]; z[!grepl(",", z)] }
  g <- function(k) { z <- two(grep(k, b, value = TRUE)[1]); as.numeric(z)[1:2] }
  base <- list(g("^Wahlberechtigte"), g("^Wähler/"), g("^Ungültige"), g("^Gültige"))
  cand <- b[(grep("davon entfielen", b) + 1):(length(b) - 1)]; cand <- cand[grepl("\\(", cand)]
  rbindlist(lapply(1:2, function(r) { v <- sapply(cand, function(z) as.numeric(two(z))[r]); if (all(is.na(v))) return(NULL)
    data.table(unit = names04[i], election_date = if (i == 6) c("2004-09-05", "2004-09-19")[r] else c("2004-06-13", "2004-06-27")[r], round = c("hauptwahl", "stichwahl")[r],
      eligible_voters = base[[1]][r], number_voters = base[[2]][r], invalid_votes = base[[3]][r], valid_votes = base[[4]][r], party = str_match(cand, "\\(([^)]+)\\)")[, 2], votes = v)[!is.na(votes)] }))
}))
sl <- rbindlist(list(d04, d09, d14)); sl[, unit := trimws(unit)]
# Printed "6441" Waehler for the Landkreis Neunkirchen 2004 is a misprint: valid 61232 + invalid 3169 = 64401 (54.8% turnout)
sl[unit == "Landkreis Neunkirchen" & number_voters == 6441, number_voters := 64401]
sl[, ags := ags[unit]]; stopifnot(!anyNA(sl$ags))
setorder(sl, election_date, ags, -votes)
sla <- sl[, .(ags_name = unit[1], state = "10", state_name = "Saarland", election_year = year(as.Date(election_date[1])),
  office = fifelse(substr(ags, 6, 8) == "000", "Landrat/Regionalverbandsdirektor", "Bürgermeister"), eligible_voters = eligible_voters[1], number_voters = number_voters[1],
  valid_votes = valid_votes[1], invalid_votes = invalid_votes[1], n_candidates = .N, sum_votes = sum(votes), winner_party = party[1], winner_votes = votes[1],
  flag_preliminary = election_date[1] > "2005"), by = .(ags, election_date, round)]
sla[, `:=`(turnout = number_voters / eligible_voters, winner_voteshare = winner_votes / valid_votes)]
fwrite(sla, "tidy/saarland_direct_2004_2014.csv")
cat("Saarland", nrow(sla), "rows; votes=valid", sla[, sum(sum_votes == valid_votes)], "valid+invalid=voters", sla[, sum(valid_votes + invalid_votes == number_voters)], "\n")
print(sla[, .(ags, ags_name, election_date, round, eligible_voters, number_voters, valid_votes, sum_votes, winner_party, winner_votes)])

## Sachsen mayors: same rules as 01_mayoral_unharm.R (VE = runoff needed, winner votes = largest candidate total)
a <- as.data.table(read_excel("A3_sn_buergermeisteratlas_2001-2025.xlsx", sheet = "Bürgermeisteratlas", col_types = "text"))[!is.na(ORTNR)]
sc <- paste0(1:13, "_Stimmen"); a[, winner_votes := do.call(pmax, c(lapply(.SD, function(x) suppressWarnings(as.numeric(x))), na.rm = TRUE)), .SDcols = sc]
n <- function(x) suppressWarnings(as.numeric(x))
# Party of the candidate with most votes, used for first rounds that went to a runoff (GERDA records the leader there)
vm <- as.matrix(a[, lapply(.SD, n), .SDcols = sc]); pm <- as.matrix(a[, paste0(1:13, "_WVT"), with = FALSE]); vm[is.na(vm)] <- -1
top <- max.col(vm, ties.method = "first"); a[, lead_party := pm[cbind(seq_len(.N), top)]]; a[is.na(winner_votes) | lead_party == "x", lead_party := NA]
sn <- a[, .(ags = ORTNR, ags_name = ORTNAME, state = "14", state_name = "Sachsen", election_year = n(Jahr), election_date = as.Date(KW_TERMIN, "%d.%m.%Y"),
  election_type = fifelse(KW_OB == "J", "Oberbürgermeisterwahl", "Bürgermeisterwahl", na = "Bürgermeisterwahl"), status = Status, eligible_voters = n(Wahlberechtigte), number_voters = n(`Wähler`),
  valid_votes = n(`gültige Stimmen`), invalid_votes = n(`ungültige Stimmen`), winner_party = fifelse(Status == "VE", lead_party, str_match(SIEGER, "\\(([^)]+)\\)")[, 2]), winner_votes)]
ve <- sn[status == "VE", .(ags, ve = election_date)]
# Independents are entered with their surname after EB or EV (once WV): keep the type only
sn[, winner_party := sub("^(EB|EV)[ .:].*$", "\\1", winner_party)][ags_name == "Heuersdorf" & grepl("^WV ", winner_party), winner_party := "WV"]
sn[, round := "hauptwahl"]; j <- merge(sn[status == "EE", .(ags, election_date)], ve, by = "ags", allow.cartesian = TRUE)[election_date > ve & election_date - ve < 60]
sn[j, on = .(ags, election_date), round := "stichwahl"]
sn[, `:=`(turnout = number_voters / eligible_voters, winner_voteshare = winner_votes / valid_votes)]
stopifnot(!anyDuplicated(sn[, .(ags, election_date)])); fwrite(sn, "tidy/sachsen_mayors_2001_2025.csv")
cat("Sachsen mayors", nrow(sn), "\n"); print(sn[election_year >= 2022, .N, by = .(election_year, round)])

## Sachsen Gemeinderat 2024 seats
r <- as.data.table(read_excel("A5_sn_GR24_Sitze.xlsx", sheet = "GR24_EE_KS_GE", col_names = FALSE, col_types = "text"))
h <- gsub("\\s+", " ", unlist(r[2])); r <- r[grepl("^14\\d{6}$", r[[6]])]
col <- function(k) n(r[[which(h == k)]]) ; z <- function(k) { h1 <- gsub("SZ_ ", "SZ_", h); n(r[[which(h1 == k)[1]]]) }
seats <- data.table(ags = r[[6]], ags_name = r[[7]], election_year = 2024, seats_available = n(r[[8]]), seats_total = n(r[[9]]),
  seats_cdu_csu = z("SZ_CDU"), seats_spd = z("SZ_SPD"), seats_linke_pds = z("SZ_DIE LINKE"), seats_gruene = z("SZ_GRÜNE"), seats_afd = z("SZ_AfD"), seats_piraten = z("SZ_PIRATEN"), seats_fdp = z("SZ_FDP"),
  seats_die_partei = z("SZ_Die PARTEI"), seats_bsw = z("SZ_BSW"), seats_npd_heimat = z("SZ_HEIMAT"), seats_freie_sachsen = z("SZ_FREIE SACHSEN"),
  seats_dsu = z("SZ_DSU"), seats_diebasis = z("SZ_dieBasis"), seats_bd = z("SZ_BÜNDNIS DEUTSCHLAND"), seats_volt = z("SZ_Volt"), seats_wv = z("SZ_WV insgesamt"), seats_ev = z("SZ_EV insgesamt"))
pc <- setdiff(grep("^seats_", names(seats), value = TRUE), c("seats_available", "seats_total"))
seats[, seats_sum := rowSums(.SD, na.rm = TRUE), .SDcols = pc]; fwrite(seats, "tidy/sachsen_2024_seats.csv")
cat("Sachsen seats", nrow(seats), "units; total", sum(seats$seats_total), "(published 6768); rows where parties sum to total:", seats[, sum(seats_sum == seats_total)], "\n")
