# Bayern Gemeinderat elections 15 March 2020: votes and seats per list for every kreisangehörige Gemeinde.
# Input: A6_by_B7361C_2020.pdf, table 10. Output: tidy/bayern_2020_lists.csv (long), tidy/bayern_2020_seats.csv (GERDA columns)
library(data.table); library(stringr)
set.seed(20261216)
L <- system2("pdftotext", c("-layout", "A6_by_B7361C_2020.pdf", "-"), stdout = TRUE, stderr = FALSE)
s <- grep("10. Wahl der Gemeinderäte in den kreisangehörigen Gemeinden in Bayern 2020 nach Gemeinden", L); L <- L[s[2]:length(L)]  # s[1] is the table of contents
# Typesetting slips in the PDF: "30, 8" for "30,8", "37 1" for "37,1", and one line (Julbach) printed as "1.969,00"
L <- gsub("(\\d), (\\d)(?=\\s)", "\\1,\\2", L, perl = TRUE)
L <- gsub("(\\s{3}\\d{1,2}) (\\d)(?=\\s{4,}\\d{1,2}\\s+(\\d+|-)\\s*$)", "\\1,\\2", L, perl = TRUE)
j <- grep("\\d\\.\\d{3},00", L); L[j] <- gsub("(\\d),(\\d)0\\b", "\\1,\\2", gsub("(\\d)\\.(\\d{3})", "\\1 \\2", gsub(",00\\b", "", L[j])))
num <- function(x) as.numeric(gsub(" ", "", fifelse(x == "-", "0", x)))
N <- "(\\d{1,3}(?: \\d{3})*|-)"
tail_re <- paste0("^(.*?)\\s+", N, "\\s+(\\d{1,3},\\d|-)\\s+(\\d+|-)\\s+(\\d+|-)\\s*$")
out <- list(); hd <- list(); lk <- NA; cur <- NULL; k <- 0
for (x in L) {
  m <- str_match(x, "Landkreis (\\d{3}) "); if (!is.na(m[1])) { lk <- m[2]; next }
  if (grepl("^\\s*Landkreis zusammen|^\\s*Regierungsbezirk|zusammen\\s+\\d", x)) { cur <- NULL; next }
  h <- str_match(x, paste0("^ ?(\\d{3}) (\\S.*?)\\s{2,}", N, "\\s{2,}", N, "\\s+(.*)$"))
  if (!is.na(h[1])) {
    cur <- paste0("09", lk, h[2]); k <- 0; hd[[cur]] <- data.table(ags = cur, ags_name = h[3], eligible_voters = num(h[4]), valid_votes = num(h[5]), number_voters = NA_real_, seats_total = NA_real_); rest <- h[6]
  } else {
    if (is.null(cur)) next
    k <- k + 1
    # second line: (possible votes / used) voters invalid% ; third line: turnout seats/ women
    a <- str_match(x, paste0("^\\s*\\(\\d+ / [\\d ,]+\\)\\s+", N, "\\s+\\d{1,3},\\d(?:\\s+(.*))?$")); b <- str_match(x, "^\\s{20,}\\d{1,3},\\d\\s+(\\d+)/\\s*(?:\\d+|-)(?:\\s+(.*))?$")
    if (!is.na(a[1])) { hd[[cur]][, number_voters := num(a[2])]; rest <- a[3] } else if (!is.na(b[1])) { hd[[cur]][, seats_total := as.numeric(b[2])]; rest <- b[3] } else rest <- trimws(x)
  }
  if (is.na(rest) || !nzchar(rest)) next
  r <- str_match(rest, tail_re)
  if (!is.na(r[1])) out[[length(out) + 1]] <- data.table(ags = cur, list = trimws(r[2]), votes = num(r[3]), pct = as.numeric(sub(",", ".", sub("^-$", "0", r[4]))), seats = num(r[5]))
}
hd <- rbindlist(hd); li <- rbindlist(out)
# GERDA keeps joint lists ("CSU/Freie Wähler") in "other"; only lists named exactly after a party get a party column
map <- c(CSU = "cdu_csu", SPD = "spd", "DIE LINKE" = "linke_pds", "GRÜNE" = "gruene", AfD = "afd", PIRATEN = "piraten", FDP = "fdp", "FREIE WÄHLER" = "freie_wahler", "Die PARTEI" = "die_partei")
li[, col := fifelse(list %in% names(map), map[list], "other")]
# two lists are named after a person; their labels are replaced (Liste Gangerbauer in Postmünster is named after a place and stays)
hit <- li[, (ags == "09172114" & startsWith(list, "Liste L")) | (ags == "09275154" & startsWith(list, "Freundeskreis"))]; stopifnot(sum(hit) == 2); li[hit, list := "Wählergruppe"]
w <- dcast(li, ags ~ paste0("seats_", col), value.var = "seats", fun.aggregate = sum, fill = NA)
chk <- li[, .(votes_sum = sum(votes), seats_sum = sum(seats), n_lists = .N), by = ags]
se <- merge(merge(hd, chk, by = "ags", all.x = TRUE), w, by = "ags", all.x = TRUE)
fwrite(li, "tidy/bayern_2020_lists.csv"); fwrite(se, "tidy/bayern_2020_seats.csv")
cat(nrow(se), "Gemeinden (2056 incl. 25 kreisfreie Staedte expected = 2031);", nrow(li), "lists; dup", anyDuplicated(se$ags), "\n")
stopifnot(nrow(se) == 2031)
cat("seats sum = total:", se[, sum(seats_sum == seats_total, na.rm = TRUE)], "| votes within 3 of valid:", se[, sum(abs(votes_sum - valid_votes) <= 3, na.rm = TRUE)], "\n")
print(se[is.na(seats_total) | is.na(seats_sum) | seats_sum != seats_total | abs(votes_sum - valid_votes) > 3 | is.na(number_voters), .(ags, ags_name, valid_votes, votes_sum, seats_total, seats_sum, n_lists)], nrows = 40)
