# Saarland direct elections 1994 to January 2004: dates, unit, winner's party. No vote counts in this source.
# Input: B10_sl_bulletins/SL_Monatsheft_2004-05 (Chronologische Übersicht). Output: tidy/saarland_winners_1994_2004.csv
library(data.table); library(stringr)
set.seed(20261216)
L <- system2("pdftotext", c("-layout", "B10_sl_bulletins/SL_Monatsheft_2004-05_Zehn_Jahre_Direktwahlen.pdf", "-"), stdout = TRUE, stderr = FALSE)
q <- str_match(L, "^\\s*(\\d{2}\\.\\d{2}\\.\\d{4})\\s+(\\d{2}\\.\\d{2}\\.\\d{4})?\\s*((?:Gemeinde|Stadt|Landkreis|Saarpfalz-Kreis|Stadtverband)\\b.*?)(?:\\s{2,}(.*?))?\\s*$")
q <- as.data.table(q[!is.na(q[, 1]), 2:5]); setnames(q, c("d1", "d2", "unit", "winner"))
q[, `:=`(d1 = as.Date(d1, "%d.%m.%Y"), d2 = as.Date(d2, "%d.%m.%Y"))]; q <- q[d1 < as.Date("2004-06-01")]
q[, winner_party := str_match(winner, "\\(([^)]+)\\)")[, 2]]; q[winner_party == "Einzelb.", winner_party := "Einzelbewerber"]
g <- unique(fread("code/saarland_ags.csv", colClasses = "character"))
cl <- function(x) gsub("[^a-zäöü]", "", gsub("ß", "ss", tolower(sub("[,/(].*", "", sub("^(Gemeinde|Stadt) ", "", x)))))
q[, ags := g$ags[match(cl(unit), cl(g$ags_name))]]
q[unit %like% "^Stadtverband", ags := "10041000"]; q[unit %like% "Merzig-Wadern", ags := "10042000"]; q[unit == "Landkreis Neunkirchen", ags := "10043000"]
q[unit == "Landkreis Saarlouis", ags := "10044000"]; q[unit %like% "^Saarpfalz", ags := "10045000"]; q[unit %like% "St. Wendel" & unit %like% "Landkreis", ags := "10046000"]
q[is.na(ags) & unit %like% "Saarbrücken", ags := "10041100"]
print(q[is.na(ags) | is.na(winner_party)]); stopifnot(!anyNA(q$ags))
out <- q[, .(ags, ags_name = unit, state = "10", state_name = "Saarland", election_year = year(d1), date_hauptwahl = d1, date_stichwahl = d2,
  election_date = fifelse(is.na(d2), d1, d2), round = fifelse(is.na(d2), "hauptwahl", "stichwahl"), office = fifelse(substr(ags, 6, 8) == "000", "Landrat/Stadtverbandspräsident", "Bürgermeister"), winner_party)]
stopifnot(!anyDuplicated(out[, .(ags, election_date)])); fwrite(out, "tidy/saarland_winners_1994_2004.csv")
cat(nrow(out), "elections,", uniqueN(out$ags), "units\n"); print(out[, .N, by = office]); print(out[, .N, by = winner_party])
