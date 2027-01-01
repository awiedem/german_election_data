# Berlin and Mecklenburg-Vorpommern state elections, 20 September 2026 (final). Counts, not shares.
# Output: tidy/berlin_agh_2026.csv (Bezirk and Land), tidy/mv_ltw_2026_gemeinden.csv (Gemeinden + postal rows)
library(data.table); library(readxl)
set.seed(20261216)
n <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))
f <- "A1_berlin_agh_bvv_2026.xlsx"
be <- rbindlist(lapply(c("AGH_W1", "AGH_W2"), function(s) {
  x <- as.data.table(read_excel(f, sheet = s, col_types = "text")); p <- names(x)[19:ncol(x)]
  x <- melt(x, id.vars = names(x)[1:18], measure.vars = p, variable.name = "party", value.name = "votes", variable.factor = FALSE)
  setnames(x, c("Bezirksnummer", "Bezirksname", "Wahlberechtigte insgesamt", "Wählende", "Gültige Stimmen", "Ungültige Stimmen"), c("bez", "bezirk", "elig", "voters", "valid", "invalid"))
  x[, stimme := if (s == "AGH_W1") "erst" else "zweit"][, .(stimme, Adresse, bez, bezirk, elig = n(elig), voters = n(voters), valid = n(valid), invalid = n(invalid), party, votes = n(votes))]
}))
u <- unique(be[, .(stimme, Adresse, bez, bezirk, elig, voters, valid, invalid)])
hd <- u[, .(eligible_voters = sum(elig, na.rm = TRUE), number_voters = sum(voters), valid_votes = sum(valid), invalid_votes = sum(invalid)), by = .(stimme, bez, bezirk)]
# Direct candidates without a party are columns headed with their surname, after the last party ("DIE FRAUEN"): summed as Einzelbewerber
w1 <- names(read_excel(f, sheet = "AGH_W1", n_max = 0)); indep <- w1[(match("DIE FRAUEN", w1) + 1):length(w1)]; stopifnot(length(indep) == 11)
be[party %in% indep, party := "Einzelbewerber"]
v <- be[, .(votes = sum(votes, na.rm = TRUE)), by = .(stimme, bez, party)]
w <- merge(hd, dcast(v, stimme + bez ~ party, value.var = "votes"), by = c("stimme", "bez"))
land <- w[, lapply(.SD, sum, na.rm = TRUE), by = stimme, .SDcols = setdiff(names(w), c("stimme", "bez", "bezirk"))][, `:=`(bez = "00", bezirk = "Berlin")]
w <- rbind(land, w, use.names = TRUE); setcolorder(w, c("stimme", "bez", "bezirk")); fwrite(w, "tidy/berlin_agh_2026.csv")
print(land[, 1:13]); pc <- setdiff(names(w), c("stimme", "bez", "bezirk", "eligible_voters", "number_voters", "valid_votes", "invalid_votes"))
cat("Berlin rows where party votes sum to valid:", sum(rowSums(w[, ..pc], na.rm = TRUE) == w$valid_votes), "of", nrow(w), "\n")

rd <- function(f) { L <- iconv(readLines(f), "latin1", "UTF-8"); s <- grep("^Berechnungsdatum", L); fread(text = L[s:length(L)], sep = ";", colClasses = "character", header = TRUE) }
g <- rd("A2_mv_l_gemeinden.csv"); wk <- rd("A2_mv_l_wahlkreise.csv"); cat(names(wk)[1:14], sep = " | "); cat("\n")
g <- g[Ausgabe == "A"]; pm <- names(g)[17:ncol(g)]; cnt <- c("Wahlberechtigte", "Wähler", "Ungültige Stimmen", "Gültige Stimmen", pm); g[, (cnt) := lapply(.SD, n), .SDcols = cnt]
g[, flag_postal_row := substr(Gemeinde, 6, 6) == "7" & Wahlberechtigte %in% c(0, NA)]
setnames(g, c("Gemeinde", "Gemeindename", "Erst-/Zweitstimme", "Wahlberechtigte", "Wähler", "Ungültige Stimmen", "Gültige Stimmen"), c("ags", "ags_name", "stimme", "eligible_voters", "number_voters", "invalid_votes", "valid_votes"))
g[, stimme := c("1" = "erst", "2" = "zweit")[stimme]]
fwrite(g[, c("stimme", "ags", "ags_name", "Amt", "Amtsname", "flag_postal_row", "eligible_voters", "number_voters", "valid_votes", "invalid_votes", pm), with = FALSE], "tidy/mv_ltw_2026_gemeinden.csv")
print(g[, .(rows = .N, elig = sum(eligible_voters, na.rm = TRUE), voters = sum(number_voters), valid = sum(valid_votes), SPD = sum(SPD, na.rm = TRUE), AfD = sum(AfD, na.rm = TRUE), CDU = sum(CDU, na.rm = TRUE)), by = .(stimme, flag_postal_row)])
cat("MV party sums ok:", sum(rowSums(g[, ..pm], na.rm = TRUE) == g$valid_votes), "of", nrow(g), "\n"); print(tail(wk[, 1:17], 4))
