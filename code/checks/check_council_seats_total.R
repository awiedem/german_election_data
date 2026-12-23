# Checks for seats_total (council size) in the municipal datasets.
# Run after 00_council_seats_total.py and the municipal rebuild (01, 02, 03):
#   Rscript code/checks/check_council_seats_total.R
# Stops on the first failed check. Fixtures are pinned on the decisions of
# November 2026 (see data/municipal_elections/metadata/council_seats_sources.csv
# and processed/council_seats_total_disagreements.csv).

pacman::p_load(data.table, here)
here::i_am("code/checks/check_council_seats_total.R")

ok <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE)
  message("ok   ", msg)
}

u <- as.data.table(readRDS(here("data", "municipal_elections", "final", "municipal_unharm.rds")))
h21 <- as.data.table(readRDS(here("data", "municipal_elections", "final", "municipal_harm.rds")))
h25 <- as.data.table(readRDS(here("data", "municipal_elections", "final", "municipal_harm_25.rds")))
src <- fread(here("data", "municipal_elections", "metadata", "council_seats_sources.csv"))
tab <- fread(here("data", "municipal_elections", "processed", "council_seats_total.csv"),
             colClasses = list(character = c("ags", "election_date")))
tab[is.na(election_date), election_date := ""]
# Join key (as in 01): the date in Sachsen-Anhalt, where a code can hold two
# council elections in one year, the year elsewhere.
u[, date_key := fifelse(state == "15", format(election_date, "%Y-%m-%d"), "")]

# 1. Types, ranges, source column ------------------------------------------
ok(is.numeric(u$seats_total) && is.character(u$seats_total_source), "column types")
ok(all(u$seats_total[!is.na(u$seats_total)] %% 1 == 0), "seats_total is whole")
ok(all(data.table::between(u$seats_total, 1, 110) | is.na(u$seats_total)), "seats_total in 1..110")
ok(identical(is.na(u$seats_total), is.na(u$seats_total_source)), "source given iff total given")
ok(all(na.omit(u$seats_total_source) %in% src$source_id), "every source id is in the metadata")
ok(!any(src$used[match(na.omit(u$seats_total_source), src$source_id)] == "no"),
   "no value from a source marked used = no")

# 2. A council is at least as large as the seats of the named parties ---------
pcols <- setdiff(grep("^seats_", names(u), value = TRUE), c("seats_total", "seats_total_source"))
psum <- rowSums(u[, ..pcols], na.rm = TRUE)
ok(all(is.na(u$seats_total) | u$seats_total >= psum), "seats_total >= named-party seat sum")

# 3. The final file equals the processed table on every matched key -----------
ok(!anyDuplicated(u[, .(ags, election_year, date_key)]) && !anyDuplicated(tab[, .(ags, election_year, election_date)]),
   "join key unique in municipal_unharm and in the processed table")
j <- merge(u[, .(ags, election_year, date_key, seats_total, seats_total_source)],
           tab[, .(ags, election_year, date_key = election_date, t = seats_total, s = seats_total_source)],
           by = c("ags", "election_year", "date_key"))
ok(nrow(j) == sum(!is.na(u$seats_total)) && all(j$seats_total == j$t) && all(j$seats_total_source == j$s),
   "municipal_unharm matches processed/council_seats_total.csv on every key both have")
# A Sachsen-Anhalt value that matches its code and year but not the date would be lost.
miss <- tab[substr(ags, 1, 2) == "15"][!u, on = .(ags, election_year, election_date = date_key)]
ok(nrow(miss[u, on = .(ags, election_year), nomatch = NULL]) == 0,
   "no Sachsen-Anhalt value misses its row by date")

# 4. Harmonised files: only the pass-through years carry seats_total ----------
ok(all(is.na(h21[election_year != 2021, seats_total])) && all(is.na(h21[election_year != 2021, seats_total_source])),
   "municipal_harm: seats_total only in 2021")
ok(all(is.na(h25[election_year < 2025, seats_total])) && all(is.na(h25[election_year < 2025, seats_total_source])),
   "municipal_harm_25: seats_total only from 2025")
same_pass <- function(h, yrs) {
  a <- h[election_year %in% yrs, .(ags, election_year, a = seats_total, as = seats_total_source)]
  b <- u[election_year %in% yrs, .(ags, election_year, b = seats_total, bs = seats_total_source)]
  x <- merge(a, b, by = c("ags", "election_year"), all = TRUE)
  nrow(x) == nrow(a) && nrow(x) == nrow(b) && identical(x$a, x$b) && identical(x$as, x$bs)
}
ok(same_pass(h21, 2021), "municipal_harm 2021 equals municipal_unharm 2021 (keys, totals, sources, NA)")
ok(same_pass(h25, sort(unique(h25[election_year >= 2025, election_year]))),
   "municipal_harm_25 2025+ equals municipal_unharm (keys, totals, sources, NA)")

# 5. Fixtures: decided disagreements and filled gaps ------------------------
fx <- function(a, y, v, why, d = NULL) {
  sel <- u$ags == a & u$election_year == y
  if (!is.null(d)) sel <- sel & u$date_key == d
  got <- u$seats_total[sel]
  ok(length(got) == 1 && isTRUE(got == v), sprintf("%s %d %s= %d (%s)", a, y, paste0(d, " "), v, why))
}
fx("05562008", 2009, 38, "Datteln: IT.NRW 38 over Landesdatenbank 30")
fx("08128115", 2019, 20, "Tauberbischofsheim: StaLA report 20 over csv 19")
fx("15083440", 2019, 14, "Rogätz: 9 elected in May + 5 in the Nachwahl")
fx("15081030", 2009, 20, "Arendsee: the merged town's election (StaLA workbook)", "2009-12-06")
fx("15081030", 2009, 14, "Arendsee: the old town's election of 07.06.2009 (gw09dat1)", "2009-06-07")
fx("15081280", 2009, 20, "Klötze, 07.06.2009 (gw09dat1)", "2009-06-07")
fx("15081280", 2009, 28, "Klötze, 27.09.2009 (StaLA workbook)", "2009-09-27")
fx("15090535", 2015, 40, "Stendal: repeat election of 21.06.2015 (workbook sheet 2014-2015)")
ok(nrow(u[ags == "15090535" & election_year == 2014]) == 0, "Stendal has no 2014 row")
st2 <- u[state == "15", .N, by = .(ags, election_year)][N > 1]
ok(nrow(st2) == 34 && all(st2$election_year == 2009) &&
     all(!is.na(u[st2, on = .(ags, election_year), seats_total])),
   "the 34 Sachsen-Anhalt codes with two 2009 elections have seats_total in both")
fx("16063016", 1994, 6, "Diedorf/Rhön: TLS export where GERDA's copy lost the count")
fx("09162000", 2026, 80, "München 2026")
fx("16051000", 2024, 50, "Erfurt 2024 (TLS Stadtrat page)")
fx("09162000", 1990, 80, "München 1990 (contributed GENESIS file)")
fx("05913000", 2014, 94, "Dortmund 2014 (kreisfreie Stadt, Landesdatenbank)")
fx("03159016", 2016, 46, "Göttingen 2016: '-' in the report, list sum")
fx("06412000", 2026, 93, "Frankfurt am Main 2026 (GERDA's portal file)")
fx("06435014", 2026, 59, "Hanau 2026 (portal code 415000)")
fx("08212000", 1980, 65, "Karlsruhe 1980, re-determined on 14.07.1981 (the 1980 volume: 64)")
fx("08316055", 1980, 12, "Winden im Elztal 1980, re-determined on 14.07.1981 (the 1980 volume: 13)")
ok(is.na(u[ags == "07339030" & election_year == 2014, seats_total]),
   "Ingelheim 2014 left out (2025 code adds three councils)")
ok(all(is.na(u[state == "07" & election_year < 1994, seats_total])), "RP before 1994 left out")
ok(all(is.na(u[state == "14" & election_year == 2019, seats_total])), "Sachsen 2019 left out (no official source)")

# 6. Coverage pins (calibrated on the build of 2026-11-21; Sachsen-Anhalt
# 4572 -> 5265 on 2026-12-02: the 687 Gemeinden of 07.06.2009 and 6 merger
# elections of 2001-2003 added by the Sachsen-Anhalt council fix; December
# 2026: + 20 Schleswig-Holstein, + 2855 Nordrhein-Westfalen and + 3311
# Baden-Württemberg rows of the council elections before 1990; Sachsen 1439 ->
# 1857: the 418 Sachsen 2024 rows of the release of 2026-12-21) -------------
cov <- u[, .(n = sum(!is.na(seats_total))), by = state][order(state)]
pins <- c("01" = 2176, "02" = 0, "03" = 6060, "04" = 0, "05" = 5604, "06" = 3397, "07" = 13767,
          "08" = 12155, "09" = 14387, "10" = 104, "11" = 0, "12" = 1666, "13" = 2201,
          "14" = 1857, "15" = 5265, "16" = 6329)
ok(setequal(cov$state, names(pins)) && all(cov$n == pins[cov$state]), "rows with seats_total per state")

message("all council-size checks passed")
