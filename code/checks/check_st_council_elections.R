### Sachsen-Anhalt council elections in municipal_*: dates, coverage, double counting
# December 2026. Until then every Sachsen-Anhalt row took its date from a table
# with one date per state-year, so merger and repeat elections carried the date
# of the general election (98 rows of 2005-2010, Naumburg 2014, Stendal's
# repeat election of 2015 filed under 2014), and 687 of the 806 Gemeinden of
# the 07.06.2009 election were missing (the StaLA workbook keeps one election
# per Gemeinde and period). See code/municipality_elections/01_municipal_unharm.R
# (Sachsen-Anhalt section) and 00_st_2009_same_territory.R.
#
# 1. Every (code, date) of a Sachsen-Anhalt election in the raw sources is in
#    municipal_unharm exactly once, and nothing else is: workbook sheets
#    "1994" (12.06.1994), "1999" (13.06.1999), "2001-2004" and "2005-2010"
#    (own dates), "2019" (26.05.2019); gw09dat1 (07.06.2009, 806 Gemeinden);
#    gw14dat1 (own dates); the 2024 file (own dates).
# 2. election_year is the year of election_date.
# 3. The 806 rows of 07.06.2009 add up to the Land totals of gw09dat1 (3),
#    and each equals its gw09dat1 row in counts and the five parties' shares
#    and seats (3b).
# 4. Harmonised files: per year, the Land totals (electorate, voters, valid
#    votes) equal those of municipal_unharm, less the 2009 rows of territory
#    that voted twice (st_2009_same_territory.csv) (4b). 4b uses the same
#    exclusion list as the build, so 4c tests double counting without it: no
#    harmonised Gemeinde of 2005-2010 may have more than 1.3 times its 2014
#    electorate.
# 5. flag_mixed_election_date fires where a harmonised row combines elections
#    of different days (Südliches Anhalt 2009: 29.11.2009 and three Gemeinden
#    of 07.06.2009 that joined in 2010).
#
# Calibration: checks 1, 2, 3, 4a, 4b and 5 fail on the build published until
# December 2026 (4222968) and pass after the fix. 4b and 4c fail when the 52
# later 2009 elections left out of the harmonised files are added back.
#
# Usage: Rscript code/checks/check_st_council_elections.R [final_dir]

pacman::p_load(data.table, readxl, readr, here)

args <- commandArgs(trailingOnly = TRUE)
final_dir <- if (length(args) > 0) args[1] else here("data", "municipal_elections", "final")
raw <- here("data", "municipal_elections", "raw", "sachsen_anhalt")
fails <- character(0)
report <- function(name, ok, detail = "") {
  cat(sprintf("[%s] %s %s\n", if (ok) "PASS" else "FAIL", name, detail))
  if (!ok) fails <<- c(fails, name)
}

u <- as.data.table(readRDS(file.path(final_dir, "municipal_unharm.rds")))
st <- u[state == "15"]
st[, date := as.Date(election_date)]
cat("checking", final_dir, "-", nrow(st), "Sachsen-Anhalt rows in municipal_unharm\n")

# 1. Elections in the sources --------------------------------------------------
wb <- file.path(raw, "sachsen-anhalt_1994_to_2019.xlsx")
sheet <- function(s) {
  d <- as.data.table(suppressWarnings(read_excel(wb, sheet = s, .name_repair = "unique_quiet")))
  names(d) <- gsub(" ", "", names(d))
  d <- d[!is.na(suppressWarnings(as.numeric(AGS)))]
  d[, ags := sprintf("%08d", as.integer(AGS))]
  d
}
lwl <- function(f) {
  d <- as.data.table(read_delim(file.path(raw, "landeswahlleitung_gemeinderat", f), delim = ";",
                                locale = locale(encoding = "ISO-8859-1"),
                                col_types = cols(.default = col_character()), trim_ws = TRUE))
  setnames(d, trimws(names(d)))
  d
}
s0104 <- sheet("2001-2004"); s0510 <- sheet("2005-2010")
gw09 <- lwl("gw09dat1.csv"); gw14 <- lwl("gw14dat1.csv")
f24 <- as.data.table(read_delim(
  unz(here("data", "municipal_elections", "raw", "Gemeinderatswahlen-20251010T211103Z-1-001.zip"),
      "Gemeinderatswahlen/Sachsen-Anhalt/Sachsen-Anhalt_2024_Gemeinderat.csv"),
  delim = ";", locale = locale(encoding = "ISO-8859-1"), col_types = cols(.default = col_character())
))
expected <- unique(rbind(
  data.table(ags = sheet("1994")$ags, date = as.Date("1994-06-12")),
  data.table(ags = sheet("1999")$ags, date = as.Date("1999-06-13")),
  s0104[!is.na(Datum), .(ags, date = as.Date(Datum))],
  s0510[!is.na(Datum), .(ags, date = as.Date(Datum))],
  gw09[, .(ags = NR, date = as.Date(DATUM, "%d.%m.%Y"))],
  gw14[, .(ags = NR, date = as.Date(DATUM, "%d.%m.%Y"))],
  data.table(ags = sheet("2019")$ags, date = as.Date("2019-05-26")),
  f24[, .(ags = Schlüsselnummer, date = as.Date(Datum, "%d.%m.%Y"))]
))
have <- st[, .(ags, date)]
missing_rows <- fsetdiff(expected, have)
extra_rows <- fsetdiff(have, expected)
report("1a every source election is in municipal_unharm", nrow(missing_rows) == 0,
       sprintf("(%d of %d missing)", nrow(missing_rows), nrow(expected)))
if (nrow(missing_rows) > 0) print(missing_rows[, .N, by = .(year = format(date, "%Y"), date)][order(date)], nrows = 50)
report("1b no row without a source election (wrong date)", nrow(extra_rows) == 0,
       sprintf("(%d rows)", nrow(extra_rows)))
if (nrow(extra_rows) > 0) print(extra_rows[, .N, by = .(year = format(date, "%Y"), date)][order(date)], nrows = 50)
report("1c (ags, election_date) unique", !anyDuplicated(have))

# 2. Year = year of the date ------------------------------------------------------
report("2 election_year is the year of election_date",
       all(!is.na(st$date) & st$election_year == as.integer(format(st$date, "%Y"))),
       sprintf("(%d rows off or undated)", sum(is.na(st$date) | st$election_year != as.integer(format(st$date, "%Y")), na.rm = TRUE) + sum(is.na(st$date))))

# 3. Land totals of 07.06.2009 -------------------------------------------------
j <- st[date == as.Date("2009-06-07")]
tot_ok <- nrow(j) == 806 &&
  sum(j$eligible_voters) == sum(as.numeric(gw09$A)) &&
  sum(j$number_voters) == sum(as.numeric(gw09$B)) &&
  sum(j$valid_votes) == sum(as.numeric(gw09$D))
report("3 07.06.2009 rows reproduce the gw09dat1 Land totals", tot_ok,
       sprintf("(%d rows; electorate %s vs %s)", nrow(j), format(sum(j$eligible_voters), big.mark = ","),
               format(sum(as.numeric(gw09$A)), big.mark = ",")))
# row by row: counts, the five parties' shares (NA where the list did not
# stand or got no vote) and seats (0 where the list did not stand)
num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
g <- gw09[, .(ags = NR, A = num(A), B = num(B), D = num(D),
              cdu_csu = num(D01), linke_pds = num(D02), spd = num(D03), fdp = num(D04), gruene = num(D05),
              s_cdu_csu = num(S01), s_linke_pds = num(S02), s_spd = num(S03), s_fdp = num(S04), s_gruene = num(S05))]
stopifnot(!anyDuplicated(g$ags))
jg <- merge(j, g, by = "ags")
bad <- jg[, eligible_voters != A | number_voters != B | valid_votes != D]
for (p in c("cdu_csu", "linke_pds", "spd", "fdp", "gruene")) {
  share_src <- ifelse(jg[[paste0(p, ".y")]] > 0, jg[[paste0(p, ".y")]] / jg$D, NA_real_)
  share_out <- jg[[paste0(p, ".x")]]
  bad <- bad | xor(is.na(share_src), is.na(share_out)) |
    (!is.na(share_src) & !is.na(share_out) & abs(share_src - share_out) > 1e-9) |
    jg[[paste0("seats_", p)]] != jg[[paste0("s_", p)]]
}
report("3b every 07.06.2009 row equals gw09dat1 (counts, five parties' shares and seats)",
       nrow(jg) == 806 && nrow(j) == 806 && !anyDuplicated(j$ags) &&
         !any(bad, na.rm = TRUE) && !anyNA(bad),
       sprintf("(%d of 806 matched, %d differ)", nrow(jg), sum(bad | is.na(bad))))

# 4. Harmonised totals: nothing counted twice, nothing lost ----------------------
source(here("code", "municipality_elections", "st_2009_same_territory.R"))
ex <- st_2009_harm_exclusions(here("data", "municipal_elections", "metadata", "st_2009_same_territory.csv"))
ex_key <- paste(ex$ags, ex$election_date)
ex_found <- sum(paste(st$ags, st$date) %in% ex_key)
report("4a rows listed in st_2009_same_territory.csv are in municipal_unharm", ex_found == nrow(ex),
       sprintf("(%d of %d)", ex_found, nrow(ex)))
used <- st[!paste(ags, date) %in% ex_key & election_year >= 1990]
u_tot <- used[, .(e = sum(eligible_voters), v = sum(number_voters, na.rm = TRUE), g = sum(valid_votes)), by = election_year]
for (f in c("municipal_harm", "municipal_harm_25")) {
  h <- as.data.table(readRDS(file.path(final_dir, paste0(f, ".rds"))))[substr(ags, 1, 2) == "15"]
  h_tot <- h[, .(he = sum(eligible_voters), hv = sum(number_voters, na.rm = TRUE), hg = sum(valid_votes)), by = election_year]
  cmp <- merge(u_tot, h_tot, by = "election_year", all = TRUE)
  cmp[, ok := !is.na(e) & !is.na(he) & abs(he - e) < 0.5 & abs(hv - v) < 0.5 & abs(hg - g) < 0.5]
  report(sprintf("4b %s: Land totals per year equal municipal_unharm's", f), all(cmp$ok),
         sprintf("(%d of %d years off)", sum(!cmp$ok), nrow(cmp)))
  if (!all(cmp$ok)) print(cmp[ok == FALSE])
  # 4c, independent of the exclusion list: a territory counted twice roughly
  # doubles a Gemeinde's electorate. In the correct build no harmonised
  # Gemeinde of 2005-2010 has more than 1.19 times its 2014 electorate; with
  # the later 2009 elections added back (counted twice) 52 of them reach
  # 1.74-2.30.
  # baseline: the 2014 election, or its 2015 repeat (Stendal, whose 2014
  # election was annulled)
  e14 <- h[election_year %in% 2014:2015][order(election_year)][, .(e14 = eligible_voters[1]), by = ags]
  h0510 <- h[election_year %in% 2005:2010, .(ags, election_year, eligible_voters)]
  r <- merge(h0510, e14, by = "ags")
  r[, ratio := eligible_voters / e14]
  # every row of 2005-2010 needs exactly one 2014 baseline, or the test is empty
  report(sprintf("4c %s: no Gemeinde of 2005-2010 above 1.3 times its 2014 electorate", f),
         nrow(h0510) > 0 && !anyDuplicated(e14$ags) && nrow(r) == nrow(h0510) && all(r$ratio <= 1.3),
         sprintf("(%d of %d rows with a 2014 baseline; max %.2f; %d above)",
                 nrow(r), nrow(h0510), max(c(r$ratio, -Inf)), sum(r$ratio > 1.3)))
  # 5. mixed dates flagged
  sa <- h[ags == "15082377" & election_year == 2009]
  report(sprintf("5 %s: Südliches Anhalt 2009 flagged as mixing election dates", f),
         nrow(sa) == 1 && sa$flag_mixed_election_date == 1)
}

if (length(fails) > 0) stop(length(fails), " Sachsen-Anhalt council check(s) failed: ", paste(fails, collapse = "; "))
cat("all Sachsen-Anhalt council checks passed\n")
