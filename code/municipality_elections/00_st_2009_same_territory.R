### Sachsen-Anhalt 2009: territory that elected its council twice in one year
#
# Sachsen-Anhalt held its Gemeinderatswahl on 07.06.2009 (806 Gemeinden,
# Landeswahlleitung file gw09dat1). Between April and December 2009, 71 other
# council elections took place (StaLA workbook, sheet "2005-2010"), mostly for
# Gemeinden formed or enlarged on 01.01.2010 by the Gemeindegebietsreform.
# Where the Gemeinden that formed such a later Gemeinde had voted on
# 07.06.2009, the same territory appears twice in 2009 in municipal_unharm. That
# is right for the unharmonised file (two elections), but the harmonised files
# sum all rows of an (ags_21, election_year) and would count those voters
# twice.
#
# This script decides, per later election, which election represents its
# territory in the harmonised files and writes the evidence to
# data/municipal_elections/metadata/st_2009_same_territory.csv, which
# 02_municipal_harm.R and 03_municipal_harm_25.R read through
# st_2009_same_territory.R.
#
# Territory of a later election Y (its Gemeinde on the day the new council took
# office):
#   (a) Y's own code (a Gemeinde enlarged by incorporation keeps its code);
#   (b) every Gemeinde that Destatis lists as dissolved into Y, or recoded to
#       Y, with legal effect on or before 01.01.2010 (Gebietsänderungen 2010;
#       mergers of 02.01.2010 and later are not part of Y's late-2009 election);
#   (c) every Gemeinde that voted on 07.06.2009, is missing from the crosswalk
#       at 31.12.2009 (dissolved during 2009) and belongs to Y in 2014
#       (gw09 column "AGS 2014"). This stands in for the Destatis list of 2009,
#       which is not online.
# Coverage = electorate of Y's territory on 07.06.2009 / Y's own electorate.
#   coverage >= 0.95: the whole territory voted on 07.06.2009 -> the harmonised
#                     files use the 07.06.2009 rows and leave out Y ("june");
#   0 < coverage < 0.95: only part of it voted then -> they use Y and leave out
#                     the 07.06.2009 rows of its territory ("later");
#   coverage == 0:    none of it voted then -> they use Y ("later_only").
# The script stops if a coverage exceeds 1.05 (territory too large) or if a
# Gemeinde of 07.06.2009 falls into two later territories.

rm(list = ls())

library(pacman)
pacman::p_load(data.table, readxl, readr, here)

here::i_am("code/municipality_elections/00_st_2009_same_territory.R")

# Inputs ----------------------------------------------------------------------
gw09 <- as.data.table(read_delim(
  here("data", "municipal_elections", "raw", "sachsen_anhalt",
       "landeswahlleitung_gemeinderat", "gw09dat1.csv"),
  delim = ";", locale = locale(encoding = "ISO-8859-1"),
  col_types = cols(.default = col_character()), trim_ws = TRUE
))
setnames(gw09, trimws(names(gw09)))
gw09 <- gw09[, .(ags = NR, name = NAME, date = as.Date(DATUM, "%d.%m.%Y"),
                 eligible = as.numeric(A), ags_2014 = `AGS 2014`)]
stopifnot(nrow(gw09) == 806, !anyDuplicated(gw09$ags),
          all(gw09$date == as.Date("2009-06-07")), all(nchar(gw09$ags) == 8))

sheet <- as.data.table(read_excel(
  here("data", "municipal_elections", "raw", "sachsen_anhalt",
       "sachsen-anhalt_1994_to_2019.xlsx"),
  sheet = "2005-2010", .name_repair = "unique_quiet"
))
names(sheet) <- gsub(" ", "", names(sheet))
sheet <- sheet[!is.na(AGS) & !is.na(Datum)]
late <- sheet[format(Datum, "%Y") == "2009" & as.Date(Datum) != as.Date("2009-06-07"),
              .(late_ags = sprintf("%08d", as.integer(AGS)), late_name = Gemeindename,
                late_date = as.Date(Datum), late_eligible = as.numeric(Wahlberechtigteabsolut))]
stopifnot(nrow(late) == 71, !anyDuplicated(late$late_ags))

destatis <- as.data.table(read_excel(
  here("data", "crosswalks", "raw", "destatis_gebietsaenderungen", "gebietsaenderungen_2010.xlsx"),
  sheet = "Gebietsaenderungen 2010", col_names = FALSE, col_types = "text",
  .name_repair = "unique_quiet"
))
setnames(destatis, c("kennziffer", "einheit", "rs_old", "ags_old", "name_old", "art",
                     "flaeche", "einwohner", "rs_new", "ags_new", "name_new",
                     "date_legal", "date_stat"))
destatis <- destatis[grepl("^15[0-9]{6}$", ags_old)]
# effective dates come as Excel serials or as dd.mm.yyyy text
destatis[, date_legal := as.Date(ifelse(
  grepl("^[0-9]+$", date_legal),
  format(as.Date(suppressWarnings(as.numeric(date_legal)), origin = "1899-12-30")),
  format(as.Date(date_legal, "%d.%m.%Y"))
))]
stopifnot(!anyNA(destatis$date_legal))

cw <- fread(here("data", "crosswalks", "final", "ags_crosswalks.csv"),
            colClasses = list(character = "ags"))
cw[, ags := sprintf("%08d", as.integer(ags))]
in_cw_2009 <- unique(cw[year == 2009, ags])

# Territory of each later election ---------------------------------------------
links <- rbindlist(lapply(seq_len(nrow(late)), function(i) {
  y <- late$late_ags[i]
  by_destatis <- destatis[ags_new == y & ags_old != y &
                            grepl("1|3", art) & date_legal <= as.Date("2010-01-01"),
                          unique(ags_old)]
  dissolved_2009 <- gw09[ags_2014 == y & !ags %in% in_cw_2009 & ags != y, ags]
  rbind(
    data.table(member_ags = y, link = "own code"),
    data.table(member_ags = by_destatis, link = "Destatis 2010, effective <= 01.01.2010"),
    data.table(member_ags = setdiff(dissolved_2009, by_destatis),
               link = "voted 07.06.2009, dissolved during 2009, same AGS 2014")
  )[, late_ags := y]
}))
links <- merge(late, links, by = "late_ags")
links <- merge(links, gw09[, .(member_ags = ags, member_name_0607 = name,
                               member_eligible_0607 = eligible)],
               by = "member_ags", all.x = TRUE)
links[, member_voted_0607 := !is.na(member_eligible_0607)]

# A Gemeinde of 07.06.2009 may belong to one later territory only.
dup <- links[member_voted_0607 == TRUE, .N, by = member_ags][N > 1]
if (nrow(dup) > 0) { print(links[member_ags %in% dup$member_ags]); stop("member in two territories") }

cov <- links[, .(coverage_raw = sum(member_eligible_0607, na.rm = TRUE) / late_eligible[1],
                 n_members = .N, n_voted_0607 = sum(member_voted_0607)),
             by = late_ags]
links <- merge(links, cov, by = "late_ags")
# decide on the unrounded value; round only for the output
links[, decision := fifelse(n_voted_0607 == 0, "later_only",
                    fifelse(coverage_raw >= 0.95, "june", "later"))]
too_big <- unique(links[coverage_raw > 1.05, .(late_ags, late_name, coverage_raw)])
if (nrow(too_big) > 0) { print(too_big); stop("territory larger than the later election's electorate") }
links[, coverage := round(coverage_raw, 4)][, coverage_raw := NULL]

setcolorder(links, c("late_ags", "late_name", "late_date", "late_eligible",
                     "member_ags", "member_name_0607", "link", "member_voted_0607",
                     "member_eligible_0607", "n_members", "n_voted_0607",
                     "coverage", "decision"))
setorder(links, late_ags, -member_voted_0607, member_ags)

summary_tab <- unique(links[, .(late_ags, late_name, late_date, coverage, decision)])
print(summary_tab[, .N, by = decision])
print(summary_tab[decision != "june"][order(coverage)], nrows = 100)
stopifnot(nrow(summary_tab) == 71)

fwrite(links, here("data", "municipal_elections", "metadata", "st_2009_same_territory.csv"))
message("wrote st_2009_same_territory.csv: ", nrow(links), " rows, ",
        summary_tab[decision == "june", .N], " later elections left out of the harmonised files, ",
        links[decision == "later" & member_voted_0607 == TRUE, .N],
        " rows of 07.06.2009 left out")
