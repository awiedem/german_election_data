###################################
###### German Kommunalwahlen ######
###################################

# Florian Sichart
# Last update: Dezember 2025 (Maurice Baudet von Gersdorff)

########## PREPARATION ----
rm(list = ls())
gc()

library(pacman)
pacman::p_load(
  janitor,
  writexl,
  readr,
  stringr,
  tidyverse,
  grid,
  gridExtra,
  tidyverse,
  broom,
  tidyr,
  data.table,
  readxl,
  dplyr,
  stringi,
  conflicted
)

conflict_prefer_all("dplyr")

# https://github.com/seligerf/Imputation-of-missing-location-information-for-worldwide-patent-data
# https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/OTTBDX
# https://www.nature.com/articles/s41597-019-0264-6

# Set WD
setwd(here::here("data/municipal_elections"))

options(scipen = 999)

# Far-right parties besides the AfD (NPD, renamed "Die Heimat"/HEIMAT in 2023 --
# one party, one column; FREIE SACHSEN; Der III. Weg) are broken out as
# abs_/gew_/sitze_NPD_HEIMAT, _FREIE_SACHSEN and _III_WEG wherever a source
# names the party. Year blocks without them get NA via fill = TRUE in the
# per-state merges.
#
# Some prepared "summary" sheets kept a minor party's column but lost its
# header (it reads as "...N"). src_label_col() finds the column in the source
# sheet the summary was cut from, by that sheet's own header; same_cols() then
# proves the position: every row of the prepared sheet must reappear in the
# source with identical values in the given columns (source columns shifted
# by `offset` where the summary inserted or dropped a column).
src_label_col <- function(src, label, rows = 1:12, first = FALSE) {
  rows <- rows[rows <= nrow(src)]
  hit <- which(vapply(seq_along(src), function(j) {
    any(trimws(as.character(src[[j]][rows])) == label, na.rm = TRUE)
  }, logical(1)))
  if (first && length(hit) > 1) hit <- hit[1]
  if (length(hit) != 1) stop("header '", label, "' found in ", length(hit), " columns")
  hit
}
same_cols <- function(prepared, src, pos, offset = 0L) {
  key <- function(d, j) {
    do.call(paste, c(lapply(j, function(k) {
      x <- suppressWarnings(as.numeric(as.character(d[[k]])))
      # element-wise (format() would give the whole column one digit count);
      # 0 and empty count as equal, as sources print "-" for zero
      ifelse(is.na(x) | x == 0, "0", as.character(round(x, 6)))
    }), sep = "|"))
  }
  all(key(prepared, pos) %in% key(src, pos + offset))
}


########## DATA PROCESSING ----
######### BAYERN ----

# The Bayern raw files have two columns named for the Linke, DIELINKE and
# DIELINKE2. Only DIELINKE2 is DIE LINKE. The column DIELINKE (filled in 2014
# and 2020 for Hof, Feucht and Roth only) holds the votes of DIE FRANKEN: the
# Landesamt's report B7361C 2020 prints the same counts for that list (Hof 280,
# Feucht 365, Roth 293), and its party table (bayern_all_parties.xlsx) has no
# such Linke votes in 2014 or 2020. Until December 2026 the two columns were
# added up. DIE FRANKEN now stays in "other". A file that fills DIELINKE
# anywhere else stops the run.
by_linke_total <- function(x_franken, x_linke, gemeinde) {
  x_franken <- suppressWarnings(as.numeric(x_franken))
  # "Bayern", Regierungsbezirk and Landkreis rows add up the three towns
  ok <- is.na(x_franken) | grepl("^(Hof |Feucht(,|$)|Roth, St|Bayern|Oberfranken|Mittelfranken)|\\(Lkr\\)", gemeinde)
  stopifnot(all(ok))
  suppressWarnings(as.numeric(x_linke))
}

#### Load election data ----
bayern_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/bayern/bayern_all_parties_copy.xlsx",
  sheet = "master"
))

bayern_kommunalwahlen_waehler <- as.data.table(read_excel(
  "raw/bayern/bayern_waehler_1996-2020.xlsx",
  sheet = "overall"
))
bayern_kommunalwahlen_gueltige <- as.data.table(read_excel(
  "raw/bayern/bayern_gueltige_1996-2020.xlsx",
  sheet = "master"
))

bayern_kommunalwahlen_data <- merge(
  bayern_kommunalwahlen_data,
  bayern_kommunalwahlen_waehler,
  by = "AGS",
  all.x = TRUE
)
bayern_kommunalwahlen_data <- merge(
  bayern_kommunalwahlen_data,
  bayern_kommunalwahlen_gueltige,
  by = "AGS",
  all.x = TRUE
)


###### Bayern 1990 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_1990 <- data.table(read_excel(
  "raw/bayern/bayern_1990new.xlsx",
  sheet = "results"
))
bayern_waehler_data_1990 <- data.table(read_excel(
  "raw/bayern/bayern_waehler_1990.xlsx",
  sheet = "results"
)) %>%
  filter(nchar(AGS) == 8)

# LK for Staedte
bayern_kreiswahlen_data_1990 <- data.table(read_excel(
  "raw/bayern/bayern_1990_krfr_staedte.xlsx",
  sheet = "results"
))
bayern_kreiswahlen_data_1990_abgegebene <- data.table(read_excel(
  "raw/bayern/bayern_1990_staedte_abgegebene.xlsx",
  sheet = "results"
))
bayern_kreiswahlen_data_1990_wahlberechtigte <- data.table(read_excel(
  "raw/bayern/bayern_1990_staedte_wahlberechtigte.xlsx",
  sheet = "results"
))

bayern_kreiswahlen_data_1990_sub <- bayern_kreiswahlen_data_1990 %>%
  left_join(
    select(bayern_kreiswahlen_data_1990_abgegebene, -Name),
    by = join_by(ags == ags)
  ) %>%
  left_join(
    select(bayern_kreiswahlen_data_1990_wahlberechtigte, -name),
    by = join_by(ags == ags)
  )

#### Recoding ----
# Create new dataframe ----
bayern_1990_kommunalwahlen_data_sub <- NA
bayern_1990_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_1990 %>%
  filter(nchar(AGS) == 8) %>%
  filter(!Gemeinde == "Gemeindefreie Gebiete") %>%
  filter(!is.na(Insgesamt)) %>%
  left_join(bayern_waehler_data_1990, by = join_by(AGS == AGS))

# Creating non-existing variables ----
bayern_1990_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_1990_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_1990_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_1990_kommunalwahlen_data_sub[, election_year := "1990"]
bayern_1990_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_1990_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_1990_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_1990_kommunalwahlen_data_sub$AGS_8dig <- bayern_1990_kommunalwahlen_data_sub$AGS
bayern_1990_kommunalwahlen_data_sub$Gebietsname <- bayern_1990_kommunalwahlen_data_sub$Gemeinde
bayern_1990_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_1990_kommunalwahlen_data_sub$Wahlberechtigte
bayern_1990_kommunalwahlen_data_sub$Wähler <- bayern_1990_kommunalwahlen_data_sub$Wähler
bayern_1990_kommunalwahlen_data_sub$GültigeStimmen <- bayern_1990_kommunalwahlen_data_sub$Insgesamt


bayern_1990_kommunalwahlen_data_sub$abs_CDU <- bayern_1990_kommunalwahlen_data_sub$CSU
bayern_1990_kommunalwahlen_data_sub$abs_SPD <- bayern_1990_kommunalwahlen_data_sub$SDP
bayern_1990_kommunalwahlen_data_sub$abs_DIELINKE <- bayern_1990_kommunalwahlen_data_sub$LINKE
bayern_1990_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_1990_kommunalwahlen_data_sub$Gruene
bayern_1990_kommunalwahlen_data_sub$abs_AfD <- NA
bayern_1990_kommunalwahlen_data_sub$abs_PIRATEN <- NA
bayern_1990_kommunalwahlen_data_sub$abs_FDP <- bayern_1990_kommunalwahlen_data_sub$FDP
bayern_1990_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_1990_kommunalwahlen_data_sub$FW
bayern_1990_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_1990_kommunalwahlen_data_sub$GW
bayern_1990_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_1990_kommunalwahlen_data_sub$WG

bayern_1990_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_1990_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_1990_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_1990_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_1990_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_1990_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_1990_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_1990_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_1990_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_1990_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_1990_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_1990_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_1990_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_1990_kommunalwahlen_data_sub <- bayern_1990_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_1990_kommunalwahlen_data_sub <-
  bayern_1990_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_1990_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_1990_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_1990_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Bayern 1990 Kreiswahlen ----
# LK for Staedte
bayern_kreiswahlen_data_1990 <- data.table(read_excel(
  "raw/bayern/bayern_1990_krfr_staedte.xlsx",
  sheet = "results"
))
bayern_kreiswahlen_data_1990_abgegebene <- data.table(read_excel(
  "raw/bayern/bayern_1990_staedte_abgegebene.xlsx",
  sheet = "results"
))
bayern_kreiswahlen_data_1990_wahlberechtigte <- data.table(read_excel(
  "raw/bayern/bayern_1990_staedte_wahlberechtigte.xlsx",
  sheet = "results"
))

bayern_1990_kreiswahlen_data_sub <- bayern_kreiswahlen_data_1990 %>%
  left_join(
    select(bayern_kreiswahlen_data_1990_abgegebene, -Name),
    by = join_by(ags == ags)
  ) %>%
  left_join(
    select(bayern_kreiswahlen_data_1990_wahlberechtigte, -name),
    by = join_by(ags == ags)
  )

#### Recoding ----
# Create new dataframe ----
bayern_1990_kreiswahlen_data_sub <- bayern_1990_kreiswahlen_data_sub %>%
  filter(grepl("(Krfr.St)", name) | grepl("Landeshauptstadt", name)) %>%
  mutate(
    ags = paste0("0", ags, "000")
  )

# Creating non-existing variables ----
bayern_1990_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_1990_kreiswahlen_data_sub[, Bundesland := "Bayern"]
bayern_1990_kreiswahlen_data_sub[, Gebietsname := ""]
bayern_1990_kreiswahlen_data_sub[, election_year := "1990"]
bayern_1990_kreiswahlen_data_sub[, election_type := "Kreiswahlen"]
bayern_1990_kreiswahlen_data_sub[, IDIRB := ""]
bayern_1990_kreiswahlen_data_sub[, IDBA := ""]


# Renaming existing variables ----
bayern_1990_kreiswahlen_data_sub$AGS_8dig <- bayern_1990_kreiswahlen_data_sub$ags
bayern_1990_kreiswahlen_data_sub$Gebietsname <- bayern_1990_kreiswahlen_data_sub$name
bayern_1990_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_1990_kreiswahlen_data_sub$Wahlberechtigte
bayern_1990_kreiswahlen_data_sub$Wähler <- bayern_1990_kreiswahlen_data_sub$Wähler
bayern_1990_kreiswahlen_data_sub$GültigeStimmen <- bayern_1990_kreiswahlen_data_sub$gueltigeStimmen


bayern_1990_kreiswahlen_data_sub$abs_CDU <- bayern_1990_kreiswahlen_data_sub$CSU
bayern_1990_kreiswahlen_data_sub$abs_SPD <- bayern_1990_kreiswahlen_data_sub$SPD
bayern_1990_kreiswahlen_data_sub$abs_DIELINKE <- bayern_1990_kreiswahlen_data_sub$LINKE
bayern_1990_kreiswahlen_data_sub$abs_GRÜNE <- bayern_1990_kreiswahlen_data_sub$Gruene
bayern_1990_kreiswahlen_data_sub$abs_AfD <- NA
bayern_1990_kreiswahlen_data_sub$abs_PIRATEN <- NA
bayern_1990_kreiswahlen_data_sub$abs_FDP <- bayern_1990_kreiswahlen_data_sub$FDP
bayern_1990_kreiswahlen_data_sub$abs_FREIEWÄHLER <- bayern_1990_kreiswahlen_data_sub$FW
bayern_1990_kreiswahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_1990_kreiswahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_1990_kreiswahlen_data_sub$abs_Wählergruppen <- bayern_1990_kreiswahlen_data_sub$Wählergruppen

bayern_1990_kreiswahlen_data_sub$gew_CDU <- NA
bayern_1990_kreiswahlen_data_sub$gew_SPD <- NA
bayern_1990_kreiswahlen_data_sub$gew_DIELINKE <- NA
bayern_1990_kreiswahlen_data_sub$gew_GRÜNE <- NA
bayern_1990_kreiswahlen_data_sub$gew_AfD <- NA
bayern_1990_kreiswahlen_data_sub$gew_PIRATEN <- NA
bayern_1990_kreiswahlen_data_sub$gew_FDP <- NA
bayern_1990_kreiswahlen_data_sub$gew_DiePARTEI <- NA
bayern_1990_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_1990_kreiswahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_1990_kreiswahlen_data_sub$gew_Wählergruppen <- NA

bayern_1990_kreiswahlen_data_sub$sitze_CDU <- NA
bayern_1990_kreiswahlen_data_sub$sitze_SPD <- NA
bayern_1990_kreiswahlen_data_sub$sitze_DIELINKE <- NA
bayern_1990_kreiswahlen_data_sub$sitze_GRÜNE <- NA
bayern_1990_kreiswahlen_data_sub$sitze_AfD <- NA
bayern_1990_kreiswahlen_data_sub$sitze_PIRATEN <- NA
bayern_1990_kreiswahlen_data_sub$sitze_FDP <- NA
bayern_1990_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_1990_kreiswahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_1990_kreiswahlen_data_sub$sitze_Wählergruppen <- NA
# NPD has its own column in the kreisfreie-Städte file (not in the Gemeinde file)
bayern_1990_kreiswahlen_data_sub$abs_NPD_HEIMAT <- bayern_1990_kreiswahlen_data_sub$`Nationaldemokratische Partei Deutschlands (NPD)`
bayern_1990_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
bayern_1990_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
bayern_1990_kreiswahlen_data_sub <- bayern_1990_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_1990_kreiswahlen_data_sub <-
  bayern_1990_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_1990_kreiswahlen_data_sub$Turnout <- as.numeric(
  bayern_1990_kreiswahlen_data_sub$Wähler
) /
  as.numeric(bayern_1990_kreiswahlen_data_sub$Wahlberechtigteinsgesamt)

###### Bayern 1996 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_1996 <- data.table(read_excel(
  "raw/bayern/bayern_1996new.xlsx",
  sheet = "results"
))


#### Recoding ----
# Create new dataframe ----
bayern_1996_kommunalwahlen_data_sub <- NA
bayern_1996_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_1996


# Creating non-existing variables ----
bayern_1996_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_1996_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_1996_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_1996_kommunalwahlen_data_sub[, election_year := "1996"]
bayern_1996_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_1996_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_1996_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_1996_kommunalwahlen_data_sub$AGS_8dig <- bayern_1996_kommunalwahlen_data_sub$AGS
bayern_1996_kommunalwahlen_data_sub$Gebietsname <- bayern_1996_kommunalwahlen_data_sub$Gemeinde
bayern_1996_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_1996_kommunalwahlen_data_sub$Wahlberechtigte
bayern_1996_kommunalwahlen_data_sub$Wähler <- bayern_1996_kommunalwahlen_data_sub$Waehler
bayern_1996_kommunalwahlen_data_sub$GültigeStimmen <- bayern_1996_kommunalwahlen_data_sub$Insgesamt


bayern_1996_kommunalwahlen_data_sub$abs_CDU <- bayern_1996_kommunalwahlen_data_sub$CSU
bayern_1996_kommunalwahlen_data_sub$abs_SPD <- bayern_1996_kommunalwahlen_data_sub$SDP
bayern_1996_kommunalwahlen_data_sub$abs_DIELINKE <- bayern_1996_kommunalwahlen_data_sub$DIELINKE
bayern_1996_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_1996_kommunalwahlen_data_sub$GRUENE
bayern_1996_kommunalwahlen_data_sub$abs_AfD <- bayern_1996_kommunalwahlen_data_sub$AfD
bayern_1996_kommunalwahlen_data_sub$abs_PIRATEN <- bayern_1996_kommunalwahlen_data_sub$PIRATEN
bayern_1996_kommunalwahlen_data_sub$abs_FDP <- bayern_1996_kommunalwahlen_data_sub$FDP
bayern_1996_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_1996_kommunalwahlen_data_sub$FW
bayern_1996_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_1996_kommunalwahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_1996_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_1996_kommunalwahlen_data_sub$`Wählergruppen`

bayern_1996_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_1996_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_1996_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_1996_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_1996_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_1996_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_1996_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_1996_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_1996_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_1996_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_1996_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_1996_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_1996_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_1996_kommunalwahlen_data_sub <- bayern_1996_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_1996_kommunalwahlen_data_sub <-
  bayern_1996_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_1996_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_1996_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_1996_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### Bayern 2002 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_2002 <- data.table(read_excel(
  "raw/bayern/bayern_2002new.xlsx",
  sheet = "results"
))

#### Recoding ----
# Create new dataframe ----
bayern_2002_kommunalwahlen_data_sub <- NA
bayern_2002_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_2002


# Creating non-existing variables ----
bayern_2002_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_2002_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_2002_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_2002_kommunalwahlen_data_sub[, election_year := "2002"]
bayern_2002_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_2002_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_2002_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_2002_kommunalwahlen_data_sub$AGS_8dig <- bayern_2002_kommunalwahlen_data_sub$AGS
bayern_2002_kommunalwahlen_data_sub$Gebietsname <- bayern_2002_kommunalwahlen_data_sub$Gemeinde
bayern_2002_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_2002_kommunalwahlen_data_sub$Wahlberechtigte
bayern_2002_kommunalwahlen_data_sub$Wähler <- bayern_2002_kommunalwahlen_data_sub$Waehler
bayern_2002_kommunalwahlen_data_sub$GültigeStimmen <- bayern_2002_kommunalwahlen_data_sub$Insgesamt


bayern_2002_kommunalwahlen_data_sub$abs_CDU <- bayern_2002_kommunalwahlen_data_sub$CSU
bayern_2002_kommunalwahlen_data_sub$abs_SPD <- bayern_2002_kommunalwahlen_data_sub$SDP
bayern_2002_kommunalwahlen_data_sub$abs_DIELINKE <- by_linke_total(
  bayern_2002_kommunalwahlen_data_sub$DIELINKE,
  bayern_2002_kommunalwahlen_data_sub$DIELINKE2,
  bayern_2002_kommunalwahlen_data_sub$Gemeinde
)
bayern_2002_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_2002_kommunalwahlen_data_sub$GRUENE
bayern_2002_kommunalwahlen_data_sub$abs_AfD <- bayern_2002_kommunalwahlen_data_sub$AfD
bayern_2002_kommunalwahlen_data_sub$abs_PIRATEN <- bayern_2002_kommunalwahlen_data_sub$PIRATEN
bayern_2002_kommunalwahlen_data_sub$abs_FDP <- bayern_2002_kommunalwahlen_data_sub$FDP
bayern_2002_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_2002_kommunalwahlen_data_sub$FW
bayern_2002_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_2002_kommunalwahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_2002_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_2002_kommunalwahlen_data_sub$`Wählergruppen`

bayern_2002_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_2002_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_2002_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_2002_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_2002_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_2002_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_2002_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_2002_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_2002_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_2002_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_2002_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_2002_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_2002_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_2002_kommunalwahlen_data_sub <- bayern_2002_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_2002_kommunalwahlen_data_sub <-
  bayern_2002_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_2002_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_2002_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_2002_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Bayern 2008 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_2008 <- data.table(read_excel(
  "raw/bayern/bayern_2008new.xlsx",
  sheet = "results"
))

#### Recoding ----
# Create new dataframe ----
bayern_2008_kommunalwahlen_data_sub <- NA
bayern_2008_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_2008


# Creating non-existing variables ----
bayern_2008_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_2008_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_2008_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_2008_kommunalwahlen_data_sub[, election_year := "2008"]
bayern_2008_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_2008_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_2008_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_2008_kommunalwahlen_data_sub$AGS_8dig <- bayern_2008_kommunalwahlen_data_sub$AGS
bayern_2008_kommunalwahlen_data_sub$Gebietsname <- bayern_2008_kommunalwahlen_data_sub$Gemeinde
bayern_2008_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_2008_kommunalwahlen_data_sub$Wahlberechtigte
bayern_2008_kommunalwahlen_data_sub$Wähler <- bayern_2008_kommunalwahlen_data_sub$Waehler
bayern_2008_kommunalwahlen_data_sub$GültigeStimmen <- bayern_2008_kommunalwahlen_data_sub$Insgesamt


bayern_2008_kommunalwahlen_data_sub$abs_CDU <- bayern_2008_kommunalwahlen_data_sub$CSU
bayern_2008_kommunalwahlen_data_sub$abs_SPD <- bayern_2008_kommunalwahlen_data_sub$SDP
bayern_2008_kommunalwahlen_data_sub$abs_DIELINKE <- by_linke_total(
  bayern_2008_kommunalwahlen_data_sub$DIELINKE,
  bayern_2008_kommunalwahlen_data_sub$DIELINKE2,
  bayern_2008_kommunalwahlen_data_sub$Gemeinde
)
bayern_2008_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_2008_kommunalwahlen_data_sub$GRUENE
bayern_2008_kommunalwahlen_data_sub$abs_AfD <- bayern_2008_kommunalwahlen_data_sub$AfD
bayern_2008_kommunalwahlen_data_sub$abs_PIRATEN <- bayern_2008_kommunalwahlen_data_sub$PIRATEN
bayern_2008_kommunalwahlen_data_sub$abs_FDP <- bayern_2008_kommunalwahlen_data_sub$FDP
bayern_2008_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_2008_kommunalwahlen_data_sub$FW
bayern_2008_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_2008_kommunalwahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_2008_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_2008_kommunalwahlen_data_sub$`Wählergruppen`

bayern_2008_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_2008_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_2008_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_2008_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_2008_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_2008_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_2008_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_2008_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_2008_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_2008_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_2008_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_2008_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_2008_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_2008_kommunalwahlen_data_sub <- bayern_2008_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_2008_kommunalwahlen_data_sub <-
  bayern_2008_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_2008_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_2008_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_2008_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Bayern 2014 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_2014 <- data.table(read_excel(
  "raw/bayern/bayern_2014new.xlsx",
  sheet = "results"
))

#### Recoding ----
# Create new dataframe ----
bayern_2014_kommunalwahlen_data_sub <- NA
bayern_2014_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_2014


# Creating non-existing variables ----
bayern_2014_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_2014_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_2014_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_2014_kommunalwahlen_data_sub[, election_year := "2014"]
bayern_2014_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_2014_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_2014_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_2014_kommunalwahlen_data_sub$AGS_8dig <- bayern_2014_kommunalwahlen_data_sub$AGS
bayern_2014_kommunalwahlen_data_sub$Gebietsname <- bayern_2014_kommunalwahlen_data_sub$Gemeinde
bayern_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_2014_kommunalwahlen_data_sub$Wahlberechtigte
bayern_2014_kommunalwahlen_data_sub$Wähler <- bayern_2014_kommunalwahlen_data_sub$Waehler
bayern_2014_kommunalwahlen_data_sub$GültigeStimmen <- bayern_2014_kommunalwahlen_data_sub$Insgesamt


bayern_2014_kommunalwahlen_data_sub$abs_CDU <- bayern_2014_kommunalwahlen_data_sub$CSU
bayern_2014_kommunalwahlen_data_sub$abs_SPD <- bayern_2014_kommunalwahlen_data_sub$SDP
bayern_2014_kommunalwahlen_data_sub$abs_DIELINKE <- by_linke_total(
  bayern_2014_kommunalwahlen_data_sub$DIELINKE,
  bayern_2014_kommunalwahlen_data_sub$DIELINKE2,
  bayern_2014_kommunalwahlen_data_sub$Gemeinde
)
bayern_2014_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_2014_kommunalwahlen_data_sub$GRUENE
bayern_2014_kommunalwahlen_data_sub$abs_AfD <- bayern_2014_kommunalwahlen_data_sub$AfD
bayern_2014_kommunalwahlen_data_sub$abs_PIRATEN <- bayern_2014_kommunalwahlen_data_sub$PIRATEN
bayern_2014_kommunalwahlen_data_sub$abs_FDP <- bayern_2014_kommunalwahlen_data_sub$FDP
bayern_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_2014_kommunalwahlen_data_sub$FW
bayern_2014_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_2014_kommunalwahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_2014_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_2014_kommunalwahlen_data_sub$`Wählergruppen`

bayern_2014_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_2014_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_2014_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_2014_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_2014_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_2014_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_2014_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_2014_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_2014_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_2014_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_2014_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_2014_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_2014_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_2014_kommunalwahlen_data_sub <- bayern_2014_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_2014_kommunalwahlen_data_sub <-
  bayern_2014_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_2014_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_2014_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Bayern 2020 Gemeinderatswahlen ----
bayern_kommunalwahlen_data_2020 <- data.table(read_excel(
  "raw/bayern/bayern_2020new.xlsx",
  sheet = "results"
))

#### Recoding ----
# Create new dataframe ----
bayern_2020_kommunalwahlen_data_sub <- NA
bayern_2020_kommunalwahlen_data_sub <- bayern_kommunalwahlen_data_2020


# Creating non-existing variables ----
bayern_2020_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bayern_2020_kommunalwahlen_data_sub[, Bundesland := "Bayern"]
bayern_2020_kommunalwahlen_data_sub[, Gebietsname := ""]
bayern_2020_kommunalwahlen_data_sub[, election_year := "2020"]
bayern_2020_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
bayern_2020_kommunalwahlen_data_sub[, IDIRB := ""]
bayern_2020_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
bayern_2020_kommunalwahlen_data_sub$AGS_8dig <- bayern_2020_kommunalwahlen_data_sub$AGS
bayern_2020_kommunalwahlen_data_sub$Gebietsname <- bayern_2020_kommunalwahlen_data_sub$Gemeinde
bayern_2020_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- bayern_2020_kommunalwahlen_data_sub$Wahlberechtigte
bayern_2020_kommunalwahlen_data_sub$Wähler <- bayern_2020_kommunalwahlen_data_sub$Waehler
bayern_2020_kommunalwahlen_data_sub$GültigeStimmen <- bayern_2020_kommunalwahlen_data_sub$Insgesamt


bayern_2020_kommunalwahlen_data_sub$abs_CDU <- bayern_2020_kommunalwahlen_data_sub$CSU
bayern_2020_kommunalwahlen_data_sub$abs_SPD <- bayern_2020_kommunalwahlen_data_sub$SDP
bayern_2020_kommunalwahlen_data_sub$abs_DIELINKE <- by_linke_total(
  bayern_2020_kommunalwahlen_data_sub$DIELINKE,
  bayern_2020_kommunalwahlen_data_sub$DIELINKE2,
  bayern_2020_kommunalwahlen_data_sub$Gemeinde
)
bayern_2020_kommunalwahlen_data_sub$abs_GRÜNE <- bayern_2020_kommunalwahlen_data_sub$GRUENE
bayern_2020_kommunalwahlen_data_sub$abs_AfD <- bayern_2020_kommunalwahlen_data_sub$AfD
bayern_2020_kommunalwahlen_data_sub$abs_PIRATEN <- bayern_2020_kommunalwahlen_data_sub$PIRATEN
bayern_2020_kommunalwahlen_data_sub$abs_FDP <- bayern_2020_kommunalwahlen_data_sub$FDP
bayern_2020_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- bayern_2020_kommunalwahlen_data_sub$FW
bayern_2020_kommunalwahlen_data_sub$abs_Gemeinsame_Wahlvorschläge <- bayern_2020_kommunalwahlen_data_sub$`Gemeinsame Wahlvorschläge`
bayern_2020_kommunalwahlen_data_sub$abs_Wählergruppen <- bayern_2020_kommunalwahlen_data_sub$`Wählergruppen`

bayern_2020_kommunalwahlen_data_sub$gew_CDU <- NA
bayern_2020_kommunalwahlen_data_sub$gew_SPD <- NA
bayern_2020_kommunalwahlen_data_sub$gew_DIELINKE <- NA
bayern_2020_kommunalwahlen_data_sub$gew_GRÜNE <- NA
bayern_2020_kommunalwahlen_data_sub$gew_AfD <- NA
bayern_2020_kommunalwahlen_data_sub$gew_PIRATEN <- NA
bayern_2020_kommunalwahlen_data_sub$gew_FDP <- NA
bayern_2020_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
bayern_2020_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
bayern_2020_kommunalwahlen_data_sub$gew_Gemeinsame_Wahlvorschläge <- NA
bayern_2020_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

bayern_2020_kommunalwahlen_data_sub$sitze_CDU <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_SPD <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_AfD <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_FDP <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_Gemeinsame_Wahlvorschläge <- NA
bayern_2020_kommunalwahlen_data_sub$sitze_Wählergruppen <- NA

# Creating new dataframe with selected vars ----
bayern_2020_kommunalwahlen_data_sub <- bayern_2020_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bayern_2020_kommunalwahlen_data_sub <-
  bayern_2020_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bayern_2020_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_2020_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_2020_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### Bayern 2026 Gemeinderatswahlen ----
# Abschließende Ergebnisse of the 8 March 2026 Gemeinde-/Stadtratswahlen from
# GENESIS-Online Bayern statistic 14431 (published 17.06.2026, PM160), pulled
# as Flat-File-CSV exports into raw/bayern/genesis_2026/ (see the README there;
# the site geo-blocks non-German IPs, and the 48-Wahlvorschlag tables had to be
# pulled in three 16-party batches under the anonymous size limit).
#
# MEASURE NOTE: GENESIS exposes the 2026 wave (anonymously) only as GEWICHTETE
# Stimmen (ballot-equivalent votes; table 14431-003r), not the cumulative
# absolute votes of the 1996-2020 series (table 14431-004 pins 5 Stichtage and
# needs a registered login). Party SHARES are unaffected — gewichtete Stimmen
# sum exactly to the gültige Stimmzettel (asserted below), so prop_ = gew/total
# matches the abs/GültigeStimmen construction — but the LEVEL of abs_*/
# GültigeStimmen for 2026 is ballots, not cumulative votes. The gewichtete
# votes are stored in BOTH abs_ and gew_ slots: the downstream zero->NA logic
# keys on abs_ (an all-NA abs_ would wipe every 2026 prop via ifelse(abs==0)).
# "Ohne Wahlvorschlag" (write-ins, WAEHLGRUPPE-OW) is NOT folded into
# Wählergruppen; like all unlisted lists it stays inside GültigeStimmen and
# thus in prop_other. Kreisfreie Städte come as 5-digit "(Krfr.St)" rows
# (AGS + "000"), mirroring the earlier years.
by26_dir <- "raw/bayern/genesis_2026"
by26_read <- function(f) {
  x <- fread(file.path(by26_dir, f), sep = ";", encoding = "Latin-1",
             colClasses = "character")
  # keep the 8-digit GEMEIN rows only: kreisfreie Städte are present there too
  # (09161000 ...), so the 5-digit Kreis-level rows would only duplicate them
  x <- x[`1_variable_code` == "GEMEIN" & nchar(`1_variable_attribute_code`) == 8 &
           value_unit == "Anzahl"]
  x[, AGS_8dig := `1_variable_attribute_code`]
  x[, val := suppressWarnings(as.numeric(sub(",", ".", value, fixed = TRUE)))]
  x
}
by26_gew <- rbindlist(lapply(
  paste0("by2026_gemeinderat_gewichtete_batch", 1:3, ".csv"), by26_read))
by26_sitze <- rbindlist(lapply(
  paste0("by2026_gemeinderat_sitze_batch", 1:3, ".csv"), by26_read))
by26_turn <- by26_read("by2026_gemeinderat_turnout.csv")
by26_stz <- by26_read("by2026_gemeinderat_stimmzettel.csv")

by26_party_map <- c(CSU = "CDU", SPD = "SPD", DIELINKE = "DIELINKE",
                    GRUENE = "GRÜNE", AFD = "AfD", PIRATEN = "PIRATEN",
                    FDP = "FDP", FREIEWAEHLER = "FREIEWÄHLER",
                    GEMWAHLVOR = "Gemeinsame_Wahlvorschläge",
                    WAEHLERGRUPPEN = "Wählergruppen",
                    # code NPD, label "Die Heimat (HEIMAT)"; "-" in every
                    # Gemeinde in 2026, so it is flagged 0 -> NA throughout
                    NPD = "NPD_HEIMAT")

by26_wide <- function(long, prefix) {
  # the Insgesamt rows carry an EMPTY PARTG2 code (label "Insgesamt" only)
  long[, pcode := ifelse(`2_variable_attribute_code` == "" &
                           `2_variable_attribute_label` == "Insgesamt",
                         "INSGESAMT", `2_variable_attribute_code`)]
  # each party batch file repeats the Insgesamt rows -> dedupe before casting
  long <- unique(long, by = c("AGS_8dig", "pcode"))
  d <- dcast(long[pcode %in% c(names(by26_party_map), "INSGESAMT")],
             AGS_8dig + `1_variable_attribute_label` ~ pcode,
             value.var = "val")
  missing_cols <- setdiff(c(names(by26_party_map), "INSGESAMT"), names(d))
  for (mc in missing_cols) d[, (mc) := NA_real_]
  setnames(d, "1_variable_attribute_label", "Gebietsname")
  setnames(d, names(by26_party_map), paste0(prefix, by26_party_map))
  setnames(d, "INSGESAMT", paste0(prefix, "Insgesamt"))
  d
}
by26 <- merge(
  by26_wide(by26_gew, "gew26_"),
  by26_wide(by26_sitze, "sitze26_")[, !"Gebietsname"],
  by = "AGS_8dig", all = TRUE
)
by26 <- merge(by26, dcast(by26_turn[`value_variable_code` %in% c("WSBER1", "WAEHLR")],
                          AGS_8dig ~ value_variable_code, value.var = "val"),
              by = "AGS_8dig", all.x = TRUE)
by26 <- merge(by26, dcast(by26_stz[`value_variable_code` == "STIZ02"],
                          AGS_8dig ~ value_variable_code, value.var = "val"),
              by = "AGS_8dig", all.x = TRUE)

# drop units without a Gemeinderat election (gemeindefreie Gebiete etc.)
by26 <- by26[!is.na(gew26_Insgesamt)]

# integrity: gewichtete Stimmen must sum exactly to the gültigen Stimmzettel
stopifnot(all(abs(by26$gew26_Insgesamt - by26$STIZ02) < 1, na.rm = TRUE))

bayern_2026_kommunalwahlen_data_sub <- data.table(
  AGS_8dig = by26$AGS_8dig,
  Bundesland = "Bayern",
  Gebietsname = by26$Gebietsname,
  election_year = "2026",
  election_type = "Kommunalwahlen",
  IDIRB = "",
  IDBA = ""
)
bayern_2026_kommunalwahlen_data_sub[, Wahlberechtigteinsgesamt := by26$WSBER1]
bayern_2026_kommunalwahlen_data_sub[, `Wähler` := by26$WAEHLR]
bayern_2026_kommunalwahlen_data_sub[, `GültigeStimmen` := by26$gew26_Insgesamt]
for (p in unname(by26_party_map)) {
  bayern_2026_kommunalwahlen_data_sub[, (paste0("abs_", p)) := by26[[paste0("gew26_", p)]]]
  bayern_2026_kommunalwahlen_data_sub[, (paste0("gew_", p)) := by26[[paste0("gew26_", p)]]]
  bayern_2026_kommunalwahlen_data_sub[, (paste0("sitze_", p)) := by26[[paste0("sitze26_", p)]]]
}
# "-" sentinels (party did not stand) arrive as NA -> 0, so the shared
# zero->NA machinery flags them exactly like the earlier Bayern years
abs_cols_26 <- paste0("abs_", unname(by26_party_map))
for (cc in c(abs_cols_26, paste0("gew_", unname(by26_party_map)),
             paste0("sitze_", unname(by26_party_map)))) {
  bayern_2026_kommunalwahlen_data_sub[is.na(get(cc)), (cc) := 0]
}

bayern_2026_kommunalwahlen_data_sub <-
  bayern_2026_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

bayern_2026_kommunalwahlen_data_sub$Turnout <- as.numeric(
  bayern_2026_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(bayern_2026_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

# align column order with the other Bayern year blocks for rbind (plus the
# NPD/HEIMAT columns, which the 1996-2020 files do not carry)
bayern_2026_kommunalwahlen_data_sub <- as.data.table(
  bayern_2026_kommunalwahlen_data_sub
)[, c(names(bayern_2020_kommunalwahlen_data_sub),
      "abs_NPD_HEIMAT", "gew_NPD_HEIMAT", "sitze_NPD_HEIMAT", "prop_NPD_HEIMAT"),
  with = FALSE]

cat("Bayern 2026:", nrow(bayern_2026_kommunalwahlen_data_sub),
    "Gemeinden (incl. kreisfreie Städte) from GENESIS 14431\n")

####### Merge files and save overall output for Bayern ----
# Merge (fill = TRUE: only 1990 kreisfreie Städte and 2026 carry NPD_HEIMAT)
bayern_kommunalwahlen <- rbindlist(list(
  bayern_1990_kommunalwahlen_data_sub,
  bayern_1990_kreiswahlen_data_sub,
  bayern_1996_kommunalwahlen_data_sub,
  bayern_2002_kommunalwahlen_data_sub,
  bayern_2008_kommunalwahlen_data_sub,
  bayern_2014_kommunalwahlen_data_sub,
  bayern_2020_kommunalwahlen_data_sub,
  bayern_2026_kommunalwahlen_data_sub
), use.names = TRUE, fill = TRUE)

# Replace INF at Turnout
bayern_kommunalwahlen[bayern_kommunalwahlen == "-"] <- NA


# Fix AGS
bayern_kommunalwahlen <- bayern_kommunalwahlen %>%
  filter(nchar(AGS_8dig) > 3) %>%
  mutate(
    AGS_8dig = case_when(
      nchar(AGS_8dig) == 5 ~ paste0(AGS_8dig, "000"),
      TRUE ~ AGS_8dig
    )
  )


# Filter out Gemeindefreie Gebiete and Landkreise
bayern_kommunalwahlen <- bayern_kommunalwahlen %>%
  filter(!Gebietsname == "Gemeindefreie Gebiete", !grepl("(Lkr)", Gebietsname))

# ----
######### THUERINGEN ----
# Mehrheitswahl ----
# Gemeinden with no or only one admissible list elect their council by majority
# vote: voters pick individual candidates, some of whom carry a party label.
# The TLS originals mark them in a column "Mehr-heits-wahl"; in the prepared
# workbooks it lost its header (1994/2004 "...5", 1999 "Column1", 2009-2019
# "...6"). Each column was checked against the originals' header and Gemeinde
# list (October 2026); the counts below pin it. The flag feeds the
# majority-vote rule in the final merge (party shares and seats NA).
th_mw_flag <- function(dt, col, expected) {
  v <- dt[[col, exact = TRUE]]
  stopifnot(
    !is.null(v),
    all(is.na(v) | tolower(trimws(v)) == "x"),
    sum(!is.na(v)) == expected
  )
  as.integer(!is.na(v))
}

###### Thueringen 1994 Gemeinderatswahlen ----
#### Load election data ----
thueringen_1994_kommunalwahlen_data <- as.data.table(read_csv(
  "raw/thueringen/thueringen_1999.csv"
))

thueringen_1994_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_1994.xlsx",
  sheet = "thueringen_1994"
))
thueringen_1994_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_1994_sitze.xlsx",
  sheet = "thueringen_1994_sitze"
))
names(thueringen_1994_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_1994_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_1994_kommunalwahlen_data <- merge(
  thueringen_1994_kommunalwahlen_data,
  thueringen_1994_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_1994_kommunalwahlen_data[
  thueringen_1994_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_1994_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_1994_kommunalwahlen_data),
  fixed(" "),
  ""
)


#### Recoding ----
# Create new dataframe ----
thueringen_1994_kommunalwahlen_data_sub <- thueringen_1994_kommunalwahlen_data

names(thueringen_1994_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_1994_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_1994_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_1994_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_1994_kommunalwahlen_data_sub[, election_year := "1994"]
thueringen_1994_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_1994_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_1994_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_1994_kommunalwahlen_data_sub$AGS_8dig <- thueringen_1994_kommunalwahlen_data_sub$Gemeinde
# Gebietsname comes from the SITZE file, not the votes file: in every TH votes
# xlsx the Gemeindename column is shifted relative to its own Gemeinde (AGS)
# column, so it names the wrong municipality (it matches ags_crosswalks for only
# 5-15% of rows, vs 96-99% for the sitze file). The Gemeinde code - and hence all
# vote data - is correct; only the name column was wrong. Fixture: 2019 Gemeinde
# 70029 is "Ilmenau, Stadt", not "Osthausen-Wuelfershausen".
thueringen_1994_kommunalwahlen_data_sub$Gebietsname <- thueringen_1994_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_1994_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$Waehler
)
thueringen_1994_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_1994_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$CDU
)
thueringen_1994_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_CDU
)

thueringen_1994_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$SPD
)
thueringen_1994_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_SPD
)

thueringen_1994_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$PDS
)
thueringen_1994_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_1994_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$GRE
)
thueringen_1994_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_1994_kommunalwahlen_data_sub$abs_AfD <- NA
thueringen_1994_kommunalwahlen_data_sub$abs_AfD <- NA

thueringen_1994_kommunalwahlen_data_sub$abs_PIRATEN <- NA
thueringen_1994_kommunalwahlen_data_sub$abs_PIRATEN <- NA

thueringen_1994_kommunalwahlen_data_sub$abs_DiePARTEI <- NA


thueringen_1994_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$FDP
)
thueringen_1994_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_FDP
)

thueringen_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_1994_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_1994_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$abs_Wählergruppen
)


thueringen_1994_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_1994_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_1994_kommunalwahlen_data_sub$sitze_CDU <- thueringen_1994_kommunalwahlen_data_sub$CDU_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_SPD <- thueringen_1994_kommunalwahlen_data_sub$SPD_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_1994_kommunalwahlen_data_sub$PDS_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_1994_kommunalwahlen_data_sub$GRE_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_AfD <- NA
thueringen_1994_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_1994_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_1994_kommunalwahlen_data_sub$sitze_FDP <- thueringen_1994_kommunalwahlen_data_sub$FDP_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_1994_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_1994_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_1994_kommunalwahlen_data_sub$Waehlergruppen_sitze
# NPD: own column in both the votes and the seats file (empty until 2004)
thueringen_1994_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_1994_kommunalwahlen_data_sub$NPD)
thueringen_1994_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_1994_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_1994_kommunalwahlen_data_sub$NPD_sitze

# Creating new dataframe with selected vars ----
thueringen_1994_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_1994_kommunalwahlen_data_sub, "...5", 284L
)]

thueringen_1994_kommunalwahlen_data_sub <- thueringen_1994_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

thueringen_1994_kommunalwahlen_data_sub[
  thueringen_1994_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_1994_kommunalwahlen_data_sub <-
  thueringen_1994_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_1994_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_1994_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Thueringen 1999 Gemeinderatswahlen ----
#### Load election data ----
thueringen_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_1999.xlsx",
  sheet = "thueringen_1999"
))
thueringen_1999_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_1999_sitze.xlsx",
  sheet = "thueringen_1999_sitze"
))
names(thueringen_1999_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_1999_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_1999_kommunalwahlen_data <- merge(
  thueringen_1999_kommunalwahlen_data,
  thueringen_1999_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_1999_kommunalwahlen_data[
  thueringen_1999_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_1999_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
thueringen_1999_kommunalwahlen_data_sub <- thueringen_1999_kommunalwahlen_data

names(thueringen_1999_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_1999_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_1999_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_1999_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_1999_kommunalwahlen_data_sub[, election_year := "1999"]
thueringen_1999_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_1999_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_1999_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_1999_kommunalwahlen_data_sub$AGS_8dig <- thueringen_1999_kommunalwahlen_data_sub$Gemeinde
# name from the SITZE file - the votes file's Gemeindename column is shifted
thueringen_1999_kommunalwahlen_data_sub$Gebietsname <- thueringen_1999_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_1999_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$Waehler
)
thueringen_1999_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_1999_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$CDU
)
thueringen_1999_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_CDU
)

thueringen_1999_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$SPD
)
thueringen_1999_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_SPD
)

thueringen_1999_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$PDS
)
thueringen_1999_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_1999_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$GRE
)
thueringen_1999_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_1999_kommunalwahlen_data_sub$abs_AfD <- as.numeric(0)
thueringen_1999_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_AfD
)

thueringen_1999_kommunalwahlen_data_sub$abs_PIRATEN <- NA_real_ # no Piraten column in the source; a 0 here set replaced_0_with_na_piraten = 1 in every row
thueringen_1999_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_PIRATEN
)

thueringen_1999_kommunalwahlen_data_sub$abs_DiePARTEI <- NA

thueringen_1999_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$FDP
)
thueringen_1999_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_FDP
)

thueringen_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_1999_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_1999_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$abs_Wählergruppen
)


thueringen_1999_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_1999_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_1999_kommunalwahlen_data_sub$sitze_CDU <- thueringen_1999_kommunalwahlen_data_sub$CDU_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_SPD <- thueringen_1999_kommunalwahlen_data_sub$SPD_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_1999_kommunalwahlen_data_sub$PDS_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_1999_kommunalwahlen_data_sub$GRE_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_AfD <- NA
thueringen_1999_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_1999_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_1999_kommunalwahlen_data_sub$sitze_FDP <- thueringen_1999_kommunalwahlen_data_sub$FDP_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_1999_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_1999_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_1999_kommunalwahlen_data_sub$Waehlergruppen_sitze
thueringen_1999_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_1999_kommunalwahlen_data_sub$NPD)
thueringen_1999_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_1999_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_1999_kommunalwahlen_data_sub$NPD_sitze


# Creating new dataframe with selected vars ----
thueringen_1999_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_1999_kommunalwahlen_data_sub, "Column1", 226L
)]

thueringen_1999_kommunalwahlen_data_sub <- thueringen_1999_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]
thueringen_1999_kommunalwahlen_data_sub[
  thueringen_1999_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_1999_kommunalwahlen_data_sub <-
  thueringen_1999_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_1999_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_1999_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Thueringen 2004 Gemeinderatswahlen ----
#### Load election data ----

thueringen_2004_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2004.xlsx",
  sheet = "thueringen_2004"
))
thueringen_2004_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2004_sitze.xlsx",
  sheet = "thueringen_2004_sitze"
))
names(thueringen_2004_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_2004_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_2004_kommunalwahlen_data <- merge(
  thueringen_2004_kommunalwahlen_data,
  thueringen_2004_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_2004_kommunalwahlen_data[
  thueringen_2004_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_2004_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_2004_kommunalwahlen_data),
  fixed(" "),
  ""
)


#### Recoding ----
# Create new dataframe ----
thueringen_2004_kommunalwahlen_data_sub <- thueringen_2004_kommunalwahlen_data

names(thueringen_2004_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_2004_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_2004_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_2004_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_2004_kommunalwahlen_data_sub[, election_year := "2004"]
thueringen_2004_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_2004_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_2004_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_2004_kommunalwahlen_data_sub$AGS_8dig <- thueringen_2004_kommunalwahlen_data_sub$Gemeinde
# name from the SITZE file - the votes file's Gemeindename column is shifted
thueringen_2004_kommunalwahlen_data_sub$Gebietsname <- thueringen_2004_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_2004_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$Waehler
)
thueringen_2004_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_2004_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$CDU
)
thueringen_2004_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_CDU
)

thueringen_2004_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$SPD
)
thueringen_2004_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_SPD
)

thueringen_2004_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$PDS
)
thueringen_2004_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_2004_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$GRE
)
thueringen_2004_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_2004_kommunalwahlen_data_sub$abs_AfD <- as.numeric(0)
thueringen_2004_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_AfD
)

thueringen_2004_kommunalwahlen_data_sub$abs_PIRATEN <- NA_real_ # no Piraten column in the source; a 0 here set replaced_0_with_na_piraten = 1 in every row
thueringen_2004_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_PIRATEN
)

thueringen_2004_kommunalwahlen_data_sub$abs_DiePARTEI <- NA

thueringen_2004_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$FDP
)
thueringen_2004_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_FDP
)

thueringen_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_2004_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_2004_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$abs_Wählergruppen
)


thueringen_2004_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_2004_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_2004_kommunalwahlen_data_sub$sitze_CDU <- thueringen_2004_kommunalwahlen_data_sub$CDU_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_SPD <- thueringen_2004_kommunalwahlen_data_sub$SPD_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_2004_kommunalwahlen_data_sub$PDS_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_2004_kommunalwahlen_data_sub$GRE_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_AfD <- NA
thueringen_2004_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_2004_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_2004_kommunalwahlen_data_sub$sitze_FDP <- thueringen_2004_kommunalwahlen_data_sub$FDP_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_2004_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_2004_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_2004_kommunalwahlen_data_sub$Waehlergruppen_sitze
thueringen_2004_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_2004_kommunalwahlen_data_sub$NPD)
thueringen_2004_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_2004_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_2004_kommunalwahlen_data_sub$NPD_sitze


# Creating new dataframe with selected vars ----
thueringen_2004_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_2004_kommunalwahlen_data_sub, "...5", 254L
)]

thueringen_2004_kommunalwahlen_data_sub <- thueringen_2004_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]
thueringen_2004_kommunalwahlen_data_sub[
  thueringen_2004_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_2004_kommunalwahlen_data_sub <-
  thueringen_2004_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_2004_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_2004_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Thueringen 2009 Gemeinderatswahlen ----
#### Load election data ----

thueringen_2009_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2009.xlsx",
  sheet = "thueringen_2009"
))
thueringen_2009_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2009_sitze.xlsx",
  sheet = "thueringen_2009_sitze"
))
names(thueringen_2009_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_2009_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_2009_kommunalwahlen_data <- merge(
  thueringen_2009_kommunalwahlen_data,
  thueringen_2009_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_2009_kommunalwahlen_data[
  thueringen_2009_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_2009_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_2009_kommunalwahlen_data),
  fixed(" "),
  ""
)


#### Recoding ----
# Create new dataframe ----
thueringen_2009_kommunalwahlen_data_sub <- thueringen_2009_kommunalwahlen_data

names(thueringen_2009_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_2009_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_2009_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_2009_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_2009_kommunalwahlen_data_sub[, election_year := "2009"]
thueringen_2009_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_2009_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_2009_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_2009_kommunalwahlen_data_sub$AGS_8dig <- thueringen_2009_kommunalwahlen_data_sub$Gemeinde
# name from the SITZE file - the votes file's Gemeindename column is shifted
thueringen_2009_kommunalwahlen_data_sub$Gebietsname <- thueringen_2009_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_2009_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$Waehler
)
thueringen_2009_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_2009_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$CDU
)
thueringen_2009_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_CDU
)

thueringen_2009_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$SPD
)
thueringen_2009_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_SPD
)

thueringen_2009_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$DIE_LINKE
)
thueringen_2009_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_2009_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$GRE
)
thueringen_2009_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_2009_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$AfD
)
thueringen_2009_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_AfD
)

thueringen_2009_kommunalwahlen_data_sub$abs_PIRATEN <- NA_real_ # no Piraten column in the source; a 0 here set replaced_0_with_na_piraten = 1 in every row
thueringen_2009_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_PIRATEN
)

thueringen_2009_kommunalwahlen_data_sub$abs_DiePARTEI <- NA

thueringen_2009_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$FDP
)
thueringen_2009_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_FDP
)

thueringen_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_2009_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_2009_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$abs_Wählergruppen
)


thueringen_2009_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_2009_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_2009_kommunalwahlen_data_sub$sitze_CDU <- thueringen_2009_kommunalwahlen_data_sub$CDU_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_SPD <- thueringen_2009_kommunalwahlen_data_sub$SPD_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_2009_kommunalwahlen_data_sub$DIE_LINKE_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_2009_kommunalwahlen_data_sub$GRE_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_AfD <- NA
thueringen_2009_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_2009_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_2009_kommunalwahlen_data_sub$sitze_FDP <- thueringen_2009_kommunalwahlen_data_sub$FDP_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_2009_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_2009_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_2009_kommunalwahlen_data_sub$Waehlergruppen_sitze
thueringen_2009_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_2009_kommunalwahlen_data_sub$NPD)
thueringen_2009_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_2009_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_2009_kommunalwahlen_data_sub$NPD_sitze


# Creating new dataframe with selected vars ----
thueringen_2009_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_2009_kommunalwahlen_data_sub, "...6", 263L
)]

thueringen_2009_kommunalwahlen_data_sub <- thueringen_2009_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

thueringen_2009_kommunalwahlen_data_sub[
  thueringen_2009_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_2009_kommunalwahlen_data_sub <-
  thueringen_2009_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_2009_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_2009_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Thueringen 2014 Gemeinderatswahlen ----
#### Load election data ----

thueringen_2014_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2014.xlsx",
  sheet = "thueringen_2014"
))
thueringen_2014_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2014_sitze.xlsx",
  sheet = "thueringen_2014_sitze"
))
names(thueringen_2014_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_2014_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_2014_kommunalwahlen_data <- merge(
  thueringen_2014_kommunalwahlen_data,
  thueringen_2014_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_2014_kommunalwahlen_data[
  thueringen_2014_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_2014_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_2014_kommunalwahlen_data),
  fixed(" "),
  ""
)


#### Recoding ----
# Create new dataframe ----
thueringen_2014_kommunalwahlen_data_sub <- thueringen_2014_kommunalwahlen_data

names(thueringen_2014_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_2014_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_2014_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_2014_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_2014_kommunalwahlen_data_sub[, election_year := "2014"]
thueringen_2014_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_2014_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_2014_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_2014_kommunalwahlen_data_sub$AGS_8dig <- thueringen_2014_kommunalwahlen_data_sub$Gemeinde
# name from the SITZE file - the votes file's Gemeindename column is shifted
thueringen_2014_kommunalwahlen_data_sub$Gebietsname <- thueringen_2014_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_2014_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$Waehler
)
thueringen_2014_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_2014_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$CDU
)
thueringen_2014_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_CDU
)

thueringen_2014_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$SPD
)
thueringen_2014_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_SPD
)

thueringen_2014_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$DIE_LINKE
)
thueringen_2014_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_2014_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$GRE
)
thueringen_2014_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_2014_kommunalwahlen_data_sub$abs_AfD <- thueringen_2014_kommunalwahlen_data_sub$AfD
thueringen_2014_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_AfD
)

thueringen_2014_kommunalwahlen_data_sub$abs_PIRATEN <- NA_real_ # no Piraten column in the source; a 0 here set replaced_0_with_na_piraten = 1 in every row
thueringen_2014_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_PIRATEN
)

thueringen_2014_kommunalwahlen_data_sub$abs_DiePARTEI <- NA

thueringen_2014_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$FDP
)
thueringen_2014_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_FDP
)

thueringen_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_2014_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_2014_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$abs_Wählergruppen
)

thueringen_2014_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_2014_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_2014_kommunalwahlen_data_sub$sitze_CDU <- thueringen_2014_kommunalwahlen_data_sub$CDU_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_SPD <- thueringen_2014_kommunalwahlen_data_sub$SPD_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_2014_kommunalwahlen_data_sub$DIE_LINKE_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_2014_kommunalwahlen_data_sub$GRE_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_AfD <- thueringen_2014_kommunalwahlen_data_sub$AfD_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_2014_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_2014_kommunalwahlen_data_sub$sitze_FDP <- thueringen_2014_kommunalwahlen_data_sub$FDP_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_2014_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_2014_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_2014_kommunalwahlen_data_sub$Waehlergruppen_sitze
thueringen_2014_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_2014_kommunalwahlen_data_sub$NPD)
thueringen_2014_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_2014_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_2014_kommunalwahlen_data_sub$NPD_sitze


# Creating new dataframe with selected vars ----
thueringen_2014_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_2014_kommunalwahlen_data_sub, "...6", 255L
)]

thueringen_2014_kommunalwahlen_data_sub <- thueringen_2014_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

thueringen_2014_kommunalwahlen_data_sub[
  thueringen_2014_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_2014_kommunalwahlen_data_sub <-
  thueringen_2014_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_2014_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_2014_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### Thueringen 2019 Gemeinderatswahlen ----
#### Load election data ----

thueringen_2019_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2019.xlsx",
  sheet = "thueringen_2019"
))
thueringen_2019_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/thueringen/thueringen_2019_sitze.xlsx",
  sheet = "thueringen_2019_sitze"
))
names(thueringen_2019_kommunalwahlen_data_sitze) <- str_c(
  names(thueringen_2019_kommunalwahlen_data_sitze),
  "_sitze",
  sep = ""
)


# Merge Stimmen and Sitze
thueringen_2019_kommunalwahlen_data <- merge(
  thueringen_2019_kommunalwahlen_data,
  thueringen_2019_kommunalwahlen_data_sitze,
  by.x = "Gemeinde",
  by.y = "Gemeinde_sitze"
)
thueringen_2019_kommunalwahlen_data[
  thueringen_2019_kommunalwahlen_data == "-"
] <- NA

#### Delete white space ----
names(thueringen_2019_kommunalwahlen_data) <- str_replace_all(
  names(thueringen_2019_kommunalwahlen_data),
  fixed(" "),
  ""
)


#### Recoding ----
# Create new dataframe ----
thueringen_2019_kommunalwahlen_data_sub <- thueringen_2019_kommunalwahlen_data

names(thueringen_2019_kommunalwahlen_data_sub)

# Creating non-existing variables ----
thueringen_2019_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
thueringen_2019_kommunalwahlen_data_sub[, Bundesland := "Thueringen"]
thueringen_2019_kommunalwahlen_data_sub[, Gebietsname := ""]
thueringen_2019_kommunalwahlen_data_sub[, election_year := "2019"]
thueringen_2019_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
thueringen_2019_kommunalwahlen_data_sub[, IDIRB := ""]
thueringen_2019_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
thueringen_2019_kommunalwahlen_data_sub$AGS_8dig <- thueringen_2019_kommunalwahlen_data_sub$Gemeinde
# name from the SITZE file - the votes file's Gemeindename column is shifted
thueringen_2019_kommunalwahlen_data_sub$Gebietsname <- thueringen_2019_kommunalwahlen_data_sub$Gemeindename_sitze
thueringen_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$Wahlberechtigte
)
thueringen_2019_kommunalwahlen_data_sub$Wähler <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$Waehler
)
thueringen_2019_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$Gueltige_stimmen
)

thueringen_2019_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$CDU
)
thueringen_2019_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_CDU
)

thueringen_2019_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$SPD
)
thueringen_2019_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_SPD
)

# The 2019 file names the column DIE_LINKE (PDS only up to 2004). Reading `$PDS`
# returned NULL, which left the Linke NA in every 2019 Gemeinde and pushed its
# votes into `other` until October 2026. Look the column up by its exact name
# so a renamed source column stops the run instead.
stopifnot("DIE_LINKE" %in% names(thueringen_2019_kommunalwahlen_data_sub))
thueringen_2019_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub[["DIE_LINKE", exact = TRUE]]
)
thueringen_2019_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_DIELINKE
)

thueringen_2019_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$GRE
)
thueringen_2019_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_GRÜNE
)

thueringen_2019_kommunalwahlen_data_sub$abs_AfD <- thueringen_2019_kommunalwahlen_data_sub$AfD
thueringen_2019_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_AfD
)

thueringen_2019_kommunalwahlen_data_sub$abs_PIRATEN <- NA_real_ # no Piraten column in the source; a 0 here set replaced_0_with_na_piraten = 1 in every row
thueringen_2019_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_PIRATEN
)

thueringen_2019_kommunalwahlen_data_sub$abs_DiePARTEI <- NA

thueringen_2019_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$FDP
)
thueringen_2019_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_FDP
)

thueringen_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$FREIE_WAEHLER
)
thueringen_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER
)

thueringen_2019_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$Waehlergruppen
)
thueringen_2019_kommunalwahlen_data_sub$abs_Wählergruppen <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$abs_Wählergruppen
)

thueringen_2019_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_2019_kommunalwahlen_data_sub$gew_Wählergruppen <- NA

thueringen_2019_kommunalwahlen_data_sub$sitze_CDU <- thueringen_2019_kommunalwahlen_data_sub$CDU_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_SPD <- thueringen_2019_kommunalwahlen_data_sub$SPD_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_DIELINKE <- thueringen_2019_kommunalwahlen_data_sub$DIE_LINKE_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_GRÜNE <- thueringen_2019_kommunalwahlen_data_sub$GRE_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_AfD <- thueringen_2019_kommunalwahlen_data_sub$AfD_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
thueringen_2019_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
thueringen_2019_kommunalwahlen_data_sub$sitze_FDP <- thueringen_2019_kommunalwahlen_data_sub$FDP_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- thueringen_2019_kommunalwahlen_data_sub$FREIE_WAEHLER_sitze
thueringen_2019_kommunalwahlen_data_sub$sitze_Wählergruppen <- thueringen_2019_kommunalwahlen_data_sub$Waehlergruppen_sitze
thueringen_2019_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(thueringen_2019_kommunalwahlen_data_sub$NPD)
thueringen_2019_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_2019_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- thueringen_2019_kommunalwahlen_data_sub$NPD_sitze


# Creating new dataframe with selected vars ----
thueringen_2019_kommunalwahlen_data_sub[, flag_majority_vote := th_mw_flag(
  thueringen_2019_kommunalwahlen_data_sub, "...6", 212L
)]

thueringen_2019_kommunalwahlen_data_sub <- thueringen_2019_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

thueringen_2019_kommunalwahlen_data_sub[
  thueringen_2019_kommunalwahlen_data_sub == "-"
] <- NA


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_2019_kommunalwahlen_data_sub <-
  thueringen_2019_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_2019_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_2019_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### Thueringen 2024 Gemeinderatswahlen ----
#### Load election data ----
thueringen_2024_kommunalwahlen_data <- lapply(
  excel_sheets("raw/thueringen/thueringen_2024.xlsx"),
  function(S) {
    as.data.table(read_excel(
      "raw/thueringen/thueringen_2024.xlsx",
      sheet = S,
      skip = 4
    )) |>
      mutate(across(everything(), ~ as.character(.x)))
  }
) |>
  bind_rows()

#### fix names ----
names(thueringen_2024_kommunalwahlen_data) <- str_replace(
  names(thueringen_2024_kommunalwahlen_data),
  "-",
  "_nr"
)

#### Kreisfreie Städte (Stadtratswahl) ----
# thueringen_2024.xlsx covers only the 17 Landkreise, so Erfurt, Gera, Jena,
# Suhl and Weimar were missing from 2024 until October 2026. Their Stadtrat
# results are pages of the same TLS database, saved verbatim in
# raw/thueringen/tls_gw2024_kreisfreie_staedte/ (README and manifest there).
# The pages never close their table cells, so rows are split on the tags. Each
# city is reshaped into the workbook's long layout, so the label mapping below
# applies unchanged.
th24_cities <- c(
  "51" = "Erfurt, Stadt", "52" = "Gera, Stadt", "53" = "Jena, Stadt",
  "54" = "Suhl, Stadt", "55" = "Weimar, Stadt"
)
read_th24_city <- function(kreis) {
  path <- sprintf(
    "raw/thueringen/tls_gw2024_kreisfreie_staedte/TH_GW2024_Stadtrat_0%s.html",
    kreis
  )
  html <- iconv(
    readChar(path, file.info(path)$size, useBytes = TRUE),
    "windows-1252", "UTF-8"
  )
  stopifnot(grepl("Stadtratswahl 2024 in Thüringen - endgültiges Ergebnis", html, fixed = TRUE))
  cell_text <- function(x) {
    x <- gsub("&nbsp;", " ", gsub("<[^>]*>", "", x), fixed = TRUE)
    trimws(gsub("[[:space:]]+", " ", x))
  }
  rows <- strsplit(html, "<tr[ >]", perl = TRUE)[[1]][-1]
  cells <- lapply(rows, function(r) {
    cell_text(sub("^[^>]*>", "", strsplit(r, "<td", fixed = TRUE)[[1]][-1]))
  })
  num <- function(x) as.numeric(gsub("[^0-9]", "", x))
  total <- function(key) {
    hit <- Filter(function(p) length(p) >= 2 && p[1] == key, cells)
    stopifnot(length(hit) == 1)
    num(hit[[1]][2])
  }
  lists <- Filter(function(p) length(p) >= 5 && grepl("^[0-9]{1,2}$", p[1]), cells)
  label <- vapply(lists, `[`, "", 2)
  votes <- vapply(lists, function(p) num(p[3]), 0)
  seats <- vapply(lists, function(p) num(p[4]), 0) # "-" (no seat) -> NA
  # the page's own totals must be reproduced exactly
  stopifnot(
    length(lists) > 0,
    sum(votes) == total("Gültige Stimmen"),
    sum(seats, na.rm = TRUE) == total("Zu vergebene Sitze")
  )
  tibble(
    Kreis_nr = kreis,
    Gemeinde_nr = "000",
    Gemeinde = th24_cities[[kreis]],
    Wähler = c(
      "Wahlberechtigte", "Wähler/Wahlbeteiligung", "Ungültige Stimmzettel",
      "Zu vergebende Sitze", "Gültige Stimmen", label
    ),
    Anzahl = as.character(c(
      total("Wahlberechtigte"), total("Wähler"), total("Ungültige Stimmabgaben"),
      NA, total("Gültige Stimmen"), votes
    )),
    Sitze = c(
      NA, NA, NA, as.character(total("Zu vergebene Sitze")), NA,
      ifelse(is.na(seats), "-", as.character(seats))
    )
  )
}
th24_city_rows <- bind_rows(lapply(names(th24_cities), read_th24_city))
stopifnot(!any(paste0(th24_city_rows$Kreis_nr, th24_city_rows$Gemeinde_nr) %in%
  paste0(thueringen_2024_kommunalwahlen_data$Kreis_nr, thueringen_2024_kommunalwahlen_data$Gemeinde_nr)))
thueringen_2024_kommunalwahlen_data <- bind_rows(
  thueringen_2024_kommunalwahlen_data,
  th24_city_rows
)


#### Recoding ----
# Create new dataframe ----
thueringen_2024_kommunalwahlen_data_sub <- thueringen_2024_kommunalwahlen_data |>

  # pivot to WIDE data
  fill(starts_with(c("Gemeinde", "Kreis"))) |>
  filter(Gemeinde_nr != "nr.") |>
  filter(!is.na(Wähler)) |>

  # only party lists // other
  mutate(
    AGS_8dig = paste0(Kreis_nr, Gemeinde_nr), # first three digits "160" are added later => adapted to pre-existing framework

    label = case_when(
      # the party's own list, written in capitals in Jena, Suhl and one Gemeinde
      Wähler == "FREIE WÄHLER" ~ "Freie Wähler",
      Wähler %in%
        c(
          "Stimmverhalten",
          "Wahlberechtigte",
          "Wähler/Wahlbeteiligung",
          "Ungültige Stimmzettel",
          "Zu vergebende Sitze",
          "Gültige Stimmen",
          "davon entfielen auf",

          "CDU",
          "SPD",
          "DIE LINKE",
          "GRÜNE",
          "AfD",
          "PIRATEN",
          "FDP",
          "Die PARTEI",
          "Freie Wähler",
          "BSW",
          # Die Heimat (ex-NPD); "WG HEIMAT" etc. are local lists and stay "other"
          "HEIMAT"
        ) ~
        Wähler,

      T ~ "other"
    )
  )

# Mehrheitswahl Gemeinden write "Mehrheitswahl" in their Sitze cell (210, the
# same Gemeinden the TLS overview marks with "x")
th24_mw <- unique(thueringen_2024_kommunalwahlen_data_sub$AGS_8dig[
  thueringen_2024_kommunalwahlen_data_sub$Sitze %in% "Mehrheitswahl"
])
stopifnot(length(th24_mw) == 210)

# pivot both votes and seats to wide format
thueringen_2024_kommunalwahlen_data_sub <- thueringen_2024_kommunalwahlen_data_sub |>

  group_by(AGS_8dig, Gemeinde, label) |>
  summarise(
    Anzahl = sum(as.numeric(str_replace(Anzahl, "-", "0")), na.rm = T)
  ) |>

  ungroup() |>

  pivot_wider(
    id_cols = c("AGS_8dig", "Gemeinde"),
    names_from = "label",
    values_from = "Anzahl",
    values_fill = NA
  ) |>

  left_join(
    thueringen_2024_kommunalwahlen_data_sub |>

      filter(!is.na(Sitze) & Sitze != "Mehrheitswahl") |>

      group_by(AGS_8dig, Gemeinde, label) |>
      summarise(
        Sitze = sum(as.numeric(str_replace(Sitze, "-", "0")), na.rm = T)
      ) |>

      ungroup() |>

      pivot_wider(
        id_cols = c("AGS_8dig", "Gemeinde"),
        names_from = "label",
        values_from = "Sitze",
        values_fill = NA,
        names_prefix = "sitze_"
      ),

    by = c("AGS_8dig", "Gemeinde")
  )


# create non-existing and rename existing variables
thueringen_2024_kommunalwahlen_data_sub <- thueringen_2024_kommunalwahlen_data_sub |>

  mutate(
    Bundesland = "Thueringen",
    election_year = "2024",
    election_type = "Kommunalwahlen",
    IDIRB = "",
    IDBA = ""
  ) |>

  rename(
    Gebietsname = Gemeinde,
    Wahlberechtigteinsgesamt = Wahlberechtigte,
    Wähler = `Wähler/Wahlbeteiligung`,
    GültigeStimmen = `Gültige Stimmen`,
    abs_CDU = CDU,
    abs_SPD = SPD,
    abs_DIELINKE = `DIE LINKE`,
    abs_GRÜNE = GRÜNE,
    abs_AfD = AfD,
    abs_PIRATEN = PIRATEN,
    abs_FDP = FDP,
    abs_DiePARTEI = `Die PARTEI`,
    abs_FREIEWÄHLER = `Freie Wähler`,
    abs_BSW = BSW,
    abs_NPD_HEIMAT = HEIMAT,
    abs_Wählergruppen = other,

    # seats
    sitze_CDU = sitze_CDU,
    sitze_SPD = sitze_SPD,
    sitze_DIELINKE = `sitze_DIE LINKE`,
    sitze_GRÜNE = sitze_GRÜNE,
    sitze_AfD = sitze_AfD,
    sitze_PIRATEN = sitze_PIRATEN,
    sitze_FDP = sitze_FDP,
    sitze_DiePARTEI = `sitze_Die PARTEI`,
    sitze_FREIEWÄHLER = `sitze_Freie Wähler`,
    sitze_BSW = sitze_BSW,
    sitze_NPD_HEIMAT = sitze_HEIMAT,
    sitze_Wählergruppen = sitze_other
  ) |>

  as.data.table()

thueringen_2024_kommunalwahlen_data_sub$gew_CDU <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_SPD <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_DIELINKE <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_GRÜNE <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_AfD <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_PIRATEN <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_FDP <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_BSW <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
thueringen_2024_kommunalwahlen_data_sub$gew_Wählergruppen <- NA


names(thueringen_2024_kommunalwahlen_data_sub)

# select vars ----
thueringen_2024_kommunalwahlen_data_sub[, flag_majority_vote := as.integer(AGS_8dig %in% th24_mw)]

thueringen_2024_kommunalwahlen_data_sub <- thueringen_2024_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_DiePARTEI,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_BSW,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_DiePARTEI,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_BSW,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_DiePARTEI,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

thueringen_2024_kommunalwahlen_data_sub <-
  thueringen_2024_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains("abs")),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
thueringen_2024_kommunalwahlen_data_sub$Turnout <- as.numeric(
  thueringen_2024_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(thueringen_2024_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


####### Merge files and save overall output for Thueringen ----
# Merge
thueringen_kommunalwahlen <- rbindlist(
  list(
    thueringen_2024_kommunalwahlen_data_sub,
    thueringen_2019_kommunalwahlen_data_sub,
    thueringen_2014_kommunalwahlen_data_sub,
    thueringen_2009_kommunalwahlen_data_sub,
    thueringen_2004_kommunalwahlen_data_sub,
    thueringen_1999_kommunalwahlen_data_sub,
    thueringen_1994_kommunalwahlen_data_sub
  ),
  fill = TRUE
) |>
  select(
    -contains('Gemeinsame_Wahlvorschläge')
  )

thueringen_kommunalwahlen <-
  thueringen_kommunalwahlen %>%
  mutate(
    abs_Gemeinsame_Wahlvorschläge = NA,
    gew_Gemeinsame_Wahlvorschläge = NA,
    prop_Gemeinsame_Wahlvorschläge = NA,
    sitze_Gemeinsame_Wahlvorschläge = NA
  )

# Replace - with NA
thueringen_kommunalwahlen[thueringen_kommunalwahlen == "-"] <- NA

# Fix AGS
thueringen_kommunalwahlen$AGS_8dig <- paste(
  "160",
  thueringen_kommunalwahlen$AGS_8dig,
  sep = ""
)

# Save
#write_csv(thueringen_kommunalwahlen, here::here("output/thueringen_kommunalwahlen.csv")

# ----
# ----
######### HAMBURG ----
###### Hamburg 1991-1997 Buergerschaftswahl ----
#### Load election data ----
hamburg_1991_1997_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_1991_1997.xlsx",
  sheet = "results"
))

#### Delete white space ----
names(hamburg_1991_1997_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_1991_1997_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_1991_1997_buergerschaftswahl_data_sub <- hamburg_1991_1997_buergerschaftswahl_data

# Creating non-existing variables ----
hamburg_1991_1997_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_1991_1997_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_1991_1997_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_1991_1997_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_1991_1997_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_1991_1997_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_1991_1997_buergerschaftswahl_data_sub$election_year <- hamburg_1991_1997_buergerschaftswahl_data_sub$Year
hamburg_1991_1997_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_1991_1997_buergerschaftswahl_data_sub$Wahlberechtigte
hamburg_1991_1997_buergerschaftswahl_data_sub$Wähler <- hamburg_1991_1997_buergerschaftswahl_data_sub$Waehler
hamburg_1991_1997_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_1991_1997_buergerschaftswahl_data_sub$gueltigeStimmen

hamburg_1991_1997_buergerschaftswahl_data_sub$abs_CDU <- hamburg_1991_1997_buergerschaftswahl_data_sub$CDU
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_SPD <- hamburg_1991_1997_buergerschaftswahl_data_sub$SPD
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_1991_1997_buergerschaftswahl_data_sub$LINKE
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_1991_1997_buergerschaftswahl_data_sub$Gruene
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_AfD <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_PIRATEN <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_FDP <- hamburg_1991_1997_buergerschaftswahl_data_sub$FDP
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_DiePARTEI <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

hamburg_1991_1997_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_1991_1997_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
hamburg_1991_1997_buergerschaftswahl_data_sub <- hamburg_1991_1997_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_1991_1997_buergerschaftswahl_data_sub <-
  hamburg_1991_1997_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_1991_1997_buergerschaftswahl_data_sub$Turnout <- hamburg_1991_1997_buergerschaftswahl_data_sub$Wähler /
  hamburg_1991_1997_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt


###### Hamburg 2001 Buergerschaftswahl ----
#### Load election data ----
hamburg_2001_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2001.xls",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2001_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2001_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2001_buergerschaftswahl_data_sub <- hamburg_2001_buergerschaftswahl_data[
  hamburg_2001_buergerschaftswahl_data$stadtteil_name == "Hamburg"
]

names(hamburg_2001_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2001_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2001_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2001_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2001_buergerschaftswahl_data_sub[, election_year := "2001"]
hamburg_2001_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2001_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2001_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2001_buergerschaftswahl_data_sub$Gebietsname <- hamburg_2001_buergerschaftswahl_data_sub$stadtteil_name
hamburg_2001_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2001_buergerschaftswahl_data_sub$wahlberecht_insges
hamburg_2001_buergerschaftswahl_data_sub$Wähler <- hamburg_2001_buergerschaftswahl_data_sub$waehler_insges
hamburg_2001_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2001_buergerschaftswahl_data_sub$gueltige_stimmen

hamburg_2001_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2001_buergerschaftswahl_data_sub$CDU
hamburg_2001_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2001_buergerschaftswahl_data_sub$SPD
hamburg_2001_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_2001_buergerschaftswahl_data_sub$PDSHamburg
hamburg_2001_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2001_buergerschaftswahl_data_sub$'GRÜNE/GAL'
hamburg_2001_buergerschaftswahl_data_sub$abs_AfD <- NA
hamburg_2001_buergerschaftswahl_data_sub$abs_PIRATEN <- NA
hamburg_2001_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2001_buergerschaftswahl_data_sub$F_D_P_
hamburg_2001_buergerschaftswahl_data_sub$abs_DiePARTEI <- NA
hamburg_2001_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

hamburg_2001_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2001_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2001_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2001_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
hamburg_2001_buergerschaftswahl_data_sub <- hamburg_2001_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2001_buergerschaftswahl_data_sub <-
  hamburg_2001_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2001_buergerschaftswahl_data_sub$Turnout <- hamburg_2001_buergerschaftswahl_data_sub$Wähler /
  hamburg_2001_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt


###### Hamburg 2004 Buergerschaftswahl ----
#### Load election data ----

hamburg_2004_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2004.xls",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2004_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2004_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2004_buergerschaftswahl_data_sub <- hamburg_2004_buergerschaftswahl_data[
  hamburg_2004_buergerschaftswahl_data$"...1" == "Hamburg"
]

names(hamburg_2004_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2004_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2004_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2004_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2004_buergerschaftswahl_data_sub[, election_year := "2004"]
hamburg_2004_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2004_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2004_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2004_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2004_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt
hamburg_2004_buergerschaftswahl_data_sub$Wähler <- hamburg_2004_buergerschaftswahl_data_sub$Wählerinsgesamt
hamburg_2004_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2004_buergerschaftswahl_data_sub$GültigeStimmen

hamburg_2004_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2004_buergerschaftswahl_data_sub$CDU
hamburg_2004_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2004_buergerschaftswahl_data_sub$SPD
hamburg_2004_buergerschaftswahl_data_sub$abs_DIELINKE <- NA
hamburg_2004_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2004_buergerschaftswahl_data_sub$'GRÜNE/GAL'
hamburg_2004_buergerschaftswahl_data_sub$abs_AfD <- NA
hamburg_2004_buergerschaftswahl_data_sub$abs_PIRATEN <- NA
hamburg_2004_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2004_buergerschaftswahl_data_sub$FDP
hamburg_2004_buergerschaftswahl_data_sub$abs_DiePARTEI <- NA
hamburg_2004_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

hamburg_2004_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2004_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2004_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA
hamburg_2004_buergerschaftswahl_data_sub$abs_NPD_HEIMAT <- as.numeric(hamburg_2004_buergerschaftswahl_data_sub$NPD)
hamburg_2004_buergerschaftswahl_data_sub$gew_NPD_HEIMAT <- NA
hamburg_2004_buergerschaftswahl_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
hamburg_2004_buergerschaftswahl_data_sub <- hamburg_2004_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2004_buergerschaftswahl_data_sub <-
  hamburg_2004_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2004_buergerschaftswahl_data_sub$Turnout <- hamburg_2004_buergerschaftswahl_data_sub$Wähler /
  hamburg_2004_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt

###### Hamburg 2008 Buergerschaftswahl ----
#### Load election data ----

hamburg_2008_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2008.xls",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2008_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2008_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2008_buergerschaftswahl_data_sub <- hamburg_2008_buergerschaftswahl_data[
  hamburg_2008_buergerschaftswahl_data$Stadtteil == "Hamburg"
]

names(hamburg_2008_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2008_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2008_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2008_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2008_buergerschaftswahl_data_sub[, election_year := "2008"]
hamburg_2008_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2008_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2008_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2008_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2008_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt
hamburg_2008_buergerschaftswahl_data_sub$Wähler <- hamburg_2008_buergerschaftswahl_data_sub$Wählerinsgesamt
hamburg_2008_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2008_buergerschaftswahl_data_sub$gültigeStimmen

hamburg_2008_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2008_buergerschaftswahl_data_sub$CDU
hamburg_2008_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2008_buergerschaftswahl_data_sub$SPD
hamburg_2008_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_2008_buergerschaftswahl_data_sub$DieLinke
hamburg_2008_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2008_buergerschaftswahl_data_sub$'GRÜNE/GAL'
hamburg_2008_buergerschaftswahl_data_sub$abs_AfD <- NA
hamburg_2008_buergerschaftswahl_data_sub$abs_PIRATEN <- hamburg_2008_buergerschaftswahl_data_sub$Piraten
hamburg_2008_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2008_buergerschaftswahl_data_sub$FDP
hamburg_2008_buergerschaftswahl_data_sub$abs_DiePARTEI <- hamburg_2008_buergerschaftswahl_data_sub$DiePartei
hamburg_2008_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

hamburg_2008_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2008_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2008_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2008_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
hamburg_2008_buergerschaftswahl_data_sub <- hamburg_2008_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2008_buergerschaftswahl_data_sub <-
  hamburg_2008_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2008_buergerschaftswahl_data_sub$Turnout <- hamburg_2008_buergerschaftswahl_data_sub$Wähler /
  hamburg_2008_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt

###### Hamburg 2011 Buergerschaftswahl ----
#### Load election data ----

hamburg_2011_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2011.xls",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2011_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2011_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2011_buergerschaftswahl_data_sub <- hamburg_2011_buergerschaftswahl_data[
  hamburg_2011_buergerschaftswahl_data$Stadtteil == "Hamburg"
]

names(hamburg_2011_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2011_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2011_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2011_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2011_buergerschaftswahl_data_sub[, election_year := "2011"]
hamburg_2011_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2011_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2011_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2011_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2011_buergerschaftswahl_data_sub$Wahlberechtigte
hamburg_2011_buergerschaftswahl_data_sub$Wähler <- hamburg_2011_buergerschaftswahl_data_sub$Wählerinsgesamt
hamburg_2011_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2011_buergerschaftswahl_data_sub$GültigeStimmen

hamburg_2011_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2011_buergerschaftswahl_data_sub$"CDU-Gesamtstimmen"
hamburg_2011_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2011_buergerschaftswahl_data_sub$"SPD-Gesamtstimmen"
hamburg_2011_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_2011_buergerschaftswahl_data_sub$"DIELINKE-Gesamtstimmen"
hamburg_2011_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2011_buergerschaftswahl_data_sub$"GRÜNE/GAL-Gesamtstimmen"
hamburg_2011_buergerschaftswahl_data_sub$abs_AfD <- NA
hamburg_2011_buergerschaftswahl_data_sub$abs_PIRATEN <- hamburg_2011_buergerschaftswahl_data_sub$`PIRATEN-Gesamtstimmen`
hamburg_2011_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2011_buergerschaftswahl_data_sub$`FDP-Gesamtstimmen`
hamburg_2011_buergerschaftswahl_data_sub$abs_DiePARTEI <- hamburg_2011_buergerschaftswahl_data_sub$`DiePARTEI-Gesamtstimmen`
hamburg_2011_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- hamburg_2011_buergerschaftswahl_data_sub$"FREIEWÄHLER-Gesamtstimmen"

hamburg_2011_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2011_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2011_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA
hamburg_2011_buergerschaftswahl_data_sub$abs_NPD_HEIMAT <- as.numeric(hamburg_2011_buergerschaftswahl_data_sub$"NPD-Gesamtstimmen")
hamburg_2011_buergerschaftswahl_data_sub$gew_NPD_HEIMAT <- NA
hamburg_2011_buergerschaftswahl_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
hamburg_2011_buergerschaftswahl_data_sub <- hamburg_2011_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2011_buergerschaftswahl_data_sub <-
  hamburg_2011_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2011_buergerschaftswahl_data_sub$Turnout <- hamburg_2011_buergerschaftswahl_data_sub$Wähler /
  hamburg_2011_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt

###### Hamburg 2015 Buergerschaftswahl ----
#### Load election data ----

hamburg_2015_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2015.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2015_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2015_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2015_buergerschaftswahl_data_sub <- hamburg_2015_buergerschaftswahl_data[
  hamburg_2015_buergerschaftswahl_data$Wahlkreis == "Hamburg"
]

names(hamburg_2015_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2015_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2015_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2015_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2015_buergerschaftswahl_data_sub[, election_year := "2015"]
hamburg_2015_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2015_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2015_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2015_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2015_buergerschaftswahl_data_sub$Wahlberechtigte
hamburg_2015_buergerschaftswahl_data_sub$Wähler <- hamburg_2015_buergerschaftswahl_data_sub$Wählerinsgesamt
hamburg_2015_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2015_buergerschaftswahl_data_sub$GültigeStimmen

hamburg_2015_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2015_buergerschaftswahl_data_sub$"CDU-Gesamtstimmen"
hamburg_2015_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2015_buergerschaftswahl_data_sub$"SPD-Gesamtstimmen"
hamburg_2015_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_2015_buergerschaftswahl_data_sub$"DIELINKE-Gesamtstimmen"
hamburg_2015_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2015_buergerschaftswahl_data_sub$"GRÜNE-Gesamtstimmen"
hamburg_2015_buergerschaftswahl_data_sub$abs_AfD <- hamburg_2015_buergerschaftswahl_data_sub$"AfD-Gesamtstimmen"
hamburg_2015_buergerschaftswahl_data_sub$abs_PIRATEN <- hamburg_2015_buergerschaftswahl_data_sub$`PIRATEN-Gesamtstimmen`
hamburg_2015_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2015_buergerschaftswahl_data_sub$`FDP-Gesamtstimmen`
hamburg_2015_buergerschaftswahl_data_sub$abs_DiePARTEI <- hamburg_2015_buergerschaftswahl_data_sub$`DiePARTEI-Gesamtstimmen`
hamburg_2015_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

hamburg_2015_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2015_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2015_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA
hamburg_2015_buergerschaftswahl_data_sub$abs_NPD_HEIMAT <- as.numeric(hamburg_2015_buergerschaftswahl_data_sub$"NPD-Gesamtstimmen")
hamburg_2015_buergerschaftswahl_data_sub$gew_NPD_HEIMAT <- NA
hamburg_2015_buergerschaftswahl_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
hamburg_2015_buergerschaftswahl_data_sub <- hamburg_2015_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2015_buergerschaftswahl_data_sub <-
  hamburg_2015_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2015_buergerschaftswahl_data_sub$Turnout <- hamburg_2015_buergerschaftswahl_data_sub$Wähler /
  hamburg_2015_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt

###### Hamburg 2020 Buergerschaftswahl ----
#### Load election data ----

hamburg_2020_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/hamburg/hamburg_2020.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(hamburg_2020_buergerschaftswahl_data) <- str_replace_all(
  names(hamburg_2020_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hamburg_2020_buergerschaftswahl_data_sub <- hamburg_2020_buergerschaftswahl_data[
  hamburg_2020_buergerschaftswahl_data$Bezirk == "Hamburg"
]

names(hamburg_2020_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2020_buergerschaftswahl_data_sub[, AGS_8dig := "02000000"] # 8 digits with leading zero
hamburg_2020_buergerschaftswahl_data_sub[, Bundesland := "Hamburg"]
hamburg_2020_buergerschaftswahl_data_sub[, Gebietsname := "Hamburg"]
hamburg_2020_buergerschaftswahl_data_sub[, election_year := "2020"]
hamburg_2020_buergerschaftswahl_data_sub[,
  election_type := "Buergerschaftswahl (Gesamtstimmen Landesliste)"
]
hamburg_2020_buergerschaftswahl_data_sub[, IDIRB := ""]
hamburg_2020_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hamburg_2020_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- hamburg_2020_buergerschaftswahl_data_sub$Wahlberechtigte
hamburg_2020_buergerschaftswahl_data_sub$Wähler <- hamburg_2020_buergerschaftswahl_data_sub$Wählende
hamburg_2020_buergerschaftswahl_data_sub$GültigeStimmen <- hamburg_2020_buergerschaftswahl_data_sub$`GültigeStimmen(Gesamt)`

hamburg_2020_buergerschaftswahl_data_sub$abs_CDU <- hamburg_2020_buergerschaftswahl_data_sub$"CDU-Gesamtstimmen"
hamburg_2020_buergerschaftswahl_data_sub$abs_SPD <- hamburg_2020_buergerschaftswahl_data_sub$"SPD-Gesamtstimmen"
hamburg_2020_buergerschaftswahl_data_sub$abs_DIELINKE <- hamburg_2020_buergerschaftswahl_data_sub$"DIELINKE-Gesamtstimmen"
hamburg_2020_buergerschaftswahl_data_sub$abs_GRÜNE <- hamburg_2020_buergerschaftswahl_data_sub$"GRÜNE-Gesamtstimmen"
hamburg_2020_buergerschaftswahl_data_sub$abs_AfD <- hamburg_2020_buergerschaftswahl_data_sub$"AfD-Gesamtstimmen"
hamburg_2020_buergerschaftswahl_data_sub$abs_PIRATEN <- hamburg_2020_buergerschaftswahl_data_sub$`PIRATEN-Gesamtstimmen`
hamburg_2020_buergerschaftswahl_data_sub$abs_FDP <- hamburg_2020_buergerschaftswahl_data_sub$`FDP-Gesamtstimmen`
hamburg_2020_buergerschaftswahl_data_sub$abs_DiePARTEI <- hamburg_2020_buergerschaftswahl_data_sub$`DiePARTEI-Gesamtstimmen`
hamburg_2020_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- hamburg_2020_buergerschaftswahl_data_sub$"FREIEWÄHLER-Gesamtstimmen"

hamburg_2020_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2020_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

hamburg_2020_buergerschaftswahl_data_sub$sitze_CDU <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_SPD <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_DIELINKE <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_GRÜNE <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_AfD <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_FDP <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
hamburg_2020_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
hamburg_2020_buergerschaftswahl_data_sub <- hamburg_2020_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2020_buergerschaftswahl_data_sub <-
  hamburg_2020_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2020_buergerschaftswahl_data_sub$Turnout <- hamburg_2020_buergerschaftswahl_data_sub$Wähler /
  hamburg_2020_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt


###### Hamburg 2025 Buergerschaftswahl ----
#### Load election data ----

hamburg_2025_buergerschaftswahl_data <- read_excel(
  "raw/hamburg/hamburg_2025.xlsx",
  sheet = 1,
  skip = 2
)

#### Recoding ----
# Create new dataframe in wide format ----
hamburg_2025_buergerschaftswahl_data_sub <- hamburg_2025_buergerschaftswahl_data |>

  filter(!is.na(Merkmal)) |>

  mutate(
    # Landesliste ONLY: the Wahlkreislisten column repeats the identical
    # Wahlberechtigte/Wählende figures, so adding the two blocks doubled the
    # electorate and blended the two ballots' vote shares (parties that ran no
    # Wahlkreisliste, e.g. BSW 2025, were halved). "–" (en-dash) = did not run.
    votes_total = as.numeric(Landesliste) |> replace_na(0),
    AGS_8dig = "02000000",
    Gebietsname = "Hamburg",
    across(2:8, ~ str_replace(.x, "×", NA_character_)),
    Merkmal = if_else(
      str_detect(
        Merkmal,
        "Wahlb|Stimm|SPD|CDU|FDP|GRÜNE|Linke|AfD|FREIE|PARTEI|BSW|NPD"
      ),
      Merkmal,
      "other"
    )
  ) |>

  group_by(AGS_8dig, Gebietsname, Merkmal) |>
  summarise(
    votes_total = sum(votes_total, na.rm = T),
    Mandatsverteilung = sum(as.numeric(Mandatsverteilung), na.rm = T)
  ) |>

  ungroup() |>

  pivot_wider(
    id_cols = c("AGS_8dig", "Gebietsname"),
    names_from = "Merkmal",
    values_from = c("votes_total", "Mandatsverteilung"),
    values_fill = NA
  )

names(hamburg_2025_buergerschaftswahl_data_sub)

# Creating non-existing variables ----
hamburg_2025_buergerschaftswahl_data_sub <- hamburg_2025_buergerschaftswahl_data_sub |>
  mutate(
    Bundesland = "Hamburg",
    election_year = "2025",
    election_type = "Buergerschaftswahl (Gesamtstimmen Landesliste)",
    IDIRB = "",
    IDBA = ""
  )


# Renaming existing variables ----
hamburg_2025_buergerschaftswahl_data_sub <- hamburg_2025_buergerschaftswahl_data_sub |>
  rename(
    Gebietsname = Gebietsname,
    Wahlberechtigteinsgesamt = votes_total_Wahlberechtigte,
    Wähler = `votes_total_Wählende / Wahlbeteiligung`,
    GültigeStimmen = `votes_total_gültige Stimmen / Mandate`,
    abs_CDU = votes_total_CDU,
    abs_SPD = votes_total_SPD,
    abs_DIELINKE = `votes_total_Die Linke`,
    abs_GRÜNE = votes_total_GRÜNE,
    abs_AfD = votes_total_AfD,
    abs_FDP = votes_total_FDP,
    abs_DiePARTEI = `votes_total_Die PARTEI`,
    abs_FREIEWÄHLER = `votes_total_FREIE WÄHLER`,
    abs_BSW = votes_total_BSW,
    abs_NPD_HEIMAT = votes_total_NPD,
    abs_Wählergruppen = votes_total_other,

    # seats
    sitze_CDU = Mandatsverteilung_CDU,
    sitze_SPD = Mandatsverteilung_SPD,
    sitze_DIELINKE = `Mandatsverteilung_Die Linke`,
    sitze_GRÜNE = Mandatsverteilung_GRÜNE,
    sitze_AfD = Mandatsverteilung_AfD,
    sitze_FDP = Mandatsverteilung_FDP,
    sitze_DiePARTEI = `Mandatsverteilung_Die PARTEI`,
    sitze_FREIEWÄHLER = `Mandatsverteilung_FREIE WÄHLER`,
    sitze_BSW = Mandatsverteilung_BSW,
    sitze_NPD_HEIMAT = Mandatsverteilung_NPD,
    sitze_Wählergruppen = Mandatsverteilung_other
  ) |>

  mutate(
    sitze_PIRATEN = NA,
    abs_PIRATEN = NA
  ) |>

  as.data.table()

hamburg_2025_buergerschaftswahl_data_sub$gew_CDU <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_SPD <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_AfD <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_FDP <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_BSW <- NA
hamburg_2025_buergerschaftswahl_data_sub$gew_NPD_HEIMAT <- NA


# Creating new dataframe with selected vars ----
hamburg_2025_buergerschaftswahl_data_sub <- hamburg_2025_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hamburg_2025_buergerschaftswahl_data_sub <-
  hamburg_2025_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hamburg_2025_buergerschaftswahl_data_sub$Turnout <- hamburg_2025_buergerschaftswahl_data_sub$Wähler /
  hamburg_2025_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt


####### Merge files and save overall output for Hamburg ----
# Merge
hamburg_kommunalwahlen <- rbindlist(
  list(
    hamburg_2025_buergerschaftswahl_data_sub,
    hamburg_2020_buergerschaftswahl_data_sub,
    hamburg_2015_buergerschaftswahl_data_sub,
    hamburg_2011_buergerschaftswahl_data_sub,
    hamburg_2008_buergerschaftswahl_data_sub,
    hamburg_2004_buergerschaftswahl_data_sub,
    hamburg_2001_buergerschaftswahl_data_sub,
    hamburg_1991_1997_buergerschaftswahl_data_sub
  ),
  fill = TRUE
)

# Replace INF at Turnout
hamburg_kommunalwahlen$Turnout <- str_replace_all(
  hamburg_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
hamburg_kommunalwahlen[hamburg_kommunalwahlen == "-"] <- NA

# Save
#write_csv(hamburg_kommunalwahlen, here::here("output/hamburg_kommunalwahlen.csv"))

######### BERLIN ----
###### Berlin 1990 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_1990_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_1990.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_1990_kommunalwahlen_data)

#### Recoding ----
# Create new dataframe ----
berlin_1990_kommunalwahlen_data_sub_zweitstimmen <- berlin_1990_kommunalwahlen_data[
  berlin_1990_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_1990_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, election_year := "1990"]
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigte insgesamt"
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$"Gültige Stimmen"

berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$PDS
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE/AL"
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_1990_kommunalwahlen_data_sub_zweitstimmen <- berlin_1990_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_1990_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_1990_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_1990_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 1995 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_1995_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_1995.xlsx",
  sheet = "Erststimme"
))
names(berlin_1995_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_1995_kommunalwahlen_data) <- str_replace_all(
  names(berlin_1995_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_1995_kommunalwahlen_data_sub_erststimmen <- berlin_1995_kommunalwahlen_data[
  berlin_1995_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_1995_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_1995_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_1995_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_1995_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_1995_kommunalwahlen_data_sub_erststimmen[, election_year := "1995"]
berlin_1995_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_1995_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_1995_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_1995_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_1995_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_1995_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_1995_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_1995_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_1995_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_1995_kommunalwahlen_data_sub_erststimmen$CDU
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_1995_kommunalwahlen_data_sub_erststimmen$SPD
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_1995_kommunalwahlen_data_sub_erststimmen$PDS
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_1995_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_1995_kommunalwahlen_data_sub_erststimmen$FDP
berlin_1995_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- NA

berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_1995_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_1995_kommunalwahlen_data_sub_erststimmen <- berlin_1995_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_1995_kommunalwahlen_data_sub_erststimmen <-
  berlin_1995_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_1995_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_1995_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_1995_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 1995 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_1995_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_1995.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_1995_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_1995_kommunalwahlen_data) <- str_replace_all(
  names(berlin_1995_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_1995_kommunalwahlen_data_sub_zweitstimmen <- berlin_1995_kommunalwahlen_data[
  berlin_1995_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_1995_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, election_year := "1995"]
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$PDS
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_1995_kommunalwahlen_data_sub_zweitstimmen <- berlin_1995_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_1995_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_1995_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_1995_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 1999 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_1999.xlsx",
  sheet = "Erststimme"
))
names(berlin_1999_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_1999_kommunalwahlen_data) <- str_replace_all(
  names(berlin_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_1999_kommunalwahlen_data_sub_erststimmen <- berlin_1999_kommunalwahlen_data[
  berlin_1999_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_1999_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_1999_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_1999_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_1999_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_1999_kommunalwahlen_data_sub_erststimmen[, election_year := "1999"]
berlin_1999_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_1999_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_1999_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_1999_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_1999_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_1999_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_1999_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_1999_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_1999_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_1999_kommunalwahlen_data_sub_erststimmen$CDU
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_1999_kommunalwahlen_data_sub_erststimmen$SPD
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_1999_kommunalwahlen_data_sub_erststimmen$PDS
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_1999_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_1999_kommunalwahlen_data_sub_erststimmen$FDP
berlin_1999_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- NA

berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_1999_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_1999_kommunalwahlen_data_sub_erststimmen <- berlin_1999_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_1999_kommunalwahlen_data_sub_erststimmen <-
  berlin_1999_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_1999_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_1999_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_1999_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 1999 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_1999.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_1999_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_1999_kommunalwahlen_data) <- str_replace_all(
  names(berlin_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_1999_kommunalwahlen_data_sub_zweitstimmen <- berlin_1999_kommunalwahlen_data[
  berlin_1999_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_1999_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, election_year := "1999"]
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$PDS
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_1999_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_1999_kommunalwahlen_data_sub_zweitstimmen <- berlin_1999_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_1999_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_1999_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_1999_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2001 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2001_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2001.xlsx",
  sheet = "Erststimme"
))
names(berlin_2001_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2001_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2001_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2001_kommunalwahlen_data_sub_erststimmen <- berlin_2001_kommunalwahlen_data[
  berlin_2001_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2001_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_2001_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2001_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2001_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2001_kommunalwahlen_data_sub_erststimmen[, election_year := "2001"]
berlin_2001_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2001_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2001_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2001_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2001_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2001_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2001_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_2001_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2001_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2001_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2001_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2001_kommunalwahlen_data_sub_erststimmen$PDS
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2001_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2001_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2001_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- NA

berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2001_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2001_kommunalwahlen_data_sub_erststimmen <- berlin_2001_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2001_kommunalwahlen_data_sub_erststimmen <-
  berlin_2001_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2001_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2001_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2001_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2001 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2001_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2001.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_2001_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2001_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2001_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2001_kommunalwahlen_data_sub_zweitstimmen <- berlin_2001_kommunalwahlen_data[
  berlin_2001_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2001_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2001"]
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$PDS
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2001_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2001_kommunalwahlen_data_sub_zweitstimmen <- berlin_2001_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2001_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2001_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2001_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2006 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2006_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2006.xlsx",
  sheet = "Erststimme"
))
names(berlin_2006_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2006_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2006_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2006_kommunalwahlen_data_sub_erststimmen <- berlin_2006_kommunalwahlen_data[
  berlin_2006_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2006_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_2006_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2006_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2006_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2006_kommunalwahlen_data_sub_erststimmen[, election_year := "2006"]
berlin_2006_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2006_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2006_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2006_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2006_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2006_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2006_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_2006_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2006_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2006_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2006_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2006_kommunalwahlen_data_sub_erststimmen$`DieLinke.`
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2006_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2006_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2006_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- NA

berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2006_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2006_kommunalwahlen_data_sub_erststimmen <- berlin_2006_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2006_kommunalwahlen_data_sub_erststimmen <-
  berlin_2006_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2006_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2006_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2006_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2006 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2006_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2006.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_2006_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2006_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2006_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2006_kommunalwahlen_data_sub_zweitstimmen <- berlin_2006_kommunalwahlen_data[
  berlin_2006_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2006_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2006"]
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$`DieLinke.`
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2006_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2006_kommunalwahlen_data_sub_zweitstimmen <- berlin_2006_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2006_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2006_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2006_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2011 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2011_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2011.xlsx",
  sheet = "Erststimme"
))
names(berlin_2011_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2011_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2011_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2011_kommunalwahlen_data_sub_erststimmen <- berlin_2011_kommunalwahlen_data[
  berlin_2011_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2011_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_2011_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2011_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2011_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2011_kommunalwahlen_data_sub_erststimmen[, election_year := "2011"]
berlin_2011_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2011_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2011_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2011_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2011_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2011_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2011_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_2011_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2011_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2011_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2011_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2011_kommunalwahlen_data_sub_erststimmen$DIELINKE
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2011_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- as.numeric(berlin_2011_kommunalwahlen_data_sub_erststimmen[["PIRATEN", exact = TRUE]]) # NA until October 2026, although the file has the column
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2011_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2011_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- berlin_2011_kommunalwahlen_data_sub_erststimmen$FREIEWÄHLER

berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2011_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2011_kommunalwahlen_data_sub_erststimmen <- berlin_2011_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2011_kommunalwahlen_data_sub_erststimmen <-
  berlin_2011_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2011_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2011_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2011_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2011 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2011_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2011.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_2011_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2011_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2011_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2011_kommunalwahlen_data_sub_zweitstimmen <- berlin_2011_kommunalwahlen_data[
  berlin_2011_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2011_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2011"]
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$DIELINKE
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- as.numeric(berlin_2011_kommunalwahlen_data_sub_zweitstimmen[["PIRATEN", exact = TRUE]]) # NA until October 2026, although the file has the column
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2011_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2011_kommunalwahlen_data_sub_zweitstimmen <- berlin_2011_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2011_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2011_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2011_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2016 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2016_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2016.xlsx",
  sheet = "Erststimme"
))
names(berlin_2016_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2016_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2016_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2016_kommunalwahlen_data_sub_erststimmen <- berlin_2016_kommunalwahlen_data[
  berlin_2016_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2016_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_2016_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2016_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2016_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2016_kommunalwahlen_data_sub_erststimmen[, election_year := "2016"]
berlin_2016_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2016_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2016_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2016_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2016_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2016_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2016_kommunalwahlen_data_sub_erststimmen$Wähler
berlin_2016_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2016_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2016_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2016_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2016_kommunalwahlen_data_sub_erststimmen$DIELINKE
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2016_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_AfD <- berlin_2016_kommunalwahlen_data_sub_erststimmen$AfD
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- berlin_2016_kommunalwahlen_data_sub_erststimmen$PIRATEN
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2016_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2016_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- NA

berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2016_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2016_kommunalwahlen_data_sub_erststimmen <- berlin_2016_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2016_kommunalwahlen_data_sub_erststimmen <-
  berlin_2016_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2016_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2016_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2016_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2016 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2016_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2016.xlsx",
  sheet = "Zweitstimme"
))
names(berlin_2016_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2016_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2016_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2016_kommunalwahlen_data_sub_zweitstimmen <- berlin_2016_kommunalwahlen_data[
  berlin_2016_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2016_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2016"]
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Wähler
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$DIELINKE
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$AfD
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$PIRATEN
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- NA

berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2016_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2016_kommunalwahlen_data_sub_zweitstimmen <- berlin_2016_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2016_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2016_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2016_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2021 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2021_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2021.xlsx",
  sheet = "AGH_W1"
))
names(berlin_2021_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2021_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2021_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2021_kommunalwahlen_data_sub_erststimmen <- berlin_2021_kommunalwahlen_data[
  berlin_2021_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2021_kommunalwahlen_data_sub_erststimmen)

# Creating non-existing variables ----
berlin_2021_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2021_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2021_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2021_kommunalwahlen_data_sub_erststimmen[, election_year := "2021"]
berlin_2021_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2021_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2021_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2021_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2021_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2021_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2021_kommunalwahlen_data_sub_erststimmen$Wählende
berlin_2021_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2021_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2021_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2021_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2021_kommunalwahlen_data_sub_erststimmen$DIELINKE
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2021_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_AfD <- berlin_2021_kommunalwahlen_data_sub_erststimmen$AfD
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- berlin_2021_kommunalwahlen_data_sub_erststimmen$PIRATEN
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2021_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2021_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- berlin_2021_kommunalwahlen_data_sub_erststimmen$FREIEWÄHLER

berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2021_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2021_kommunalwahlen_data_sub_erststimmen <- berlin_2021_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2021_kommunalwahlen_data_sub_erststimmen <-
  berlin_2021_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2021_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2021_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2021_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2021 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2021_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/berlin/berlin_2021.xlsx",
  sheet = "AGH_W2"
))
names(berlin_2021_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2021_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2021_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2021_kommunalwahlen_data_sub_zweitstimmen <- berlin_2021_kommunalwahlen_data[
  berlin_2021_kommunalwahlen_data$Bezirksname == "Berlin"
]

names(berlin_2021_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2021"]
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Wählende
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$DIELINKE
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$AfD
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$PIRATEN
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen$FREIEWÄHLER

berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2021_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2021_kommunalwahlen_data_sub_zweitstimmen <- berlin_2021_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2021_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2021_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2021_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )


###### Berlin 2023 Kommunalwahlen Erststimmen ----
#### Load election data ----
berlin_2023_kommunalwahlen_data <- bind_rows(
  read_excel("raw/berlin/berlin_2023.xlsx", sheet = "AGH_W1"),
  read_excel("raw/berlin/berlin_2023.xlsx", sheet = "AGH_W2")
)
names(berlin_2023_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(berlin_2023_kommunalwahlen_data) <- str_replace_all(
  names(berlin_2023_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
berlin_2023_kommunalwahlen_data_sub <- berlin_2023_kommunalwahlen_data |>

  group_by(Stimmart) |>
  summarise(across(where(is.numeric), ~ sum(.x)))


berlin_2023_kommunalwahlen_data_sub_erststimmen <- as.data.table(
  berlin_2023_kommunalwahlen_data_sub |>
    filter(Stimmart == "Erststimme")
)

# Creating non-existing variables ----
berlin_2023_kommunalwahlen_data_sub_erststimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2023_kommunalwahlen_data_sub_erststimmen[, Bundesland := "Berlin"]
berlin_2023_kommunalwahlen_data_sub_erststimmen[, Gebietsname := "Berlin"]
berlin_2023_kommunalwahlen_data_sub_erststimmen[, election_year := "2023"]
berlin_2023_kommunalwahlen_data_sub_erststimmen[,
  election_type := "Abgeordnetenhauswahl (Erststimmen)"
]
berlin_2023_kommunalwahlen_data_sub_erststimmen[, IDIRB := ""]
berlin_2023_kommunalwahlen_data_sub_erststimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2023_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt <- berlin_2023_kommunalwahlen_data_sub_erststimmen$"Wahlberechtigteinsgesamt"
berlin_2023_kommunalwahlen_data_sub_erststimmen$Wähler <- berlin_2023_kommunalwahlen_data_sub_erststimmen$Wählende
berlin_2023_kommunalwahlen_data_sub_erststimmen$GültigeStimmen <- berlin_2023_kommunalwahlen_data_sub_erststimmen$"GültigeStimmen"

berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_CDU <- berlin_2023_kommunalwahlen_data_sub_erststimmen$CDU
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_SPD <- berlin_2023_kommunalwahlen_data_sub_erststimmen$SPD
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_DIELINKE <- berlin_2023_kommunalwahlen_data_sub_erststimmen$DIELINKE
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_GRÜNE <- berlin_2023_kommunalwahlen_data_sub_erststimmen$"GRÜNE"
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_AfD <- berlin_2023_kommunalwahlen_data_sub_erststimmen$AfD
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_PIRATEN <- berlin_2023_kommunalwahlen_data_sub_erststimmen$PIRATEN
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_FDP <- berlin_2023_kommunalwahlen_data_sub_erststimmen$FDP
berlin_2023_kommunalwahlen_data_sub_erststimmen$abs_FREIEWÄHLER <- berlin_2023_kommunalwahlen_data_sub_erststimmen$FREIEWÄHLER

berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_CDU <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_SPD <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_DIELINKE <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_GRÜNE <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_AfD <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_PIRATEN <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_FDP <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$gew_FREIEWÄHLER <- NA

berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_CDU <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_SPD <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_DIELINKE <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_GRÜNE <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_AfD <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_PIRATEN <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_FDP <- NA
berlin_2023_kommunalwahlen_data_sub_erststimmen$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
berlin_2023_kommunalwahlen_data_sub_erststimmen <- berlin_2023_kommunalwahlen_data_sub_erststimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2023_kommunalwahlen_data_sub_erststimmen <-
  berlin_2023_kommunalwahlen_data_sub_erststimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2023_kommunalwahlen_data_sub_erststimmen$Turnout <- as.numeric(
  berlin_2023_kommunalwahlen_data_sub_erststimmen$Wähler
) /
  as.numeric(
    berlin_2023_kommunalwahlen_data_sub_erststimmen$Wahlberechtigteinsgesamt
  )

###### Berlin 2023 Kommunalwahlen Zweitstimmen ----
#### Load election data ----
berlin_2023_kommunalwahlen_data_sub_zweitstimmen <- as.data.table(
  berlin_2023_kommunalwahlen_data_sub |>
    filter(Stimmart == "Zweitstimme")
)


names(berlin_2023_kommunalwahlen_data_sub_zweitstimmen)

# Creating non-existing variables ----
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, AGS_8dig := "11000000"] # 8 digits with leading zero
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, Bundesland := "Berlin"]
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, Gebietsname := "Berlin"]
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, election_year := "2023"]
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[,
  election_type := "Abgeordnetenhauswahl (Zweitstimmen)"
]
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, IDIRB := ""]
berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, IDBA := ""]

# Renaming existing variables ----
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$"Wahlberechtigteinsgesamt"
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Wähler <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Wählende
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$"GültigeStimmen"

berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_CDU <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$CDU
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_SPD <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$SPD
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$DIELINKE
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_GRÜNE <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$"GRÜNE"
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_AfD <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$AfD
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_PIRATEN <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$PIRATEN
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_FDP <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$FDP
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_FREIEWÄHLER <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen$FREIEWÄHLER

berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_CDU <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_SPD <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_DIELINKE <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_GRÜNE <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_AfD <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_PIRATEN <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_FDP <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_FREIEWÄHLER <- NA

berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_CDU <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_SPD <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_DIELINKE <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_GRÜNE <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_AfD <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_PIRATEN <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_FDP <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_FREIEWÄHLER <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$abs_NPD_HEIMAT <- as.numeric(berlin_2023_kommunalwahlen_data_sub_zweitstimmen$NPD)
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$gew_NPD_HEIMAT <- NA
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
berlin_2023_kommunalwahlen_data_sub_zweitstimmen <- berlin_2023_kommunalwahlen_data_sub_zweitstimmen[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

berlin_2023_kommunalwahlen_data_sub_zweitstimmen <-
  berlin_2023_kommunalwahlen_data_sub_zweitstimmen %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Turnout <- as.numeric(
  berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Wähler
) /
  as.numeric(
    berlin_2023_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt
  )


###### Berlin 2026 Abgeordnetenhauswahl, Zweitstimmen ----
# 20 September 2026, final result (Amt für Statistik Berlin-Brandenburg,
# DL_BE_AGHBVV2026.xlsx, downloaded 2026-12-17). One row per Wahlbezirk.
# PIRATEN and FREIE WÄHLER had no list, so they stay NA.
be26_raw <- read_excel("raw/berlin/berlin_2026.xlsx", sheet = "AGH_W2")
be26_sum <- function(col) sum(as.numeric(be26_raw[[col]]), na.rm = TRUE)
berlin_2026_kommunalwahlen_data_sub_zweitstimmen <- data.table(
  AGS_8dig = "11000000",
  Bundesland = "Berlin",
  Gebietsname = "Berlin",
  election_year = "2026",
  election_type = "Abgeordnetenhauswahl (Zweitstimmen)",
  IDIRB = "",
  IDBA = "",
  Wahlberechtigteinsgesamt = be26_sum("Wahlberechtigte insgesamt"),
  Wähler = be26_sum("Wählende"),
  GültigeStimmen = be26_sum("Gültige Stimmen"),
  abs_CDU = be26_sum("CDU"),
  abs_SPD = be26_sum("SPD"),
  abs_DIELINKE = be26_sum("Die Linke"),
  abs_GRÜNE = be26_sum("GRÜNE"),
  abs_AfD = be26_sum("AfD"),
  abs_FDP = be26_sum("FDP"),
  abs_DiePARTEI = be26_sum("Die PARTEI"),
  abs_BSW = be26_sum("BSW"),
  abs_NPD_HEIMAT = be26_sum("HEIMAT")
)
# Statistischer Bericht B VII 2-3 - 5j/26, table 1
stopifnot(
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt == 2487318,
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$Wähler == 1846344,
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen == 1825672,
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$abs_DIELINKE == 468391,
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$abs_CDU == 342746
)
for (be26_v in grep("^abs_", names(berlin_2026_kommunalwahlen_data_sub_zweitstimmen), value = TRUE)) {
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen[[sub("^abs_", "prop_", be26_v)]] <-
    berlin_2026_kommunalwahlen_data_sub_zweitstimmen[[be26_v]] /
    berlin_2026_kommunalwahlen_data_sub_zweitstimmen$GültigeStimmen
}
berlin_2026_kommunalwahlen_data_sub_zweitstimmen$Turnout <-
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$Wähler /
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen$Wahlberechtigteinsgesamt


####### Merge files and save overall output for Berlin ----
# Merge (fill = TRUE: 1990 and 1995 have no NPD column)
berlin_kommunalwahlen <- rbindlist(list(
  berlin_1990_kommunalwahlen_data_sub_zweitstimmen,
  berlin_1995_kommunalwahlen_data_sub_zweitstimmen,
  berlin_1999_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2001_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2006_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2011_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2016_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2021_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2023_kommunalwahlen_data_sub_zweitstimmen,
  berlin_2026_kommunalwahlen_data_sub_zweitstimmen
), use.names = TRUE, fill = TRUE)

# Replace INF at Turnout
berlin_kommunalwahlen$Turnout <- str_replace_all(
  berlin_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
berlin_kommunalwahlen[berlin_kommunalwahlen == "-"] <- NA

# Save
#write_csv(berlin_kommunalwahlen, here::here("output/berlin_kommunalwahlen.csv"))

######### NRW ----
###### NRW 1994 Kommunalwahlen ----
#### Load election data ----
nrw_1994_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_1994.xlsx",
  sheet = "summary"
))
nrw_1994_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_1994_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_1994_kommunalwahlen_data <- merge(
  nrw_1994_kommunalwahlen_data,
  nrw_1994_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)

names(nrw_1994_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(nrw_1994_kommunalwahlen_data) <- str_replace_all(
  names(nrw_1994_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Delete white space in Bezirksnummer ----
nrw_1994_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_1994_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_1994_kommunalwahlen_data_sub <- nrw_1994_kommunalwahlen_data

names(nrw_1994_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_1994_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_1994_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_1994_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_1994_kommunalwahlen_data_sub[, election_year := "1994"]
nrw_1994_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_1994_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_1994_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_1994_kommunalwahlen_data_sub$Wähler <- nrw_1994_kommunalwahlen_data_sub$Wähler
nrw_1994_kommunalwahlen_data_sub$AGS_8dig <- nrw_1994_kommunalwahlen_data_sub$Bezirksnummer
nrw_1994_kommunalwahlen_data_sub$Gebietsname <- nrw_1994_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_1994_kommunalwahlen_data_sub$GültigeStimmen <- nrw_1994_kommunalwahlen_data_sub$GültigeStimmen

nrw_1994_kommunalwahlen_data_sub$abs_CDU <- nrw_1994_kommunalwahlen_data_sub$CDU
nrw_1994_kommunalwahlen_data_sub$abs_SPD <- nrw_1994_kommunalwahlen_data_sub$SPD
nrw_1994_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_1994_kommunalwahlen_data_sub$PDS
nrw_1994_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_1994_kommunalwahlen_data_sub$GRÜNE
nrw_1994_kommunalwahlen_data_sub$abs_AfD <- NA
nrw_1994_kommunalwahlen_data_sub$abs_PIRATEN <- NA
nrw_1994_kommunalwahlen_data_sub$abs_FDP <- nrw_1994_kommunalwahlen_data_sub$FDP
nrw_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_1994_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_1994_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_1994_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_1994_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_1994_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_1994_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_1994_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_1994_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_1994_kommunalwahlen_data_sub$sitze_CDU <- nrw_1994_kommunalwahlen_data_sub$CDU_Zusammen
nrw_1994_kommunalwahlen_data_sub$sitze_SPD <- nrw_1994_kommunalwahlen_data_sub$SPD_Zusammen
nrw_1994_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
nrw_1994_kommunalwahlen_data_sub$sitze_GRÜNE <- nrw_1994_kommunalwahlen_data_sub$Gruene_Zusammen
nrw_1994_kommunalwahlen_data_sub$sitze_AfD <- NA
nrw_1994_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
nrw_1994_kommunalwahlen_data_sub$sitze_FDP <- nrw_1994_kommunalwahlen_data_sub$FDP_Zusammen
nrw_1994_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
# NPD votes have their own column; its seats sit in an unlabelled seat column
nrw_1994_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_1994_kommunalwahlen_data_sub$NPD)
nrw_1994_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_1994_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
nrw_1994_kommunalwahlen_data_sub <- nrw_1994_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_1994_kommunalwahlen_data_sub <-
  nrw_1994_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_1994_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_1994_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### NRW 1999 Kommunalwahlen ----
#### Load election data ----
nrw_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_1999.xlsx",
  sheet = "summary"
))
nrw_1999_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_1999_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_1999_kommunalwahlen_data <- merge(
  nrw_1999_kommunalwahlen_data,
  nrw_1999_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)

names(nrw_1999_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(nrw_1999_kommunalwahlen_data) <- str_replace_all(
  names(nrw_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Delete white space in Bezirksnummer ----
nrw_1999_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_1999_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_1999_kommunalwahlen_data_sub <- nrw_1999_kommunalwahlen_data

names(nrw_1999_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_1999_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_1999_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_1999_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_1999_kommunalwahlen_data_sub[, election_year := "1999"]
nrw_1999_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_1999_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_1999_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_1999_kommunalwahlen_data_sub$AGS_8dig <- nrw_1999_kommunalwahlen_data_sub$Bezirksnummer
nrw_1999_kommunalwahlen_data_sub$Gebietsname <- nrw_1999_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_1999_kommunalwahlen_data_sub$Wähler <- nrw_1999_kommunalwahlen_data_sub$Wähler
nrw_1999_kommunalwahlen_data_sub$GültigeStimmen <- nrw_1999_kommunalwahlen_data_sub$GültigeStimmen

nrw_1999_kommunalwahlen_data_sub$abs_CDU <- nrw_1999_kommunalwahlen_data_sub$CDU
nrw_1999_kommunalwahlen_data_sub$abs_SPD <- nrw_1999_kommunalwahlen_data_sub$SPD
nrw_1999_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_1999_kommunalwahlen_data_sub$PDS
nrw_1999_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_1999_kommunalwahlen_data_sub$GRÜNE
nrw_1999_kommunalwahlen_data_sub$abs_AfD <- NA
nrw_1999_kommunalwahlen_data_sub$abs_PIRATEN <- NA
nrw_1999_kommunalwahlen_data_sub$abs_FDP <- nrw_1999_kommunalwahlen_data_sub$`F.D.P.`
nrw_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_1999_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_1999_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_1999_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_1999_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_1999_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_1999_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_1999_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_1999_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_1999_kommunalwahlen_data_sub$sitze_CDU <- nrw_1999_kommunalwahlen_data_sub$CDU_Zusammen
nrw_1999_kommunalwahlen_data_sub$sitze_SPD <- nrw_1999_kommunalwahlen_data_sub$SPD_Zusammen
nrw_1999_kommunalwahlen_data_sub$sitze_DIELINKE <- nrw_1999_kommunalwahlen_data_sub$PDS_Zusammen
nrw_1999_kommunalwahlen_data_sub$sitze_GRÜNE <- nrw_1999_kommunalwahlen_data_sub$Gruene_Zusammen
nrw_1999_kommunalwahlen_data_sub$sitze_AfD <- NA
nrw_1999_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
nrw_1999_kommunalwahlen_data_sub$sitze_FDP <- nrw_1999_kommunalwahlen_data_sub$FDP_Zusammen
nrw_1999_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
nrw_1999_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_1999_kommunalwahlen_data_sub$NPD)
nrw_1999_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_1999_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
nrw_1999_kommunalwahlen_data_sub <- nrw_1999_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_1999_kommunalwahlen_data_sub <-
  nrw_1999_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_1999_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_1999_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### NRW 2004 Kommunalwahlen ----
#### Load election data ----
nrw_2004_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_2004.xlsx",
  sheet = "summary"
))
nrw_2004_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_2004_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_2004_kommunalwahlen_data <- merge(
  nrw_2004_kommunalwahlen_data,
  nrw_2004_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)

names(nrw_2004_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(nrw_2004_kommunalwahlen_data) <- str_replace_all(
  names(nrw_2004_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Delete white space in Bezirksnummer ----
nrw_2004_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_2004_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_2004_kommunalwahlen_data_sub <- nrw_2004_kommunalwahlen_data

names(nrw_2004_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_2004_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_2004_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_2004_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_2004_kommunalwahlen_data_sub[, election_year := "2004"]
nrw_2004_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_2004_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_2004_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_2004_kommunalwahlen_data_sub$AGS_8dig <- nrw_2004_kommunalwahlen_data_sub$Bezirksnummer
nrw_2004_kommunalwahlen_data_sub$Gebietsname <- nrw_2004_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_2004_kommunalwahlen_data_sub$Wähler <- nrw_2004_kommunalwahlen_data_sub$Wähler
nrw_2004_kommunalwahlen_data_sub$GültigeStimmen <- nrw_2004_kommunalwahlen_data_sub$GültigeStimmen

nrw_2004_kommunalwahlen_data_sub$abs_CDU <- nrw_2004_kommunalwahlen_data_sub$CDU
nrw_2004_kommunalwahlen_data_sub$abs_SPD <- nrw_2004_kommunalwahlen_data_sub$SPD
nrw_2004_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_2004_kommunalwahlen_data_sub$PDS
nrw_2004_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_2004_kommunalwahlen_data_sub$GRÜNE
nrw_2004_kommunalwahlen_data_sub$abs_AfD <- NA
nrw_2004_kommunalwahlen_data_sub$abs_PIRATEN <- NA
nrw_2004_kommunalwahlen_data_sub$abs_FDP <- nrw_2004_kommunalwahlen_data_sub$FDP
nrw_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_2004_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_2004_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_2004_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_2004_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_2004_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_2004_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_2004_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_2004_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_2004_kommunalwahlen_data_sub$sitze_CDU <- nrw_2004_kommunalwahlen_data_sub$CDU_Zusammen
nrw_2004_kommunalwahlen_data_sub$sitze_SPD <- nrw_2004_kommunalwahlen_data_sub$SPD_Zusammen
nrw_2004_kommunalwahlen_data_sub$sitze_DIELINKE <- nrw_2004_kommunalwahlen_data_sub$PDS_Zusammen
nrw_2004_kommunalwahlen_data_sub$sitze_GRÜNE <- nrw_2004_kommunalwahlen_data_sub$Gruene_Zusammen
nrw_2004_kommunalwahlen_data_sub$sitze_AfD <- NA
nrw_2004_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
nrw_2004_kommunalwahlen_data_sub$sitze_FDP <- nrw_2004_kommunalwahlen_data_sub$FDP_Zusammen
nrw_2004_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
nrw_2004_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_2004_kommunalwahlen_data_sub$NPD)
nrw_2004_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_2004_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
nrw_2004_kommunalwahlen_data_sub <- nrw_2004_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_2004_kommunalwahlen_data_sub <-
  nrw_2004_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_2004_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_2004_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### NRW 2009 Kommunalwahlen ----
#### Load election data ----
nrw_2009_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_2009.xlsx",
  sheet = "summary"
))
nrw_2009_kommunalwahlen_data$Bezirksnummer <- as.numeric(
  nrw_2009_kommunalwahlen_data$Bezirksnummer
)
nrw_2009_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_2009_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_2009_kommunalwahlen_data <- merge(
  nrw_2009_kommunalwahlen_data,
  nrw_2009_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)

names(nrw_2009_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(nrw_2009_kommunalwahlen_data) <- str_replace_all(
  names(nrw_2009_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Delete white space in Bezirksnummer ----
nrw_2009_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_2009_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_2009_kommunalwahlen_data_sub <- nrw_2009_kommunalwahlen_data

names(nrw_2009_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_2009_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_2009_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_2009_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_2009_kommunalwahlen_data_sub[, election_year := "2009"]
nrw_2009_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_2009_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_2009_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_2009_kommunalwahlen_data_sub$AGS_8dig <- nrw_2009_kommunalwahlen_data_sub$Bezirksnummer
nrw_2009_kommunalwahlen_data_sub$Gebietsname <- nrw_2009_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_2009_kommunalwahlen_data_sub$Wähler <- nrw_2009_kommunalwahlen_data_sub$Wähler
nrw_2009_kommunalwahlen_data_sub$GültigeStimmen <- nrw_2009_kommunalwahlen_data_sub$GültigeStimmen

nrw_2009_kommunalwahlen_data_sub$abs_CDU <- nrw_2009_kommunalwahlen_data_sub$CDU
nrw_2009_kommunalwahlen_data_sub$abs_SPD <- nrw_2009_kommunalwahlen_data_sub$SPD
nrw_2009_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_2009_kommunalwahlen_data_sub$DIELINKE
nrw_2009_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_2009_kommunalwahlen_data_sub$GRÜNE
nrw_2009_kommunalwahlen_data_sub$abs_AfD <- NA
nrw_2009_kommunalwahlen_data_sub$abs_PIRATEN <- NA
nrw_2009_kommunalwahlen_data_sub$abs_FDP <- nrw_2009_kommunalwahlen_data_sub$FDP
nrw_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_2009_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_2009_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_2009_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_2009_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_2009_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_2009_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_2009_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_2009_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_2009_kommunalwahlen_data_sub$sitze_CDU <- nrw_2009_kommunalwahlen_data_sub$CDU_Zusammen
nrw_2009_kommunalwahlen_data_sub$sitze_SPD <- nrw_2009_kommunalwahlen_data_sub$SPD_Zusammen
nrw_2009_kommunalwahlen_data_sub$sitze_DIELINKE <- nrw_2009_kommunalwahlen_data_sub$DIELINKE_Zusammen
nrw_2009_kommunalwahlen_data_sub$sitze_GRÜNE <- nrw_2009_kommunalwahlen_data_sub$Gruene_Zusammen
nrw_2009_kommunalwahlen_data_sub$sitze_AfD <- NA
nrw_2009_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
nrw_2009_kommunalwahlen_data_sub$sitze_FDP <- nrw_2009_kommunalwahlen_data_sub$FDP_Zusammen
nrw_2009_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
nrw_2009_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_2009_kommunalwahlen_data_sub$NPD)
nrw_2009_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_2009_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
nrw_2009_kommunalwahlen_data_sub <- nrw_2009_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_2009_kommunalwahlen_data_sub <-
  nrw_2009_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_2009_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_2009_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

###### NRW 2014 Kommunalwahlen ----
#### Load election data ----
nrw_2014_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_2014.xlsx",
  sheet = "summary"
))
nrw_2014_kommunalwahlen_data$Bezirksnummer <- as.numeric(
  nrw_2014_kommunalwahlen_data$Bezirksnummer
)
nrw_2014_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_2014_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_2014_kommunalwahlen_data <- merge(
  nrw_2014_kommunalwahlen_data,
  nrw_2014_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)

names(nrw_2014_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(nrw_2014_kommunalwahlen_data) <- str_replace_all(
  names(nrw_2014_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Delete white space in Bezirksnummer ----
nrw_2014_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_2014_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_2014_kommunalwahlen_data_sub <- nrw_2014_kommunalwahlen_data

names(nrw_2014_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_2014_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_2014_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_2014_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_2014_kommunalwahlen_data_sub[, election_year := "2014"]
nrw_2014_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_2014_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_2014_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_2014_kommunalwahlen_data_sub$AGS_8dig <- nrw_2014_kommunalwahlen_data_sub$Bezirksnummer
nrw_2014_kommunalwahlen_data_sub$Gebietsname <- nrw_2014_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_2014_kommunalwahlen_data_sub$Wähler <- nrw_2014_kommunalwahlen_data_sub$Wähler
nrw_2014_kommunalwahlen_data_sub$GültigeStimmen <- nrw_2014_kommunalwahlen_data_sub$GültigeStimmen

nrw_2014_kommunalwahlen_data_sub$abs_CDU <- nrw_2014_kommunalwahlen_data_sub$CDU
nrw_2014_kommunalwahlen_data_sub$abs_SPD <- nrw_2014_kommunalwahlen_data_sub$SPD
nrw_2014_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_2014_kommunalwahlen_data_sub$DIELINKE
nrw_2014_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_2014_kommunalwahlen_data_sub$GRÜNE
nrw_2014_kommunalwahlen_data_sub$abs_AfD <- nrw_2014_kommunalwahlen_data_sub$AfD
nrw_2014_kommunalwahlen_data_sub$abs_PIRATEN <- nrw_2014_kommunalwahlen_data_sub$PIRATEN
nrw_2014_kommunalwahlen_data_sub$abs_FDP <- nrw_2014_kommunalwahlen_data_sub$FDP
nrw_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_2014_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_2014_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_2014_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_2014_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_2014_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_2014_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_2014_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_2014_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_2014_kommunalwahlen_data_sub$sitze_CDU <- nrw_2014_kommunalwahlen_data_sub$CDU_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_SPD <- nrw_2014_kommunalwahlen_data_sub$SPD_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_DIELINKE <- nrw_2014_kommunalwahlen_data_sub$DIELINKE_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_GRÜNE <- nrw_2014_kommunalwahlen_data_sub$Gruene_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_AfD <- nrw_2014_kommunalwahlen_data_sub$AfD_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_PIRATEN <- nrw_2014_kommunalwahlen_data_sub$PIRATEN_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_FDP <- nrw_2014_kommunalwahlen_data_sub$FDP_Zusammen
nrw_2014_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
nrw_2014_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_2014_kommunalwahlen_data_sub$NPD)
nrw_2014_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_2014_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
nrw_2014_kommunalwahlen_data_sub <- nrw_2014_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_2014_kommunalwahlen_data_sub <-
  nrw_2014_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_2014_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_2014_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)


###### NRW 2020 Kommunalwahlen ----
#### Load election data ----
nrw_2020_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_2020.xlsx",
  sheet = "summary"
))
nrw_2020_kommunalwahlen_data$Bezirksnummer <- as.numeric(
  nrw_2020_kommunalwahlen_data$Bezirksnummer
)
nrw_2020_kommunalwahlen_data_sitze <- as.data.table(read_excel(
  "raw/nrw/nrw_2020_sitze.xlsx",
  sheet = "summary"
))

# Merge Stimmen and Sitze
nrw_2020_kommunalwahlen_data <- merge(
  nrw_2020_kommunalwahlen_data,
  nrw_2020_kommunalwahlen_data_sitze,
  by.x = "Bezirksnummer",
  by.y = "Bezirksnummer"
)


#### Recoding ----
# Delete white space ----
names(nrw_2020_kommunalwahlen_data) <- str_replace_all(
  names(nrw_2020_kommunalwahlen_data),
  fixed(" "),
  ""
)
# Delete white space in Bezirksnummer ----
nrw_2020_kommunalwahlen_data$Bezirksnummer <- str_replace_all(
  nrw_2020_kommunalwahlen_data$Bezirksnummer,
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_2020_kommunalwahlen_data_sub <- nrw_2020_kommunalwahlen_data

names(nrw_2020_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_2020_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_2020_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_2020_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_2020_kommunalwahlen_data_sub[, election_year := "2020"]
nrw_2020_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_2020_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_2020_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_2020_kommunalwahlen_data_sub[nrw_2020_kommunalwahlen_data_sub == "-"] <- NA

nrw_2020_kommunalwahlen_data_sub$AGS_8dig <- nrw_2020_kommunalwahlen_data_sub$Bezirksnummer
nrw_2020_kommunalwahlen_data_sub$Gebietsname <- nrw_2020_kommunalwahlen_data_sub$`Bezirksname.x`
nrw_2020_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_2020_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_2020_kommunalwahlen_data_sub$Wähler <- nrw_2020_kommunalwahlen_data_sub$"Wähler/-inneninsgesamt"
nrw_2020_kommunalwahlen_data_sub$GültigeStimmen <- nrw_2020_kommunalwahlen_data_sub$GültigeStimmen

nrw_2020_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$CDU
)
nrw_2020_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$SPD
)
nrw_2020_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$DIELINKE
)
nrw_2020_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$GRÜNE
)
nrw_2020_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$AfD
)
nrw_2020_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$PIRATEN
)
nrw_2020_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$FDP
)
nrw_2020_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_2020_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_2020_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_2020_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_2020_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_2020_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_2020_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_2020_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_2020_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_2020_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$CDU_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$SPD_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$DIELINKE_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$Gruene_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_AfD <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$AfD_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_PIRATEN <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$PIRATEN_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$FDP_Zusammen
)
nrw_2020_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
nrw_2020_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_2020_kommunalwahlen_data_sub$NPD)
nrw_2020_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_2020_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA


# Creating new dataframe with selected vars ----
nrw_2020_kommunalwahlen_data_sub <- nrw_2020_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_2020_kommunalwahlen_data_sub <-
  nrw_2020_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_2020_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_2020_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_2020_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

# Fix AGS ----
nrw_2020_kommunalwahlen_data_sub$AGS_8dig <- paste(
  "5",
  nrw_2020_kommunalwahlen_data_sub$AGS_8dig,
  sep = ""
)

###### NRW Kommunalwahlen for kreisfreie Städte ----
#### Load election data ----
nrw_kreisfreie_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/nrw/nrw_kreisfreie_staedte.xlsx",
  sheet = "summary"
))


#### Recoding ----
# Delete white space ----
names(nrw_kreisfreie_kommunalwahlen_data) <- str_replace_all(
  names(nrw_kreisfreie_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data

names(nrw_kreisfreie_kommunalwahlen_data_sub)

# Filter Kreise and Regierungsbezirke ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data_sub %>%
  filter(
    nchar(ags) > 3,
    !grepl("Kreis", gebiet)
  )

# Fix AGS ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data_sub %>%
  mutate(
    ags = paste0(ags, "000")
  )

# Creating non-existing variables ----
nrw_kreisfreie_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_kreisfreie_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_kreisfreie_kommunalwahlen_data_sub[, Gebietsname := ""]

nrw_kreisfreie_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_kreisfreie_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_kreisfreie_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_kreisfreie_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_kreisfreie_kommunalwahlen_data_sub$Wahlberechtigte
nrw_kreisfreie_kommunalwahlen_data_sub$Wähler <- nrw_kreisfreie_kommunalwahlen_data_sub$Wähler
nrw_kreisfreie_kommunalwahlen_data_sub$election_year <- nrw_kreisfreie_kommunalwahlen_data_sub$year
nrw_kreisfreie_kommunalwahlen_data_sub$AGS_8dig <- nrw_kreisfreie_kommunalwahlen_data_sub$ags
nrw_kreisfreie_kommunalwahlen_data_sub$Gebietsname <- nrw_kreisfreie_kommunalwahlen_data_sub$gebiet
nrw_kreisfreie_kommunalwahlen_data_sub$GültigeStimmen <- nrw_kreisfreie_kommunalwahlen_data_sub$GültigeStimmen

nrw_kreisfreie_kommunalwahlen_data_sub$abs_CDU <- nrw_kreisfreie_kommunalwahlen_data_sub$CDU
nrw_kreisfreie_kommunalwahlen_data_sub$abs_SPD <- nrw_kreisfreie_kommunalwahlen_data_sub$SPD
nrw_kreisfreie_kommunalwahlen_data_sub$abs_DIELINKE <- nrw_kreisfreie_kommunalwahlen_data_sub$DIELINKE
nrw_kreisfreie_kommunalwahlen_data_sub$abs_GRÜNE <- nrw_kreisfreie_kommunalwahlen_data_sub$GRÜNE
nrw_kreisfreie_kommunalwahlen_data_sub$abs_AfD <- nrw_kreisfreie_kommunalwahlen_data_sub$AfD
nrw_kreisfreie_kommunalwahlen_data_sub$abs_PIRATEN <- nrw_kreisfreie_kommunalwahlen_data_sub$PIRATEN
nrw_kreisfreie_kommunalwahlen_data_sub$abs_FDP <- nrw_kreisfreie_kommunalwahlen_data_sub$FDP
nrw_kreisfreie_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

nrw_kreisfreie_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

nrw_kreisfreie_kommunalwahlen_data_sub$sitze_CDU <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_SPD <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_AfD <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_FDP <- NA
nrw_kreisfreie_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Aachen 2014 and 2020 ----
# The two Aachen rows of the prepared "summary" sheet were typed in by hand in
# September 2024 and hold other elections in shifted columns: 2014 the
# Oberbürgermeisterwahl, 2020 the Städteregionstag result in the city. They are
# replaced by the official Stadtratswahl results from IT.NRW
# (raw/nrw/aachen_ratswahl/: the 2020 result with 2014 as comparison column,
# seats on page 2). Die PARTEI, Volt, ÖDP, REP and the Wählergruppen go to
# `other`, as for every NRW city in this block. The guard on the hand-typed
# voter counts stops the run if the sheet is ever corrected.
aachen_ratswahl <- tibble::tribble(
  ~year, ~hand_typed_voters, ~eligible, ~voters, ~valid,
  ~CDU, ~SPD, ~GRUENE, ~FDP, ~LINKE, ~AfD, ~PIRATEN, ~rest,
  ~seats, ~s_CDU, ~s_SPD, ~s_GRUENE, ~s_FDP, ~s_LINKE, ~s_AfD, ~s_PIRATEN,
  # 2014: rest = Die PARTEI 436 + Sonstige 4,218
  "2014", 102683, 194455, 102544, 101452,
  36872, 26382, 16778, 4523, 6170, 2572, 3501, 436 + 4218,
  76, 28, 20, 13, 3, 5, 2, 3,
  # 2020: rest = Die PARTEI 2,295 + ÖDP 673 + Volt 3,784 + Wählergruppe 1 1,632 + 2 45
  "2020", 102525, 192502, 102781, 101863,
  25268, 18676, 34712, 5042, 4694, 3816, 1226, 2295 + 673 + 3784 + 1632 + 45,
  58, 14, 11, 20, 3, 3, 2, 1
)
stopifnot(with(
  aachen_ratswahl,
  CDU + SPD + GRUENE + FDP + LINKE + AfD + PIRATEN + rest == valid &
    s_CDU + s_SPD + s_GRUENE + s_FDP + s_LINKE + s_AfD + s_PIRATEN <= seats
))
# the sitze_* columns of this block are logical NA; set() would coerce a seat
# count to TRUE, so make them numeric first
for (cn in grep("^sitze_", names(nrw_kreisfreie_kommunalwahlen_data_sub), value = TRUE)) {
  set(nrw_kreisfreie_kommunalwahlen_data_sub, j = cn,
      value = as.numeric(nrw_kreisfreie_kommunalwahlen_data_sub[[cn]]))
}
stopifnot(vapply(
  c("Wahlberechtigteinsgesamt", "Wähler", "GültigeStimmen",
    paste0("abs_", c("CDU", "SPD", "GRÜNE", "FDP", "DIELINKE", "AfD", "PIRATEN"))),
  function(cn) is.numeric(nrw_kreisfreie_kommunalwahlen_data_sub[[cn]]), logical(1)
))
for (i in seq_len(nrow(aachen_ratswahl))) {
  a <- aachen_ratswahl[i, ]
  r <- which(
    nrw_kreisfreie_kommunalwahlen_data_sub$AGS_8dig == "05313000" &
      as.character(nrw_kreisfreie_kommunalwahlen_data_sub$election_year) == a$year
  )
  stopifnot(
    length(r) == 1,
    nrw_kreisfreie_kommunalwahlen_data_sub$Wähler[r] == a$hand_typed_voters
  )
  set(nrw_kreisfreie_kommunalwahlen_data_sub, r, "Wahlberechtigteinsgesamt", a$eligible)
  set(nrw_kreisfreie_kommunalwahlen_data_sub, r, "Wähler", a$voters)
  set(nrw_kreisfreie_kommunalwahlen_data_sub, r, "GültigeStimmen", a$valid)
  for (p in list(
    c("CDU", "CDU"), c("SPD", "SPD"), c("GRÜNE", "GRUENE"), c("FDP", "FDP"),
    c("DIELINKE", "LINKE"), c("AfD", "AfD"), c("PIRATEN", "PIRATEN")
  )) {
    set(nrw_kreisfreie_kommunalwahlen_data_sub, r, paste0("abs_", p[1]), a[[p[2]]])
    set(nrw_kreisfreie_kommunalwahlen_data_sub, r, paste0("sitze_", p[1]), a[[paste0("s_", p[2])]])
  }
}

# Creating new dataframe with selected vars ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_kreisfreie_kommunalwahlen_data_sub <-
  nrw_kreisfreie_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_kreisfreie_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_kreisfreie_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_kreisfreie_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

# Filter Hochsauerlandkreis ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data_sub %>%
  filter(!AGS_8dig == "05958000")

# Filter 1989 ----
nrw_kreisfreie_kommunalwahlen_data_sub <- nrw_kreisfreie_kommunalwahlen_data_sub %>%
  filter(!election_year == "1989")


###### NRW 2025 Kommunalwahlen ----
#### Load election data ----
nrw_2025_kommunalwahlen_data <- as.data.table(
  read_delim("raw/nrw/nrw_2025.csv", delim = ";", col_types = "c") |>

    # add kreisfreie Städte
    bind_rows(
      read_delim("raw/nrw/nrw_2025_kreise.csv", delim = ";", col_types = "c") |>
        filter(str_detect(`Verwaltungsbezirks-Name`, "Krfr"))
    )
)

nrw_2025_kommunalwahlen_data_sitze <- as.data.table(
  read_delim(
    "raw/nrw/nrw_2025_sitze.csv",
    delim = ";",
    skip = 3,
    col_types = "c"
  ) |>

    # add kreisfreie Städte
    bind_rows(
      read_delim(
        "raw/nrw/nrw_2025_sitze_kreise.csv",
        delim = ";",
        skip = 3,
        col_types = "c"
      ) |>
        filter(str_detect(`Verwaltungsbezirks-Name`, "Krfr"))
    )
) |>
  rename_with(~ paste0(.x, "_sitze"))

# Merge Stimmen and Sitze
nrw_2025_kommunalwahlen_data <- merge(
  nrw_2025_kommunalwahlen_data,
  nrw_2025_kommunalwahlen_data_sitze,
  by.x = "Verwaltungsbezirks-Nr.",
  by.y = "Verwaltungsbezirks-Nr._sitze"
)


#### Recoding ----
# Delete white space ----
names(nrw_2025_kommunalwahlen_data) <- str_replace_all(
  names(nrw_2025_kommunalwahlen_data),
  fixed(" "),
  ""
)
# Delete white space in Bezirksnummer ----
nrw_2025_kommunalwahlen_data$"Verwaltungsbezirks-Nr." <- str_replace_all(
  nrw_2025_kommunalwahlen_data$"Verwaltungsbezirks-Nr.",
  fixed(" "),
  ""
)

# Create new dataframe ----
nrw_2025_kommunalwahlen_data_sub <- nrw_2025_kommunalwahlen_data

names(nrw_2025_kommunalwahlen_data_sub)

# Creating non-existing variables ----
nrw_2025_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
nrw_2025_kommunalwahlen_data_sub[, Bundesland := "NRW"]
nrw_2025_kommunalwahlen_data_sub[, Gebietsname := ""]
nrw_2025_kommunalwahlen_data_sub[, election_year := "2025"]
nrw_2025_kommunalwahlen_data_sub[, election_type := "Kommunalwahl"]
nrw_2025_kommunalwahlen_data_sub[, IDIRB := ""]
nrw_2025_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
nrw_2025_kommunalwahlen_data_sub[nrw_2025_kommunalwahlen_data_sub == "-"] <- NA

nrw_2025_kommunalwahlen_data_sub$AGS_8dig <- nrw_2025_kommunalwahlen_data_sub$"Verwaltungsbezirks-Nr."
nrw_2025_kommunalwahlen_data_sub$Gebietsname <- nrw_2025_kommunalwahlen_data_sub$`Verwaltungsbezirks-Name`
nrw_2025_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- nrw_2025_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
nrw_2025_kommunalwahlen_data_sub$Wähler <- nrw_2025_kommunalwahlen_data_sub$"Wähler/-innen"
nrw_2025_kommunalwahlen_data_sub$GültigeStimmen <- nrw_2025_kommunalwahlen_data_sub$GültigeStimmen

nrw_2025_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$CDU
)
nrw_2025_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$SPD
)
nrw_2025_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$DieLinke
)
nrw_2025_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$GRÜNE
)
nrw_2025_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$AfD
)
nrw_2025_kommunalwahlen_data_sub$abs_PIRATEN <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$PIRATEN
)
nrw_2025_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$FDP
)
nrw_2025_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$FREIEWÄHLER
)
nrw_2025_kommunalwahlen_data_sub$abs_BSW <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$BSW
)

nrw_2025_kommunalwahlen_data_sub$gew_CDU <- NA
nrw_2025_kommunalwahlen_data_sub$gew_SPD <- NA
nrw_2025_kommunalwahlen_data_sub$gew_DIELINKE <- NA
nrw_2025_kommunalwahlen_data_sub$gew_GRÜNE <- NA
nrw_2025_kommunalwahlen_data_sub$gew_AfD <- NA
nrw_2025_kommunalwahlen_data_sub$gew_PIRATEN <- NA
nrw_2025_kommunalwahlen_data_sub$gew_FDP <- NA
nrw_2025_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
nrw_2025_kommunalwahlen_data_sub$gew_BSW <- NA
# Die Heimat ("Heimat") and Der III. Weg ("III.Weg") each stood in one Gemeinde
nrw_2025_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(nrw_2025_kommunalwahlen_data_sub$Heimat)
nrw_2025_kommunalwahlen_data_sub$abs_III_WEG <- as.numeric(nrw_2025_kommunalwahlen_data_sub$III.Weg)
nrw_2025_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
nrw_2025_kommunalwahlen_data_sub$gew_III_WEG <- NA
nrw_2025_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- as.numeric(nrw_2025_kommunalwahlen_data_sub$Heimat_sitze)
nrw_2025_kommunalwahlen_data_sub$sitze_III_WEG <- as.numeric(nrw_2025_kommunalwahlen_data_sub$III.Weg_sitze)

nrw_2025_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$CDU_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$SPD_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$DieLinke_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$GRÜNE_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_AfD <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$AfD_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_PIRATEN <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$PIRATEN_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$FDP_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$FREIEWÄHLER_sitze
)
nrw_2025_kommunalwahlen_data_sub$sitze_BSW <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$BSW_sitze
)


# Creating new dataframe with selected vars ----
nrw_2025_kommunalwahlen_data_sub <- nrw_2025_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  abs_III_WEG,
  gew_NPD_HEIMAT,
  gew_III_WEG,
  sitze_NPD_HEIMAT,
  sitze_III_WEG
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

nrw_2025_kommunalwahlen_data_sub <-
  nrw_2025_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
nrw_2025_kommunalwahlen_data_sub$Turnout <- as.numeric(
  nrw_2025_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(nrw_2025_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

# Fix AGS ----
nrw_2025_kommunalwahlen_data_sub$AGS_8dig <- paste(
  "05",
  nrw_2025_kommunalwahlen_data_sub$AGS_8dig,
  sep = ""
)


###### NRW 1969-1989 Kommunalwahlen ----
# City and municipal councils of 1969, 1975, 1979, 1984 and 1989 from the
# volumes "Kommunalwahlen ... Ergebnisse nach Gemeinden" of the Landesamt
# (transcribed for GERDA, December 2026). 1969 is on the boundaries of
# 1 January 1970 (1,274 units), later years after the reform of 1975. The Kreis
# rows of the same tables are the Kreistagswahl and go to the county dataset
# only. Reading, checks and caveats: historical_councils_1969_1990.R and
# raw/nrw/historical_1969_1989/README.md.
source(here::here("code/municipality_elections/historical_councils_1969_1990.R"))
nrw_hist_kommunalwahlen_data_sub <- hist_nrw_municipal()


####### Merge files and save overall output for NRW ----
# Merge
nrw_kommunalwahlen <- rbindlist(
  list(
    nrw_2025_kommunalwahlen_data_sub,
    nrw_2020_kommunalwahlen_data_sub,
    nrw_2014_kommunalwahlen_data_sub,
    nrw_2009_kommunalwahlen_data_sub,
    nrw_2004_kommunalwahlen_data_sub,
    nrw_1999_kommunalwahlen_data_sub,
    nrw_1994_kommunalwahlen_data_sub,
    nrw_kreisfreie_kommunalwahlen_data_sub,
    nrw_hist_kommunalwahlen_data_sub
  ),
  fill = TRUE
) %>%
  filter(!grepl("Städteregion", Gebietsname)) %>%
  arrange(election_year, AGS_8dig)


# Replace INF at Turnout
nrw_kommunalwahlen$Turnout <- str_replace_all(
  nrw_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
nrw_kommunalwahlen[nrw_kommunalwahlen == "-"] <- NA

# Fix AGS
nrw_kommunalwahlen$AGS_8dig <- stri_pad_left(
  nrw_kommunalwahlen$AGS_8dig,
  8,
  "0"
)

# Aachen has been 05334002 (Städteregion Aachen) since 21 October 2009; the
# IT.NRW kreisfreie-Städte tables still list it under the old code 05313000.
# The 30 August 2009 election predates the change and keeps the old code.
aachen_new_code <- nrw_kommunalwahlen$AGS_8dig == "05313000" &
  as.integer(as.character(nrw_kommunalwahlen$election_year)) >= 2014
stopifnot(sum(aachen_new_code) == 3) # 2014, 2020, 2025
nrw_kommunalwahlen$AGS_8dig[aachen_new_code] <- "05334002"

# Reorder
nrw_kommunalwahlen <- nrw_kommunalwahlen %>%
  arrange(election_year, AGS_8dig)

# Save
#write_csv(nrw_kommunalwahlen, here::here("output/nrw_kommunalwahlen.csv"))

######### SAARLAND ----
###### Saarland  Kommunalwahlen 1984 - 2019 ----
#### Load election data ----
saarland_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/saarland/saarland_grw.xlsx",
  sheet = "summary"
))

names(saarland_kommunalwahlen_data)


#### Recoding ----
# Delete white space ----
names(saarland_kommunalwahlen_data) <- str_replace_all(
  names(saarland_kommunalwahlen_data),
  fixed(" "),
  ""
)

# Create new dataframe ----
saarland_kommunalwahlen_data_sub <- saarland_kommunalwahlen_data

names(saarland_kommunalwahlen_data_sub)

# Creating non-existing variables ----
saarland_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
saarland_kommunalwahlen_data_sub[, Bundesland := "Saarland"]
saarland_kommunalwahlen_data_sub[, Gebietsname := ""]
saarland_kommunalwahlen_data_sub[, election_year := ""]
saarland_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
saarland_kommunalwahlen_data_sub[, IDIRB := ""]
saarland_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
saarland_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- saarland_kommunalwahlen_data_sub$Wahlberechtigte
saarland_kommunalwahlen_data_sub$Wähler <- saarland_kommunalwahlen_data_sub$Wähler
saarland_kommunalwahlen_data_sub$AGS_8dig <- saarland_kommunalwahlen_data_sub$AGS
saarland_kommunalwahlen_data_sub$Gebietsname <- saarland_kommunalwahlen_data_sub$Regionalverband
saarland_kommunalwahlen_data_sub$election_year <- saarland_kommunalwahlen_data_sub$Jahr
saarland_kommunalwahlen_data_sub$GültigeStimmen <- saarland_kommunalwahlen_data_sub$GültigeStimmen

saarland_kommunalwahlen_data_sub$abs_CDU <- saarland_kommunalwahlen_data_sub$CDU_abs
saarland_kommunalwahlen_data_sub$abs_SPD <- saarland_kommunalwahlen_data_sub$SPD_abs
saarland_kommunalwahlen_data_sub$abs_DIELINKE <- saarland_kommunalwahlen_data_sub$DIELINKE_abs
saarland_kommunalwahlen_data_sub$abs_GRÜNE <- saarland_kommunalwahlen_data_sub$GRÜNE
saarland_kommunalwahlen_data_sub$abs_AfD <- saarland_kommunalwahlen_data_sub$AfD_abs
saarland_kommunalwahlen_data_sub$abs_PIRATEN <- NA
saarland_kommunalwahlen_data_sub$abs_FDP <- saarland_kommunalwahlen_data_sub$FDP_abs
saarland_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

saarland_kommunalwahlen_data_sub$gew_CDU <- NA
saarland_kommunalwahlen_data_sub$gew_SPD <- NA
saarland_kommunalwahlen_data_sub$gew_DIELINKE <- NA
saarland_kommunalwahlen_data_sub$gew_GRÜNE <- NA
saarland_kommunalwahlen_data_sub$gew_AfD <- NA
saarland_kommunalwahlen_data_sub$gew_PIRATEN <- NA
saarland_kommunalwahlen_data_sub$gew_FDP <- NA
saarland_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

# NPD: the summary sheet is GRW_8419_Gemeinden.xlsx with an AGS column inserted
# as column 2, and the NPD column lost its header there. Take it by position,
# proven against the source's own header and values (see same_cols()).
saarland_grw_src <- read_excel(
  "raw/saarland/GRW_8419_Gemeinden.xlsx",
  col_names = FALSE,
  col_types = "text"
)
sl_npd_pos <- src_label_col(saarland_grw_src, "NPD") + 1L
stopifnot(same_cols(
  saarland_kommunalwahlen_data,
  saarland_grw_src,
  pos = c(match(c("GültigeStimmen", "SPD_abs", "CDU_abs"), names(saarland_kommunalwahlen_data)), sl_npd_pos),
  offset = -1L
))
saarland_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(saarland_kommunalwahlen_data_sub[[sl_npd_pos]])
saarland_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA

# Seats: the GRW seat file covers only 2019, while this frame holds 1984-2019.
# Build an AGS->seats lookup (52 municipalities) and assign only to 2019 rows so
# the single-year seats are not stamped onto earlier years of the same AGS.
saarland_grw_sitze_2019 <- as.data.table(read_excel(
  "raw/saarland/GRW_Sitzverteilung_2019.xlsx",
  sheet = "Tabelle1",
  skip = 1
))
saarland_grw_sitze_2019 <- saarland_grw_sitze_2019[
  !is.na(`Regional-schlüssel`) &
    suppressWarnings(as.numeric(`Regional-schlüssel`)) >= 10000
]
saarland_grw_sitze_2019[,
  AGS_8dig := paste0("10", sprintf("%06d", as.numeric(`Regional-schlüssel`)))
]
sl_mi <- match(
  saarland_kommunalwahlen_data_sub$AGS_8dig,
  saarland_grw_sitze_2019$AGS_8dig
)
sl_is2019 <- as.character(saarland_kommunalwahlen_data_sub$election_year) == "2019"
sl_seat <- function(col) {
  ifelse(sl_is2019, as.numeric(saarland_grw_sitze_2019[[col]][sl_mi]), NA_real_)
}
saarland_kommunalwahlen_data_sub$sitze_CDU <- sl_seat("CDU")
saarland_kommunalwahlen_data_sub$sitze_SPD <- sl_seat("SPD")
saarland_kommunalwahlen_data_sub$sitze_DIELINKE <- sl_seat("DIE LINKE")
saarland_kommunalwahlen_data_sub$sitze_GRÜNE <- sl_seat("GRÜNE")
saarland_kommunalwahlen_data_sub$sitze_AfD <- sl_seat("AfD")
saarland_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
saarland_kommunalwahlen_data_sub$sitze_FDP <- sl_seat("FDP")
saarland_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
saarland_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA # the 2019 seat file has no NPD column

# Creating new dataframe with selected vars ----
saarland_kommunalwahlen_data_sub <- saarland_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


###### Saarland  Kommunalwahlen 2024----
#### Load election data ----
saarland_2024_kommunalwahlen_data <- read_delim(
  "raw/saarland/saarland_2024.csv",
  delim = ";",
  skip = 2
)

names(saarland_2024_kommunalwahlen_data)


#### Recoding ----

# Create new dataframe ----
saarland_2024_kommunalwahlen_data_sub <- saarland_2024_kommunalwahlen_data |>
  filter(str_detect(Nr, "[:digit:]{5}")) |>

  # Creating non-existing variables ----
  mutate(
    AGS_8dig = paste0("100", Nr),
    Bundesland = "Saarland",
    election_year = 2024,
    election_type = "Kommunalwahlen",
    IDIRB = "",
    IDBA = "",

    # fix Freie Wähler
    across(starts_with("Freie Wähler", ignore.case = T), ~ as.numeric(.x)),

    FREIEWÄHLER = rowSums(
      across(starts_with("Freie Wähler", ignore.case = T)),
      na.rm = TRUE
    )
  ) |>

  # Renaming existing variables ----
  rename(
    Gebietsname = Gebiet,
    Wahlberechtigteinsgesamt = Wahlberechtigte,
    Wähler = Wähler,
    GültigeStimmen = Gültige,
    abs_CDU = `Christlich Demokratische Union Deutschlands`,
    abs_SPD = `Sozialdemokratische Partei Deutschlands`,
    abs_DIELINKE = `DIE LINKE`,
    abs_GRÜNE = `BÜNDNIS 90/DIE GRÜNEN`,
    abs_AfD = `Alternative für Deutschland`,
    abs_FDP = `Freie Demokratische Partei`,
    abs_DiePARTEI = `Partei für Arbeit, Rechtsstaat, Tierschutz, Elitenförderung und basisdemokratische Initiative`,
    abs_FREIEWÄHLER = FREIEWÄHLER,
    abs_BSW = `Bündnis Sahra Wagenknecht - Vernunft und Gerechtigkeit`
  ) |>

  mutate(
    sitze_PIRATEN = NA,
    abs_PIRATEN = NA,
    across(matches("^(abs|Wahl|Wähl|Gült)"), ~ as.numeric(.x))
  ) |>

  as.data.table()

saarland_2024_kommunalwahlen_data_sub$gew_CDU <- NA
saarland_2024_kommunalwahlen_data_sub$gew_SPD <- NA
saarland_2024_kommunalwahlen_data_sub$gew_DIELINKE <- NA
saarland_2024_kommunalwahlen_data_sub$gew_GRÜNE <- NA
saarland_2024_kommunalwahlen_data_sub$gew_AfD <- NA
saarland_2024_kommunalwahlen_data_sub$gew_PIRATEN <- NA
saarland_2024_kommunalwahlen_data_sub$gew_FDP <- NA
saarland_2024_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
saarland_2024_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
saarland_2024_kommunalwahlen_data_sub$gew_BSW <- NA

names(saarland_2024_kommunalwahlen_data_sub)

saarland_2024_kommunalwahlen_data_sub$sitze_CDU <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_SPD <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_AfD <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_FDP <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
saarland_2024_kommunalwahlen_data_sub$sitze_BSW <- NA

# Creating new dataframe with selected vars ----
saarland_2024_kommunalwahlen_data_sub <- saarland_2024_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_BSW
)]


####### Merge files and save overall output for Saarland ----
# Merge
saarland_kommunalwahlen_data_sub <- rbindlist(
  list(
    saarland_2024_kommunalwahlen_data_sub,
    saarland_kommunalwahlen_data_sub
  ),
  fill = TRUE
)

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

saarland_kommunalwahlen_data_sub <-
  saarland_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
saarland_kommunalwahlen_data_sub$Turnout <- as.numeric(
  saarland_kommunalwahlen_data_sub$Wähler
) /
  as.numeric(saarland_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt)

saarland_kommunalwahlen_data_sub <- saarland_kommunalwahlen_data_sub[
  with(saarland_kommunalwahlen_data_sub, order(election_year, AGS_8dig)),
]


####### Merge files and save overall output for Saarland ----

# Save
#write_csv(saarland_kommunalwahlen_data_sub, here::here("output/saarland_kommunalwahlen.csv"))

######### SACHSEN-ANHALT ----

# Helper: in every Sachsen-Anhalt sheet each party's seat count sits exactly two
# columns to the right of its vote-count column (layout absolut | % | Sitze
# [| dar. Frauen]). The Sitze columns are unnamed on read, so index them
# positionally as +2 from the (named) vote column. Returns NA if the vote column
# is absent or ambiguous. Values are the same ones the block already reads for
# abs_*, so seat availability mirrors vote availability per year.
sa_seat_at <- function(df, party_col) {
  i <- which(names(df) == party_col)
  if (length(i) != 1) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[i[1] + 2]]))
}

# Election dates (December 2026). The StaLA workbook keeps, per period sheet,
# one election per Gemeinde as of the end of the period: its most recent one.
# The sheets "2001-2004" and "2005-2010" therefore mix the general elections
# with merger and repeat elections held on other days, and the per-state date
# table below (one date per state-year) dated all of them to the general
# election: 98 rows of 2005-2010 had a wrong or missing date (e.g. Arendsee
# 06.12.2009 as 07.06.2009). The sheet "2014-2015" has no date column; two of
# its rows are Naumburg (15.06.2014) and Stendal (repeat election of
# 21.06.2015). Each Sachsen-Anhalt row now carries the source's own date in
# `sa_date`, which replaces the table's date after the join. Rows of sheets
# without dates (1994, 1999, 2019) keep the date of the general election.
# Official Landeswahlleitung data files (gw09dat1, gw14dat1), downloaded
# 2026-12-01, manifest in raw/sachsen_anhalt/landeswahlleitung_gemeinderat/.
sa_lwl_dir <- "raw/sachsen_anhalt/landeswahlleitung_gemeinderat"
read_sa_lwl <- function(file) {
  d <- as.data.table(read_delim(
    file.path(sa_lwl_dir, file),
    delim = ";", locale = locale(encoding = "ISO-8859-1"),
    col_types = cols(.default = col_character()), trim_ws = TRUE
  ))
  setnames(d, trimws(names(d)))
  d
}
# gw files leave a list that did not stand blank; the workbook writes 0
sa_num0 <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.na(x)] <- 0
  x
}

###### Sachsen-Anhalt 1994 Kommunalwahlen ----
#### Load election data ----

sachsen_anhalt_1994_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "1994"
))

#### Delete white space ----
names(sachsen_anhalt_1994_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_1994_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_anhalt_1994_kommunalwahlen_data_sub <- sachsen_anhalt_1994_kommunalwahlen_data

names(sachsen_anhalt_1994_kommunalwahlen_data_sub)

# Creating non-existing variables ----
sachsen_anhalt_1994_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_1994_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_1994_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_1994_kommunalwahlen_data_sub[, election_year := "1994"]
sachsen_anhalt_1994_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_1994_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_1994_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_1994_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_1994_kommunalwahlen_data_sub$AGS
sachsen_anhalt_1994_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_1994_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_1994_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_1994_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_1994_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_1994_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_1994_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_CDU <- sachsen_anhalt_1994_kommunalwahlen_data_sub$CDU
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_SPD <- sachsen_anhalt_1994_kommunalwahlen_data_sub$SPD
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_1994_kommunalwahlen_data_sub$PDS
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_1994_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_AfD <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_1994_kommunalwahlen_data_sub$FDP
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_1994_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_1994_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_1994_kommunalwahlen_data_sub, "PDS")
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_1994_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_AfD <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_1994_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_anhalt_1994_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
sachsen_anhalt_1994_kommunalwahlen_data_sub <- sachsen_anhalt_1994_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_1994_kommunalwahlen_data_sub <-
  sachsen_anhalt_1994_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_1994_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_1994_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 1999 Kommunalwahlen ----
#### Load election data ----

sachsen_anhalt_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "1999"
))

#### Delete white space ----
names(sachsen_anhalt_1999_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_anhalt_1999_kommunalwahlen_data_sub <- sachsen_anhalt_1999_kommunalwahlen_data

names(sachsen_anhalt_1999_kommunalwahlen_data_sub)

# Creating non-existing variables ----
sachsen_anhalt_1999_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_1999_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_1999_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_1999_kommunalwahlen_data_sub[, election_year := "1999"]
sachsen_anhalt_1999_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_1999_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_1999_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_1999_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_1999_kommunalwahlen_data_sub$AGS
sachsen_anhalt_1999_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_1999_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_1999_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_1999_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_1999_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_1999_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_1999_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_CDU <- sachsen_anhalt_1999_kommunalwahlen_data_sub$CDU
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_SPD <- sachsen_anhalt_1999_kommunalwahlen_data_sub$SPD
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_1999_kommunalwahlen_data_sub$PDS
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_1999_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_AfD <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_1999_kommunalwahlen_data_sub$FDP
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_1999_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_1999_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_1999_kommunalwahlen_data_sub, "PDS")
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_1999_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_AfD <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_1999_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_anhalt_1999_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
sachsen_anhalt_1999_kommunalwahlen_data_sub <- sachsen_anhalt_1999_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_1999_kommunalwahlen_data_sub <-
  sachsen_anhalt_1999_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_1999_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_1999_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 2004 Kommunalwahlen ----
#### Load election data ----
sachsen_anhalt_2004_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "2001-2004"
))

#### Delete white space ----
names(sachsen_anhalt_2004_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_2004_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
# The sheet holds the 13.06.2004 election (1,121 Gemeinden) and, for six
# Gemeinden whose latest election of 2001-2004 came earlier (merger
# elections), that earlier election. Until December 2026 only 13.06.2004 was
# kept; the six now enter under their own year and date. Rows without a date
# are the sheet's footer.
sachsen_anhalt_2004_kommunalwahlen_data_sub <- sachsen_anhalt_2004_kommunalwahlen_data %>%
  dplyr::filter(!is.na(Datum), !is.na(AGS))
stopifnot(
  nrow(sachsen_anhalt_2004_kommunalwahlen_data_sub) == 1127,
  sum(as.Date(sachsen_anhalt_2004_kommunalwahlen_data_sub$Datum) == as.Date("2004-06-13")) == 1121
)

names(sachsen_anhalt_2004_kommunalwahlen_data_sub)

# Creating non-existing variables ----
sachsen_anhalt_2004_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_2004_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, election_year := format(Datum, "%Y")]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, sa_date := format(Datum, "%Y-%m-%d")]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_2004_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_2004_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_2004_kommunalwahlen_data_sub$AGS
sachsen_anhalt_2004_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_2004_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_2004_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_2004_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_2004_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_2004_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_2004_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_CDU <- sachsen_anhalt_2004_kommunalwahlen_data_sub$CDU
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_SPD <- sachsen_anhalt_2004_kommunalwahlen_data_sub$SPD
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_2004_kommunalwahlen_data_sub$PDS
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_2004_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_AfD <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_2004_kommunalwahlen_data_sub$FDP
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_2004_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_2004_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_2004_kommunalwahlen_data_sub, "PDS")
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_2004_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_AfD <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_2004_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_anhalt_2004_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
sachsen_anhalt_2004_kommunalwahlen_data_sub <- sachsen_anhalt_2004_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sa_date
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_2004_kommunalwahlen_data_sub <-
  sachsen_anhalt_2004_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_2004_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_2004_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 2009 Kommunalwahlen ----
#### Load election data ----
sachsen_anhalt_2009_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "2005-2010"
))

#### Delete white space ----
names(sachsen_anhalt_2009_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_2009_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
# One row per Gemeinde of about 2011, its latest election of 2005-2010: 119 of
# the 07.06.2009 election and 100 merger elections held on other days. The
# other 687 Gemeinden of 07.06.2009 are added from gw09dat1 below.
sachsen_anhalt_2009_kommunalwahlen_data_sub <- sachsen_anhalt_2009_kommunalwahlen_data %>%
  dplyr::filter(!is.na(Datum), !is.na(AGS)) %>%
  dplyr::mutate(
    election_year = lubridate::year(Datum),
    sa_date = format(Datum, "%Y-%m-%d")
  )
stopifnot(nrow(sachsen_anhalt_2009_kommunalwahlen_data_sub) == 219,
          nrow(sachsen_anhalt_2009_kommunalwahlen_data) == 219)

# Creating non-existing variables ----
sachsen_anhalt_2009_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_2009_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_2009_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_2009_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_2009_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_2009_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_2009_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_2009_kommunalwahlen_data_sub$AGS
sachsen_anhalt_2009_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_2009_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_2009_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_2009_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_2009_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_2009_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_2009_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_CDU <- sachsen_anhalt_2009_kommunalwahlen_data_sub$CDU
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_SPD <- sachsen_anhalt_2009_kommunalwahlen_data_sub$SPD
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_2009_kommunalwahlen_data_sub$LINKE
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_2009_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_AfD <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_2009_kommunalwahlen_data_sub$FDP
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_2009_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_2009_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_2009_kommunalwahlen_data_sub, "LINKE")
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_2009_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_AfD <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_2009_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_anhalt_2009_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
sachsen_anhalt_2009_kommunalwahlen_data_sub <- sachsen_anhalt_2009_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sa_date
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_2009_kommunalwahlen_data_sub <-
  sachsen_anhalt_2009_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_2009_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_2009_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 07.06.2009 Gemeinderatswahl (Landeswahlleitung gw09dat1) ----
# The sheet "2005-2010" above holds only 119 of the 806 Gemeinden that voted on
# 07.06.2009: most others were merged in 2009-2011 and the sheet keeps each
# merged Gemeinde's later election instead. gw09dat1 has all 806 under the
# codes of election day. Its 119 rows that the sheet also has must agree with
# the sheet in electorate, voters, valid votes and the five parties' votes and
# seats; the other 687 are added. Party codes (DSB_GR_2009.pdf): D01 CDU,
# D02 DIE LINKE, D03 SPD, D04 FDP, D05 GRÜNE; the other lists (NPD, DSU,
# Wählergruppen, Einzelbewerber, ...) fall into `other`, as in the sheet's rows.
# Note from DSB_GR_2009.pdf: Sandersdorf-Brehna includes the repeat elections
# of 27.09.2009 in its Wahlbereiche 6 and 7.
# Some Gemeinden thus have two council elections in 2009 (34 keep the same
# code: e.g. Arendsee voted on 07.06.2009 and, enlarged, on 06.12.2009); the
# key of municipal_unharm is (ags, election_date). The harmonised files count
# such territory once (00_st_2009_same_territory.R).
sa_gw09 <- read_sa_lwl("gw09dat1.csv")
stopifnot(nrow(sa_gw09) == 806, !anyDuplicated(sa_gw09$NR),
          all(sa_gw09$DATUM == "07.06.2009"), all(nchar(sa_gw09$NR) == 8))
sachsen_anhalt_2009_gw09_data_sub <- sa_gw09[, .(
  AGS_8dig = NR,
  Bundesland = "Sachsen-Anhalt",
  Gebietsname = NAME,
  election_year = "2009",
  election_type = "Kommunalwahlen",
  IDIRB = "",
  IDBA = "",
  Wahlberechtigteinsgesamt = as.numeric(A),
  Wähler = as.numeric(B),
  GültigeStimmen = as.numeric(D),
  abs_CDU = sa_num0(D01),
  abs_SPD = sa_num0(D03),
  abs_DIELINKE = sa_num0(D02),
  abs_GRÜNE = sa_num0(D05),
  abs_AfD = NA,
  abs_PIRATEN = NA,
  abs_FDP = sa_num0(D04),
  abs_DiePARTEI = NA,
  abs_FREIEWÄHLER = NA,
  gew_CDU = NA,
  gew_SPD = NA,
  gew_DIELINKE = NA,
  gew_GRÜNE = NA,
  gew_AfD = NA,
  gew_PIRATEN = NA,
  gew_FDP = NA,
  gew_DiePARTEI = NA,
  gew_FREIEWÄHLER = NA,
  sitze_CDU = sa_num0(S01),
  sitze_SPD = sa_num0(S03),
  sitze_DIELINKE = sa_num0(S02),
  sitze_GRÜNE = sa_num0(S05),
  sitze_AfD = NA,
  sitze_PIRATEN = NA,
  sitze_FDP = sa_num0(S04),
  sitze_DiePARTEI = NA,
  sitze_FREIEWÄHLER = NA,
  sa_date = "2009-06-07"
)]
stopifnot(!anyNA(sachsen_anhalt_2009_gw09_data_sub$Wahlberechtigteinsgesamt),
          !anyNA(sachsen_anhalt_2009_gw09_data_sub$GültigeStimmen))

# The 119 rows in both sources must be the same election.
sa_cmp_cols <- c("Wahlberechtigteinsgesamt", "Wähler", "GültigeStimmen",
                 "abs_CDU", "abs_SPD", "abs_DIELINKE", "abs_GRÜNE", "abs_FDP",
                 "sitze_CDU", "sitze_SPD", "sitze_DIELINKE", "sitze_GRÜNE", "sitze_FDP")
sa_wb_june <- as.data.table(sachsen_anhalt_2009_kommunalwahlen_data_sub)[sa_date == "2009-06-07"]
sa_wb_june_ags <- sprintf("%08d", as.integer(sa_wb_june$AGS_8dig))
sa_gw_overlap <- sachsen_anhalt_2009_gw09_data_sub[match(sa_wb_june_ags, AGS_8dig)]
stopifnot(
  length(sa_wb_june_ags) == 119,
  !anyNA(sa_gw_overlap$AGS_8dig),
  all(vapply(sa_cmp_cols, function(cc) isTRUE(all.equal(
    as.numeric(sa_wb_june[[cc]]), as.numeric(sa_gw_overlap[[cc]])
  )), logical(1)))
)
sachsen_anhalt_2009_gw09_data_sub <-
  sachsen_anhalt_2009_gw09_data_sub[!AGS_8dig %in% sa_wb_june_ags]
stopifnot(nrow(sachsen_anhalt_2009_gw09_data_sub) == 687)

sachsen_anhalt_2009_gw09_data_sub <-
  sachsen_anhalt_2009_gw09_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

sachsen_anhalt_2009_gw09_data_sub$Turnout <- sachsen_anhalt_2009_gw09_data_sub$Wähler /
  sachsen_anhalt_2009_gw09_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 2014 Kommunalwahlen ----
#### Load election data ----
sachsen_anhalt_2014_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "2014-2015"
))

#### Delete white space ----
names(sachsen_anhalt_2014_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_2014_kommunalwahlen_data),
  fixed(" "),
  ""
)

# The sheet has no date column. The Landeswahlleitung file of the same
# elections dates every Gemeinde: 216 voted on 25.05.2014, Naumburg (Saale) on
# 15.06.2014, and Stendal's row is the repeat election of 21.06.2015 (filed
# under 2015 since December 2026). Matched on code, electorate and voters.
sa_gw14 <- read_sa_lwl("gw14dat1.csv")
sa_gw14_i <- match(sachsen_anhalt_2014_kommunalwahlen_data$AGS, as.numeric(sa_gw14$NR))
stopifnot(
  nrow(sachsen_anhalt_2014_kommunalwahlen_data) == 218, nrow(sa_gw14) == 218,
  !anyNA(sa_gw14_i), !anyDuplicated(sa_gw14_i),
  all(sachsen_anhalt_2014_kommunalwahlen_data$Wahlberechtigteabsolut == as.numeric(sa_gw14$A[sa_gw14_i])),
  all(sachsen_anhalt_2014_kommunalwahlen_data$Waehler == as.numeric(sa_gw14$B[sa_gw14_i]))
)

#### Recoding ----
# Create new dataframe ----
sachsen_anhalt_2014_kommunalwahlen_data_sub <- sachsen_anhalt_2014_kommunalwahlen_data

# Creating non-existing variables ----
sachsen_anhalt_2014_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_2014_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_2014_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_2014_kommunalwahlen_data_sub[, sa_date := format(as.Date(sa_gw14$DATUM[sa_gw14_i], "%d.%m.%Y"))]
sachsen_anhalt_2014_kommunalwahlen_data_sub[, election_year := substr(sa_date, 1, 4)]
stopifnot(
  sum(sachsen_anhalt_2014_kommunalwahlen_data_sub$sa_date == "2014-05-25") == 216,
  sachsen_anhalt_2014_kommunalwahlen_data_sub[AGS == 15084355, sa_date] == "2014-06-15",
  sachsen_anhalt_2014_kommunalwahlen_data_sub[AGS == 15090535, sa_date] == "2015-06-21"
)
sachsen_anhalt_2014_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_2014_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_2014_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_2014_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_2014_kommunalwahlen_data_sub$AGS
sachsen_anhalt_2014_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_2014_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_2014_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_2014_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  sachsen_anhalt_2014_kommunalwahlen_data_sub$CDU
)
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_SPD <- sachsen_anhalt_2014_kommunalwahlen_data_sub$SPD
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_2014_kommunalwahlen_data_sub$LINKE
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_AfD <- sachsen_anhalt_2014_kommunalwahlen_data_sub$AfD
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_PIRATEN <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Piraten
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_2014_kommunalwahlen_data_sub$FDP
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_DiePARTEI <- sachsen_anhalt_2014_kommunalwahlen_data_sub$DiePartei
sachsen_anhalt_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- sachsen_anhalt_2014_kommunalwahlen_data_sub$FW

sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_2014_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "LINKE")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_AfD <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "AfD")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_PIRATEN <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "Piraten")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_DiePARTEI <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "DiePartei")
sachsen_anhalt_2014_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- sa_seat_at(sachsen_anhalt_2014_kommunalwahlen_data_sub, "FW")

# Creating new dataframe with selected vars ----
sachsen_anhalt_2014_kommunalwahlen_data_sub <- sachsen_anhalt_2014_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sa_date
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_2014_kommunalwahlen_data_sub <-
  sachsen_anhalt_2014_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_2014_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_2014_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Sachsen-Anhalt 2019 Kommunalwahlen ----
#### Load election data ----
sachsen_anhalt_2019_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/sachsen_anhalt/sachsen-anhalt_1994_to_2019.xlsx",
  sheet = "2019"
))

#### Delete white space ----
names(sachsen_anhalt_2019_kommunalwahlen_data) <- str_replace_all(
  names(sachsen_anhalt_2019_kommunalwahlen_data),
  fixed(" "),
  ""
)

lubridate::year(sachsen_anhalt_2019_kommunalwahlen_data$Datum)

#### Recoding ----
# Create new dataframe ----
sachsen_anhalt_2019_kommunalwahlen_data_sub <- sachsen_anhalt_2019_kommunalwahlen_data

# Creating non-existing variables ----
sachsen_anhalt_2019_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_2019_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_2019_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_2019_kommunalwahlen_data_sub[, election_year := "2019"]
sachsen_anhalt_2019_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_2019_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_2019_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_2019_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_2019_kommunalwahlen_data_sub$AGS
sachsen_anhalt_2019_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_2019_kommunalwahlen_data_sub$Gemeindename
sachsen_anhalt_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_anhalt_2019_kommunalwahlen_data_sub$Wahlberechtigteabsolut
sachsen_anhalt_2019_kommunalwahlen_data_sub$Wähler <- sachsen_anhalt_2019_kommunalwahlen_data_sub$Waehler
sachsen_anhalt_2019_kommunalwahlen_data_sub$GültigeStimmen <- sachsen_anhalt_2019_kommunalwahlen_data_sub$gueltigeStimmen

sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  sachsen_anhalt_2019_kommunalwahlen_data_sub$CDU
)
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  sachsen_anhalt_2019_kommunalwahlen_data_sub$SPD
)
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_DIELINKE <- sachsen_anhalt_2019_kommunalwahlen_data_sub$LINKE
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_GRÜNE <- sachsen_anhalt_2019_kommunalwahlen_data_sub$Gruene
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_AfD <- sachsen_anhalt_2019_kommunalwahlen_data_sub$AfD
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_FDP <- sachsen_anhalt_2019_kommunalwahlen_data_sub$FDP
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_DiePARTEI <- sachsen_anhalt_2019_kommunalwahlen_data_sub$DiePartei
sachsen_anhalt_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- sachsen_anhalt_2019_kommunalwahlen_data_sub$FW

sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_CDU <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "CDU")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_SPD <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "SPD")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_DIELINKE <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "LINKE")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_GRÜNE <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "Gruene")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_AfD <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "AfD")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_FDP <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "FDP")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_DiePARTEI <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "DiePartei")
sachsen_anhalt_2019_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- sa_seat_at(sachsen_anhalt_2019_kommunalwahlen_data_sub, "FW")

# Creating new dataframe with selected vars ----
sachsen_anhalt_2019_kommunalwahlen_data_sub <- sachsen_anhalt_2019_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_2019_kommunalwahlen_data_sub <-
  sachsen_anhalt_2019_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_2019_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_2019_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt


###### Sachsen-Anhalt 2024 Kommunalwahlen ----
#### Load election data ----
# NOT raw/sachsen_anhalt/sachsen-anhalt_2024.csv: despite its name that file
# holds the KREISTAG (and kreisfreie Stadtrat) results summed to Gemeinden --
# its own Datensatzbeschreibung is titled "Stadtratswahlen in den kreisfreien
# Städten und Kreistagswahlen in den Landkreisen am 9. Juni 2024", and 217 of
# its 218 rows equal the Kreistag Wahlbezirk file summed per Gemeinde. It was
# published as municipal_* until 2026-09 (AfD "on the ballot" in 218/218
# councils, 30.1 %). The Gemeinderat file ships in the StaLA zip below: AfD
# lists in 128 councils, and it carries seats.
sa_2024_zip <- "raw/Gemeinderatswahlen-20251010T211103Z-1-001.zip"
sa_2024_member <- "Gemeinderatswahlen/Sachsen-Anhalt/Sachsen-Anhalt_2024_Gemeinderat.csv"
sachsen_anhalt_2024_kommunalwahlen_data <- as.data.table(read_delim(
  unz(sa_2024_zip, sa_2024_member),
  delim = ";",
  locale = locale(encoding = "ISO-8859-1"),
  col_types = cols(.default = col_character())
))
stopifnot(
  nrow(sachsen_anhalt_2024_kommunalwahlen_data) == 218,
  all(sachsen_anhalt_2024_kommunalwahlen_data$Satzart == "GEM"),
  !anyDuplicated(sachsen_anhalt_2024_kommunalwahlen_data$Schlüsselnummer),
  "S01 - CDU" %in% names(sachsen_anhalt_2024_kommunalwahlen_data),
  # Die Heimat is list 13. (The Datensatzbeschreibung calls D08 "NPD"; D08 is dieBasis.)
  all(c("D13 - HEIMAT", "S13 - HEIMAT") %in% names(sachsen_anhalt_2024_kommunalwahlen_data))
)

# The seven Gemeinden of VG Vorharz voted on 15.09.2024, the rest on
# 09.06.2024 (footnote of the Datensatzbeschreibung). The per-state date table
# holds one date per state-year, so keep the source's own date per Gemeinde and
# apply it after the date join below.
sa_2024_dates <- sachsen_anhalt_2024_kommunalwahlen_data[, .(
  AGS_8dig = Schlüsselnummer,
  sa_2024_date = as.Date(Datum, format = "%d.%m.%Y")
)]
stopifnot(!anyNA(sa_2024_dates$sa_2024_date),
          sum(sa_2024_dates$sa_2024_date == as.Date("2024-09-15")) == 7)


#### Recoding ----
# Create new dataframe ----
sachsen_anhalt_2024_kommunalwahlen_data_sub <- sachsen_anhalt_2024_kommunalwahlen_data

# Creating non-existing variables ----
sachsen_anhalt_2024_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_anhalt_2024_kommunalwahlen_data_sub[, Bundesland := "Sachsen-Anhalt"]
sachsen_anhalt_2024_kommunalwahlen_data_sub[, Gebietsname := ""]
sachsen_anhalt_2024_kommunalwahlen_data_sub[, election_year := "2024"]
sachsen_anhalt_2024_kommunalwahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_anhalt_2024_kommunalwahlen_data_sub[, IDIRB := ""]
sachsen_anhalt_2024_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_anhalt_2024_kommunalwahlen_data_sub$AGS_8dig <- sachsen_anhalt_2024_kommunalwahlen_data_sub$Schlüsselnummer
sachsen_anhalt_2024_kommunalwahlen_data_sub$Gebietsname <- sachsen_anhalt_2024_kommunalwahlen_data_sub$Name
sachsen_anhalt_2024_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`A - Wahlberechtigte`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$Wähler <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`B - Wähler`)
# Use D - Gültige Stimmen (total valid votes), NOT C2 - Gültige Stimmzettel (ballot papers)
# ST uses Kumulieren & Panaschieren: each voter has 3 votes, so total votes ≈ 3× ballots
sachsen_anhalt_2024_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D - Gültige Stimmen`)

sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  sachsen_anhalt_2024_kommunalwahlen_data_sub$`D01 - CDU`
)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  sachsen_anhalt_2024_kommunalwahlen_data_sub$`D04 - SPD`
)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D03 - DIE LINKE`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D06 - GRÜNE`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_AfD <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D02 - AfD`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_PIRATEN <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_FDP <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D05 - FDP`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_DiePARTEI <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D11 - Die PARTEI`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D07 - FREIE WÄHLER`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`D13 - HEIMAT`)

sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_CDU <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_SPD <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_DIELINKE <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_GRÜNE <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_AfD <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_PIRATEN <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_FDP <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA

sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S01 - CDU`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S04 - SPD`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S03 - DIE LINKE`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S06 - GRÜNE`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_AfD <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S02 - AfD`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S05 - FDP`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_DiePARTEI <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S11 - Die PARTEI`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S07 - FREIE WÄHLER`)
sachsen_anhalt_2024_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- as.numeric(sachsen_anhalt_2024_kommunalwahlen_data_sub$`S13 - HEIMAT`)

# Creating new dataframe with selected vars ----
sachsen_anhalt_2024_kommunalwahlen_data_sub <- sachsen_anhalt_2024_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_anhalt_2024_kommunalwahlen_data_sub <-
  sachsen_anhalt_2024_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ as.numeric(.) / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_anhalt_2024_kommunalwahlen_data_sub$Turnout <- sachsen_anhalt_2024_kommunalwahlen_data_sub$Wähler /
  sachsen_anhalt_2024_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt


####### Merge files and save overall output for Sachsen-Anhalt ----
# Merge (fill = TRUE: only the 2024 file names Die Heimat)
sachsen_anhalt_kommunalwahlen <- rbindlist(list(
  sachsen_anhalt_1994_kommunalwahlen_data_sub,
  sachsen_anhalt_1999_kommunalwahlen_data_sub,
  sachsen_anhalt_2004_kommunalwahlen_data_sub,
  sachsen_anhalt_2009_kommunalwahlen_data_sub,
  sachsen_anhalt_2009_gw09_data_sub,
  sachsen_anhalt_2014_kommunalwahlen_data_sub,
  sachsen_anhalt_2019_kommunalwahlen_data_sub,
  sachsen_anhalt_2024_kommunalwahlen_data_sub
), use.names = TRUE, fill = TRUE)
# One row per election: (code, date) is unique; (code, year) is not for the
# 34 Gemeinden that voted on 07.06.2009 and again later in 2009.
sa_key <- paste(sprintf("%08d", as.integer(sachsen_anhalt_kommunalwahlen$AGS_8dig)),
                sachsen_anhalt_kommunalwahlen$election_year,
                sachsen_anhalt_kommunalwahlen$sa_date)
stopifnot(
  nrow(sachsen_anhalt_kommunalwahlen) == 4572 + 687 + 6,
  !anyDuplicated(sa_key),
  sum(sachsen_anhalt_kommunalwahlen$election_year == "2009") == 806 + 71
)

# Replace INF at Turnout
sachsen_anhalt_kommunalwahlen$Turnout <- str_replace_all(
  sachsen_anhalt_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
sachsen_anhalt_kommunalwahlen[sachsen_anhalt_kommunalwahlen == "-"] <- NA

# Save
#write_csv(sachsen_anhalt_kommunalwahlen, here::here("output/sachsen_anhalt_kommunalwahlen.csv"))

######### BADEN-WUERTTEMBERG ----
###### Baden-Wuerttemberg 1989 Gemeinderatswahlen ----
#### Load election data ----

baden_wuerttemberg_1989_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_1989.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_1989_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_1989_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1989_gemeinderatswahlen_data

names(baden_wuerttemberg_1989_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, election_year := "1989"]
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_AfD <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_AfD <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_1989_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_1989_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_1989_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 1994 Gemeinderatswahlen ----
#### Load election data ----

baden_wuerttemberg_1994_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_1994.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_1994_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_1994_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1994_gemeinderatswahlen_data

names(baden_wuerttemberg_1994_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, election_year := "1994"]
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_AfD <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_AfD <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_1994_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_1994_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 1999 Gemeinderatswahlen ----
#### Load election data ----

baden_wuerttemberg_1999_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_1999.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_1999_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_1999_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1999_gemeinderatswahlen_data

names(baden_wuerttemberg_1999_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, election_year := "1999"]
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_DIELINKE <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$DIELINKE_abs
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_AfD <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_DIELINKE <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$DIELINKE_sitze
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_AfD <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_1999_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_1999_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_1999_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 2004 Gemeinderatswahlen ----
#### Load election data ----

baden_wuerttemberg_2004_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2004.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_2004_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_2004_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2004_gemeinderatswahlen_data

names(baden_wuerttemberg_2004_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, election_year := "2004"]
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_DIELINKE <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$DIELINKE_abs
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_AfD <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_DIELINKE <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$DIELINKE_sitze
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_AfD <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_2004_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_2004_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_2004_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 2009 Gemeinderatswahlen ----
#### Load election data ----
baden_wuerttemberg_2009_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2009.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_2009_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_2009_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2009_gemeinderatswahlen_data

names(baden_wuerttemberg_2009_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, election_year := "2009"]
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_DIELINKE <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$DIELINKE_abs
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_AfD <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_DIELINKE <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$DIELINKE_sitze
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_AfD <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_2009_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_2009_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_2009_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 2014 Gemeinderatswahlen ----
#### Load election data ----
baden_wuerttemberg_2014_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2014.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_2014_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_2014_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2014_gemeinderatswahlen_data

names(baden_wuerttemberg_2014_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, election_year := "2014"]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AGS_8dig <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AGS
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Gebietsname <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Gemeindename
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Waehler
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$GueltigeStimmen

baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$CDU_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$SPD_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_DIELINKE <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$DIELINKE_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Gruene_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_AfD <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AfD_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_PIRATEN <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$PIRATEN_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$FDP_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_DiePARTEI <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$DIEPARTEI_abs
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$CDU_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$SPD_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_DIELINKE <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$DIELINKE_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Gruene_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_AfD <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AfD_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_PIRATEN <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$PIRATEN_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$FDP_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$DIEPARTEI_sitze
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# NPD: the summary sheet lost the party's header. Read it from the sheet the
# summary was cut from (Tabelle1, same workbook) -- votes on the "Gültige
# Stimmen" rows, seats on the "Gewählte" rows -- joined by AGS; the CDU
# votes and seats must agree exactly for the join to count.
bw14_src <- read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2014.xlsx",
  sheet = "Tabelle1",
  col_names = FALSE,
  col_types = "text"
)
bw14_npd_j <- src_label_col(bw14_src, "NPD")
# "CDU" recurs among the joint lists further right; the party block comes first
bw14_cdu_j <- src_label_col(bw14_src, "CDU", first = TRUE)
bw14_key <- suppressWarnings(as.numeric(as.character(bw14_src[[2]])))
bw14_num <- function(j) suppressWarnings(as.numeric(as.character(bw14_src[[j]])))
bw14_vr <- which(bw14_src[[4]] == "Anzahl" & bw14_src[[8]] == "Gültige Stimmen")
bw14_sr <- which(bw14_src[[4]] == "Anzahl" & bw14_src[[8]] == "Gewählte")
bw14_mv <- match(as.numeric(baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AGS), bw14_key[bw14_vr])
bw14_ms <- match(as.numeric(baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$AGS), bw14_key[bw14_sr])
bw14_same <- function(a, b) all(ifelse(is.na(a) | is.na(b), is.na(a) & is.na(b), a == b))
stopifnot(
  !anyDuplicated(bw14_key[bw14_vr]), !anyDuplicated(bw14_key[bw14_sr]),
  !anyNA(bw14_mv), !anyNA(bw14_ms),
  bw14_same(as.numeric(baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$CDU_abs), bw14_num(bw14_cdu_j)[bw14_vr][bw14_mv]),
  bw14_same(as.numeric(baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$CDU_sitze), bw14_num(bw14_cdu_j)[bw14_sr][bw14_ms])
)
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- bw14_num(bw14_npd_j)[bw14_vr][bw14_mv]
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- bw14_num(bw14_npd_j)[bw14_sr][bw14_ms]

# Creating new dataframe with selected vars ----
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_2014_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_2014_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_2014_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Baden-Wuerttemberg 2019 Gemeinderatswahlen ----
#### Load election data ----
baden_wuerttemberg_2019_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2019.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(baden_wuerttemberg_2019_gemeinderatswahlen_data) <- str_replace_all(
  names(baden_wuerttemberg_2019_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2019_gemeinderatswahlen_data

names(baden_wuerttemberg_2019_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[,
  Bundesland := "Baden-Wuerttemberg"
]
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, Gebietsname := ""]
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, election_year := "2019"]
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, IDIRB := ""]
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$AGS_8dig <- parse_number(
  baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Gemeinde
)
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Gebietsname <- gsub(
  '[0-9]+',
  '',
  baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Gemeinde
)
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wahlberechtigte
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wähler <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wähler
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$GültigeStimmen <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_insgesamt

baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_CDU <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_CDU
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_SPD <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_SPD
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_DIELINKE <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_DIE_LINKE
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_GRÜNE <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_GRÜNE
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_AfD <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_AfD
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_PIRATEN <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_PIRATEN
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_FDP <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_FDP
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_DiePARTEI <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Stimmen_Die_PARTEI
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_CDU <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_CDU
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_SPD <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_SPD
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_DIELINKE <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_DIE_LINKE
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_GRÜNE <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_GRÜNE
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_AfD <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_AfD
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_PIRATEN <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_PIRATEN
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_FDP <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_FDP
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Sitze_Die_PARTEI
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_2019_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_2019_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_2019_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### Baden-Wuerttemberg 2024 Gemeinderatswahlen ----
#### Load election data ----
baden_wuerttemberg_2024_gemeinderatswahlen_data <- as.data.table(read_delim(
  "raw/baden_wuerttemberg/baden_wuerttemberg_2024.csv",
  delim = ";",
  locale = locale(encoding = "ISO-8859-1")
)) |>
  bind_rows(
    # add seat data
    as.data.table(read_delim(
      "raw/baden_wuerttemberg/baden_wuerttemberg_2024_seats.csv",
      delim = ";",
      locale = locale(encoding = "ISO-8859-1")
    )) |>
      # no distinction by gender
      filter(`3_variable_attribute_label` == "Insgesamt"),

    #add turnout data
    as.data.table(read_delim(
      "raw/baden_wuerttemberg/baden_wuerttemberg_2024_turnout.csv",
      delim = ";",
      locale = locale(encoding = "ISO-8859-1")
    )) |>
      filter(value_variable_label %in% c("Wahlberechtigte", "Wähler/-innen"))
  )


#### Recoding ----
# Create new dataframe ----
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2024_gemeinderatswahlen_data |>

  # clean ID and party variables
  mutate(
    Gebietsname = `1_variable_attribute_label`,
    AGS_8dig = `1_variable_attribute_code` |>
      str_remove("GEMI") |>

      # for compatibility with preexisting code (adds NUTS1 code after combining years)
      str_remove("^08"),
    value = as.numeric(value),
    newnames = case_when(
      `2_variable_attribute_code` == "GTW-AFD" ~ "AfD",
      `2_variable_attribute_code` == "GTW-GRUENE" ~ "GRÜNE",
      `2_variable_attribute_code` == "GTW-DIE-LINKE" ~ "DIELINKE",
      `2_variable_attribute_code` == "GTW-DIE-PARTEI" ~ "DiePARTEI",
      `2_variable_attribute_code` == "GTW-FDP" ~ "FDP",
      `2_variable_attribute_code` == "GTW-FREIWAEHLER" ~ "FREIEWÄHLER",
      `2_variable_attribute_code` == "GTW-CDU" ~ "CDU",
      `2_variable_attribute_code` == "GTW-SPD" ~ "SPD",
      `2_variable_attribute_code` == "GTW-PIRATEN" ~ "PIRATEN",
      `2_variable_attribute_label` == "Insgesamt" ~ "Insgesamt",

      value_variable_label == "Wahlberechtigte" ~ "Wahlberechtigteinsgesamt",
      value_variable_label == "Wähler/-innen" ~ "Wähler",

      T ~ "other"
    ),

    newnames = case_when(
      value_variable_label == "Gültige Stimmen" ~ paste0("abs_", newnames),
      value_variable_label == "Sitze" ~ paste0("sitze_", newnames),
      T ~ newnames
    )
  ) |>

  filter(
    `1_variable_code` == "GEMI", # only municipal level data
    value_unit == "Anzahl",
    value_variable_label %in%
      c("Gültige Stimmen", "Sitze", "Wahlberechtigte", "Wähler/-innen"),
    !is.na(value)
  ) |> # only absolute votes

  # pivot to wide
  pivot_wider(
    id_cols = c("Gebietsname", "AGS_8dig"),
    values_from = "value",
    names_from = "newnames",
    values_fn = ~ sum(.x, na.rm = T) # (for summarising "other")
  ) |>

  # Creating non-existing variables ----
  mutate(
    Bundesland = "Baden-Wuerttemberg",
    election_year = 2024,
    election_type = "Kommunalwahlen",
    IDIRB = "",
    IDBA = ""
  ) |>

  # Renaming existing variables ----
  rename(
    GültigeStimmen = abs_Insgesamt,
  ) |>
  as.data.table()


baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_CDU <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_SPD <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_AfD <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_FDP <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub <- baden_wuerttemberg_2024_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

baden_wuerttemberg_2024_gemeinderatswahlen_data_sub <-
  baden_wuerttemberg_2024_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$Turnout <- baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$Wähler /
  baden_wuerttemberg_2024_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### Baden-Wuerttemberg 1975-1984 Gemeinderatswahlen ----
# Gemeinderatswahlen of 1975, 1980 and 1984 from the Landesamt's volumes
# (transcribed for GERDA, December 2026). Votes are individual votes,
# as from 1989 on; Mehrheitswahl Gemeinden get flag_majority_vote = 1 (the
# volumes say which), list elections 0. Reading, checks and caveats:
# historical_councils_1969_1990.R and raw/baden_wuerttemberg/historical_1975_1984/README.md.
source(here::here("code/municipality_elections/historical_councils_1969_1990.R"))
baden_wuerttemberg_hist_gemeinderatswahlen_data_sub <- hist_bw_municipal()

####### Merge files and save overall output for Baden-Wuerttemberg ----
# Merge (fill = TRUE: only 2014 carries NPD -- the 2024 GENESIS table lists the
# NPD but with no votes in any Gemeinde, and 1989-2009/2019 have no column)
baden_wuerttemberg_kommunalwahlen <- rbindlist(list(
  baden_wuerttemberg_1989_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_1994_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_1999_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_2004_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_2009_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_2014_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_2019_gemeinderatswahlen_data_sub,
  baden_wuerttemberg_2024_gemeinderatswahlen_data_sub
), use.names = TRUE, fill = TRUE)

# Replace INF at Turnout
baden_wuerttemberg_kommunalwahlen$Turnout <- str_replace_all(
  baden_wuerttemberg_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
baden_wuerttemberg_kommunalwahlen[
  baden_wuerttemberg_kommunalwahlen == "-"
] <- NA

# Fix AGS
baden_wuerttemberg_kommunalwahlen$AGS_8dig <- paste(
  "08",
  baden_wuerttemberg_kommunalwahlen$AGS_8dig,
  sep = ""
)

# 1975-1984 carry their full 8-digit codes already, so they join after the
# prefix above.
stopifnot(all(nchar(baden_wuerttemberg_hist_gemeinderatswahlen_data_sub$AGS_8dig) == 8))
baden_wuerttemberg_kommunalwahlen <- rbindlist(list(
  baden_wuerttemberg_kommunalwahlen,
  baden_wuerttemberg_hist_gemeinderatswahlen_data_sub
), use.names = TRUE, fill = TRUE)

# Save
#write_csv(baden_wuerttemberg_kommunalwahlen, here::here("output/baden_wuerttemberg_kommunalwahlen.csv"))

######## MECKLENBURG-VORPOMMERN
######### MECKLENBURG-VORPOMMERN ----

###### Mecklenburg-Vorpommern 1994 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_1994_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_1994.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_1994_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_1994_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe and filter Landkreise ----
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub <- mecklenburg_vorpommern_1994_kommunalwahlen_data %>%
  filter(
    !grepl("Landkreis", Gemeindename)
  )

names(mecklenburg_vorpommern_1994_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, election_year := "1994"]
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Stimmengültig
)

mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$CDU
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$SPD
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$PDS
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$`F.D.P.`
)
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub <- mecklenburg_vorpommern_1994_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_1994_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_1994_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 1999 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_1999_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_1999.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_1999_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_1999_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub <- mecklenburg_vorpommern_1999_kommunalwahlen_data

names(mecklenburg_vorpommern_1999_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, election_year := "1999"]
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[,
  election_type := "kommunalwahlen"
]
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Waehlerinsgesamt
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Stimmengueltig

mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_CDU <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$CDU
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_SPD <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$SPD
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_DIELINKE <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$PDS
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_GRÜNE <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$GRÜNE
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_FDP <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$`F.D.P.`
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_1999_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_1999_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_1999_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2004 kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2004_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2004.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2004_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2004_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2004_kommunalwahlen_data

names(mecklenburg_vorpommern_2004_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, election_year := "2004"]
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[,
  election_type := "kommunalwahlen"
]
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Waehlerinsgesamt
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gueltigeStimmen

mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_CDU <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$CDU
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_SPD <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$SPD
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_DIELINKE <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$PDS
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_GRÜNE <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$GRÜNE
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_FDP <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$FDP
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2004_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2004_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2004_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2009 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2009_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2009.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2009_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2009_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2009_kommunalwahlen_data

names(mecklenburg_vorpommern_2009_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, election_year := "2009"]
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[,
  election_type := "kommunalwahlen"
]
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Waehlerinsgesamt
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gueltigeStimmen

mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_CDU <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$CDU
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_SPD <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$SPD
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_DIELINKE <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$DIELINKE
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_GRÜNE <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$GRÜNE
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_FDP <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$FDP
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
# the source header reads "NDP" -- a typo for the NPD
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$NDP)
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2009_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2009_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2009_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt


# Mecklenburg-Vorpommern Cities 2009 ----------------------------------------

mecklenburg_vorpommern_2009_staedte <- read_excel(
  "processed/mecklenburg_vorpommern_2009_staedte.xlsx"
)

mecklenburg_vorpommern_2009_staedte <- mecklenburg_vorpommern_2009_staedte %>%
  mutate(election_year = "2009", election_type = "Kommunalwahlen") %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2009_staedte$Turnout <- as.numeric(
  mecklenburg_vorpommern_2009_staedte$Wähler
) /
  as.numeric(mecklenburg_vorpommern_2009_staedte$Wahlberechtigteinsgesamt)


###### Mecklenburg-Vorpommern 2014 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2014_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2014.xlsx",
  sheet = "summary"
))

mecklenburg_vorpommern_2014_kommunalwahlen_data[
  mecklenburg_vorpommern_2014_kommunalwahlen_data == "x"
] <- NA

#### Delete white space ----
names(mecklenburg_vorpommern_2014_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2014_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2014_kommunalwahlen_data

names(mecklenburg_vorpommern_2014_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, election_year := "2014"]
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wahlberechtigte
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wähler
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Stimmengueltig

mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$CDU
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$SPD
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$FDP
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_CDU
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_SPD
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_DIELINKE
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_GRÜNE
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_FDP
)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$NPD)
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$sitze_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$NPD_sitze)

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2014_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2014_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2019 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2019_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2019.xlsx",
  sheet = "summary"
))

mecklenburg_vorpommern_2019_kommunalwahlen_data[
  mecklenburg_vorpommern_2019_kommunalwahlen_data == "x"
] <- NA

#### Delete white space ----
names(mecklenburg_vorpommern_2019_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2019_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data

names(mecklenburg_vorpommern_2019_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, election_year := "2019"]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigte
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Waehler
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gültig

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$CDU
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$SPD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$AfD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$FDP
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_CDU
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_SPD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DIELINKE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_GRÜNE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_AfD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_AfD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FDP
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

# Remove Mecklenburgische ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub %>%
  filter(
    !AGS_8dig == "13071000",
    !AGS_8dig == "13076000",
    !AGS_8dig == "13072000",
    !AGS_8dig == "13073000",
    !AGS_8dig == "13074000",
    !AGS_8dig == "13075000"
  )


###### Mecklenburg-Vorpommern 2019 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2019_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2019.xlsx",
  sheet = "summary"
))

mecklenburg_vorpommern_2019_kommunalwahlen_data[
  mecklenburg_vorpommern_2019_kommunalwahlen_data == "x"
] <- NA

#### Delete white space ----
names(mecklenburg_vorpommern_2019_kommunalwahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2019_kommunalwahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data

names(mecklenburg_vorpommern_2019_kommunalwahlen_data_sub)

# Creating non-existing variables ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, election_year := "2019"]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigte
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wähler <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Waehler
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$GültigeStimmen <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gültig

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$CDU
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$SPD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_AfD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$AfD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$FDP
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_CDU <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_CDU
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_SPD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_SPD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DIELINKE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_GRÜNE
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_AfD <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_AfD
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FDP <- as.numeric(
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FDP
)
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2019_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt

# Remove Mecklenburgische ----
mecklenburg_vorpommern_2019_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2019_kommunalwahlen_data_sub %>%
  filter(
    !AGS_8dig == "13071000",
    !AGS_8dig == "13076000",
    !AGS_8dig == "13072000",
    !AGS_8dig == "13073000",
    !AGS_8dig == "13074000",
    !AGS_8dig == "13075000"
  )


###### Mecklenburg-Vorpommern 2024 Kommunalwahlen ----
#### Load election data ----
mecklenburg_vorpommern_2024_kommunalwahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kommunalwahlen_2024.xlsx",
  sheet = "3. Ergebnisse nach Gemeinden",
  skip = 3
))

mecklenburg_vorpommern_2024_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2024_kommunalwahlen_data |>
  rename_with(str_squish) |>
  fill(`Gemeinde-schlüssel`, `Landkreis Gemeinde`) |>

  filter(`Wahl-jahr` == 2024, `Maß- einheit` %in% c("Anzahl", "Mandate")) |>
  pivot_longer(
    names_to = "newnames",
    values_to = "value",
    cols = matches("Gültige Stimmen|Wahlb|Wähl|Stimm|Sitze")
  ) |>

  mutate(
    value = as.numeric(value),

    `Maß- einheit` = if_else(
      str_detect(newnames, "Sitze"),
      "Mandate",
      `Maß- einheit`
    ),

    newnames = str_remove(newnames, "Gültige Stimmen |Sitze "),

    newnames = case_when(
      `newnames` == "DIE LINKE" ~ "DIELINKE",
      `newnames` == "Stimmen gültig" ~ "GültigeStimmen",
      `newnames` == "Stimmen ungültig" ~ "UngültigeStimmen",
      `newnames` %in% c("Wahlbe-rechtigte", "Wahl- berechtigte") ~
        "Wahlberechtigteinsgesamt",
      `newnames` %in% c("Wähler-innen und Wähler", "Wählerinnen und Wähler") ~
        "Wähler",
      `newnames` %in%
        c(
          "Sonstige",
          "Einzelbe- werber/in",
          "Wähler- gruppen",
          "BSW",
          "Einzel- bewerber/in und Sonstige"
        ) ~
        "other",

      T ~ newnames
    ),

    newnames = case_when(
      `newnames` %in%
        c(
          "GültigeStimmen",
          "UngültigeStimmen",
          "Wahlberechtigteinsgesamt",
          "Wähler"
        ) ~
        newnames,

      `Maß- einheit` == "Anzahl" ~ paste0("abs_", newnames),
      `Maß- einheit` == "Mandate" ~ paste0("sitze_", newnames)
    ),

    `Gemeinde-schlüssel` = case_when(
      str_detect(`Landkreis Gemeinde`, "Rostock, Hanse") ~ "13003000",
      str_detect(`Landkreis Gemeinde`, "Schwerin, Landes") ~ "13004000",
      T ~ as.character(`Gemeinde-schlüssel`)
    )
  ) |>

  filter(
    !str_detect(`Gemeinde-schlüssel`, "000$") |
      `Gemeinde-schlüssel` %in% c("13003000", "13004000"), # only municipal level data
    `Landkreis Gemeinde` != "Mecklenburg-Vorpommern",
    !is.na(value)
  ) |>

  rename(
    "Gebietsname" = "Landkreis Gemeinde",
    "AGS_8dig" = "Gemeinde-schlüssel",
    "election_year" = "Wahl-jahr"
  ) |>

  # pivot to wide
  pivot_wider(
    id_cols = c("Gebietsname", "AGS_8dig", "election_year"),
    values_from = "value",
    names_from = "newnames",
    values_fn = ~ sum(.x, na.rm = T) # (for summarising "other")
  ) |>

  # Creating non-existing variables ----
  mutate(
    Bundesland = "Mecklenburg-Vorpommern",
    election_year = 2024,
    election_type = "Kommunalwahlen",
    IDIRB = "",
    IDBA = ""
  ) |>
  as.data.table()

mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub <- mecklenburg_vorpommern_2024_kommunalwahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2024_kommunalwahlen_data_sub <-
  mecklenburg_vorpommern_2024_kommunalwahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$Turnout <- mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2024_kommunalwahlen_data_sub$Wahlberechtigteinsgesamt


###### Mecklenburg-Vorpommern 1994 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_1994_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_1994.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_1994_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_1994_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_1994_kreiswahlen_data_sub <- mecklenburg_vorpommern_1994_kreiswahlen_data
# Creating non-existing variables ----
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, election_year := "1994"]
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Stimmengültig
)

mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$PDS
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$`F.D.P.`
)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$FreieWähler
)

mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_1994_kreiswahlen_data_sub$NPD)
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_1994_kreiswahlen_data_sub <- mecklenburg_vorpommern_1994_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_1994_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_1994_kreiswahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 1999 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_1999_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_1999.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_1999_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_1999_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_1999_kreiswahlen_data_sub <- mecklenburg_vorpommern_1999_kreiswahlen_data
# Creating non-existing variables ----
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, election_year := "1999"]
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Stimmengueltig
)

mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$PDS
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$`F.D.P.`
)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$FreieWähler
)

mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_1999_kreiswahlen_data_sub$NPD)
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_1999_kreiswahlen_data_sub <- mecklenburg_vorpommern_1999_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_1999_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_1999_kreiswahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2004 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_2004_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_2004.xls",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2004_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2004_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_2004_kreiswahlen_data_sub <- mecklenburg_vorpommern_2004_kreiswahlen_data

# Creating non-existing variables ----
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, election_year := "2004"]
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$GueltigeStimmen
)

mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$PDS
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$FDP
)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2004_kreiswahlen_data_sub$NPD)
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2004_kreiswahlen_data_sub <- mecklenburg_vorpommern_2004_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2004_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2004_kreiswahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2009 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_2009_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_2009.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2009_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2009_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_2009_kreiswahlen_data_sub <- mecklenburg_vorpommern_2009_kreiswahlen_data

# Creating non-existing variables ----
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, election_year := "2009"]
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Stimmengueltig
)

mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_AfD <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$FDP
)
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2009_kreiswahlen_data_sub <- mecklenburg_vorpommern_2009_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2009_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2009_kreiswahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2014 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_2014_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_2014.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2014_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2014_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_2014_kreiswahlen_data_sub <- mecklenburg_vorpommern_2014_kreiswahlen_data %>%
  group_by(Gemeindenummer, Gemeindename) %>%
  summarize(
    Wahlberechtigteinsgesamt = sum(Wahlberechtigteinsgesamt, na.rm = T),
    Waehlerinsgesamt = sum(Waehlerinsgesamt, na.rm = T),
    gueltigeStimmen = sum(gueltigeStimmen, na.rm = T),
    CDU = sum(CDU, na.rm = T),
    SPD = sum(SPD, na.rm = T),
    DIELINKE = sum(DIELINKE, na.rm = T),
    GRÜNE = sum(GRÜNE, na.rm = T),
    FDP = sum(FDP, na.rm = T),
    AfD = sum(AfD, na.rm = T),
    NPD = sum(NDP, na.rm = T) # header typo "NDP" in the source
  ) %>%
  ungroup()

mecklenburg_vorpommern_2014_kreiswahlen_data_sub <- as.data.table(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub
)

# Creating non-existing variables ----
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, election_year := "2014"]
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Wahlberechtigteinsgesamt
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Waehlerinsgesamt
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gueltigeStimmen
)

mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_AfD <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$AfD
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_PIRATEN <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$FDP
)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2014_kreiswahlen_data_sub$NPD)
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2014_kreiswahlen_data_sub <- mecklenburg_vorpommern_2014_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2014_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2014_kreiswahlen_data_sub$Wahlberechtigteinsgesamt

###### Mecklenburg-Vorpommern 2019 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_2019_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_2019.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(mecklenburg_vorpommern_2019_kreiswahlen_data) <- str_replace_all(
  names(mecklenburg_vorpommern_2019_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
mecklenburg_vorpommern_2019_kreiswahlen_data_sub <- mecklenburg_vorpommern_2019_kreiswahlen_data

# Creating non-existing variables ----
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, election_year := "2019"]
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wahlberechtigte
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wähler
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$GültigeStimmen
)

mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_AfD <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$AfD
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_PIRATEN <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$PIRATEN
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$FDP
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_DiePARTEI <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$DiePARTEI
)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$FREIEWÄHLER
)

mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA

mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(mecklenburg_vorpommern_2019_kreiswahlen_data_sub$NPD)
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$gew_NPD_HEIMAT <- NA
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2019_kreiswahlen_data_sub <- mecklenburg_vorpommern_2019_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2019_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2019_kreiswahlen_data_sub$Wahlberechtigteinsgesamt


###### Mecklenburg-Vorpommern 2024 Kreiswahlen ----
#### Load election data ----
mecklenburg_vorpommern_2024_kreiswahlen_data <- as.data.table(read_excel(
  "raw/mecklenburg_vorpommern/mecklenburg_vorpommern_kreistagswahlen_2024.xlsx",
  sheet = "summary"
)) |>
  rename_with(str_squish)


#### Recoding ----
mecklenburg_vorpommern_2024_kreiswahlen_data_sub <- mecklenburg_vorpommern_2024_kreiswahlen_data

# Creating non-existing variables ----
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[,
  Bundesland := "Mecklenburg-Vorpommern"
]
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, Gebietsname := ""]
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, election_year := "2024"]
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, IDIRB := ""]
mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$AGS_8dig <- mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Gemeindenummer
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Gebietsname <- mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Gemeindename
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wahlberechtigte
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wähler <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wähler
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$GültigeStimmen <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$GültigeStimmen
)

mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$CDU
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$SPD
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$DIELINKE
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$GRÜNE
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_AfD <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$AfD
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_PIRATEN <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$PIRATEN
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$FDP
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_DiePARTEI <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$DiePARTEI
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$FREIEWÄHLER
)
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$abs_BSW <- as.numeric(
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$BSW
)

mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_CDU <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_SPD <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_DIELINKE <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_GRÜNE <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_AfD <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_PIRATEN <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_FDP <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_DiePARTEI <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$gew_BSW <- NA

mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_CDU <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_SPD <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_DIELINKE <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_GRÜNE <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_AfD <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_PIRATEN <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_FDP <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_DiePARTEI <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- NA
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$sitze_BSW <- NA

# Creating new dataframe with selected vars ----
mecklenburg_vorpommern_2024_kreiswahlen_data_sub <- mecklenburg_vorpommern_2024_kreiswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

mecklenburg_vorpommern_2024_kreiswahlen_data_sub <-
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Turnout <- mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wähler /
  mecklenburg_vorpommern_2024_kreiswahlen_data_sub$Wahlberechtigteinsgesamt


####### Merge files and save overall output for Mecklenburg-Vorpommern ----
# Merge
mecklenburg_vorpommern_kommunalwahlen <- rbindlist(
  list(
    mecklenburg_vorpommern_2024_kreiswahlen_data_sub,
    mecklenburg_vorpommern_2019_kreiswahlen_data_sub,
    mecklenburg_vorpommern_2014_kreiswahlen_data_sub,
    mecklenburg_vorpommern_2004_kreiswahlen_data_sub,
    mecklenburg_vorpommern_1999_kreiswahlen_data_sub,
    mecklenburg_vorpommern_1994_kreiswahlen_data_sub,
    mecklenburg_vorpommern_2024_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_2019_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_2014_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_2009_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_2004_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_1999_kommunalwahlen_data_sub,
    mecklenburg_vorpommern_1994_kommunalwahlen_data_sub
  ),
  fill = TRUE
)


mecklenburg_vorpommern_kommunalwahlen <- mecklenburg_vorpommern_kommunalwahlen |>
  bind_rows(
    mecklenburg_vorpommern_2009_staedte |>
      mutate(AGS_8dig = as.character(AGS_8dig))
  )

# Replace INF at Turnout
mecklenburg_vorpommern_kommunalwahlen$Turnout <- str_replace_all(
  mecklenburg_vorpommern_kommunalwahlen$Turnout,
  fixed("Inf"),
  NA
)

# Replace - with NA
mecklenburg_vorpommern_kommunalwahlen[
  mecklenburg_vorpommern_kommunalwahlen == "-"
] <- NA

# Fix AGS
mecklenburg_vorpommern_kommunalwahlen$AGS_8dig <- stri_pad_left(
  mecklenburg_vorpommern_kommunalwahlen$AGS_8dig,
  8,
  0
)


# Save
#write_csv(mecklenburg_vorpommern_kommunalwahlen, here::here("output/mecklenburg_vorpommern_kommunalwahlen.csv"))

# ----
######### HESSEN ----
# NPD: the overview workbook keeps every party's columns but names only the
# main parties, so the NPD block reads as "...N". Its position comes from the
# workbook the overview was cut from (raw/hessen/Original/Gemeindewahlen ab
# 1989.xlsx: same sheets and columns, plus title rows), where the header names
# it. The header can sit off its data: in 2006 every party label is one column
# left of the party's votes. So the shift is measured on the named CDU and SPD
# columns (must agree), the gew./Sitze columns sit at the same offsets from the
# party's first column as the named CDU_gew/CDU_sitze do, and wherever the CDU
# block has a percentage column the NPD block's must equal 100 * votes / valid,
# which proves the column holds a party's votes. same_cols() then proves the
# overview and the source agree on these columns.
he_orig_path <- "raw/hessen/Original/Gemeindewahlen ab 1989.xlsx"
he_npd_cols <- function(sheet, prepared) {
  src <- read_excel(he_orig_path, sheet = sheet, col_names = FALSE, col_types = "text")
  nm <- names(prepared)
  shift <- match(c("CDU", "SPD"), nm) -
    c(src_label_col(src, "CDU", first = TRUE), src_label_col(src, "SPD", first = TRUE))
  stopifnot(!anyNA(shift), shift[1] == shift[2])
  j <- src_label_col(src, "NPD") + shift[1]
  num <- function(k) {
    if (is.na(k)) return(NA_real_)
    suppressWarnings(as.numeric(as.character(prepared[[k]])))
  }
  off <- function(suffix) match(paste0("CDU", suffix), nm) - match("CDU", nm)
  og <- off("_gew")
  os <- off("_sitze")
  valid <- num(match("GueltigeStimmen", nm))
  is_pct <- function(k, votes) {
    p <- num(k)
    ok <- !is.na(votes) & votes > 0
    any(ok) && all(!is.na(p[ok]) & abs(p[ok] - 100 * votes[ok] / valid[ok]) < 1e-6)
  }
  cdu_j <- match("CDU", nm)
  pct_off <- Filter(function(o) is_pct(cdu_j + o, num(cdu_j)), 1:3)
  if (length(pct_off) > 0) stopifnot(is_pct(j + pct_off[1], num(j)))
  pos <- c(match(c("GueltigeStimmen", "CDU"), nm), j)
  if (!is.na(og)) pos <- c(pos, match("CDU_gew", nm), j + og)
  if (!is.na(os)) pos <- c(pos, match("CDU_sitze", nm), j + os)
  stopifnot(!anyNA(pos), same_cols(prepared, src, pos))
  cat("Hessen", sheet, ": NPD votes in column", j, "(header shift", shift[1],
      if (length(pct_off) > 0) "; percentage check passed)\n" else "; no percentage column)\n")
  list(abs = num(j), gew = num(j + og), sitze = num(j + os))
}

###### Hessen 1989 Gemeinderatswahl ----
#### Load election data ----

hessen_1989_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "1989"
))

#### Delete white space ----
names(hessen_1989_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_1989_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_1989_gemeinderatswahl_data_sub <- hessen_1989_gemeinderatswahl_data

names(hessen_1989_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_1989_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_1989_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_1989_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_1989_gemeinderatswahl_data_sub[, election_year := "1989"]
hessen_1989_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_1989_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_1989_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_1989_gemeinderatswahl_data_sub$AGS_8dig <- hessen_1989_gemeinderatswahl_data_sub$AGS
hessen_1989_gemeinderatswahl_data_sub$Gebietsname <- hessen_1989_gemeinderatswahl_data_sub$Name
hessen_1989_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_1989_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_1989_gemeinderatswahl_data_sub$Wähler <- hessen_1989_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_1989_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_1989_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_1989_gemeinderatswahl_data_sub$abs_CDU <- hessen_1989_gemeinderatswahl_data_sub$CDU
hessen_1989_gemeinderatswahl_data_sub$abs_SPD <- hessen_1989_gemeinderatswahl_data_sub$SPD
hessen_1989_gemeinderatswahl_data_sub$abs_DIELINKE <- NA
hessen_1989_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_1989_gemeinderatswahl_data_sub$GRÜNE
hessen_1989_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_1989_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_1989_gemeinderatswahl_data_sub$abs_FDP <- hessen_1989_gemeinderatswahl_data_sub$FDP
hessen_1989_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_1989_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- NA

hessen_1989_gemeinderatswahl_data_sub$gew_CDU <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_SPD <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_DIELINKE <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_GRÜNE <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_FDP <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_1989_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- NA

hessen_1989_gemeinderatswahl_data_sub$sitze_CDU <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_SPD <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_DIELINKE <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_GRÜNE <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_FDP <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_1989_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- NA
he_npd <- he_npd_cols("1989", hessen_1989_gemeinderatswahl_data)
hessen_1989_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_1989_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_1989_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_1989_gemeinderatswahl_data_sub <- hessen_1989_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_1989_gemeinderatswahl_data_sub <-
  hessen_1989_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_1989_gemeinderatswahl_data_sub$Turnout <- hessen_1989_gemeinderatswahl_data_sub$Wähler /
  hessen_1989_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 1993 Gemeinderatswahl ----
#### Load election data ----

hessen_1993_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "1993"
))

#### Delete white space ----
names(hessen_1993_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_1993_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_1993_gemeinderatswahl_data_sub <- hessen_1993_gemeinderatswahl_data

names(hessen_1993_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_1993_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_1993_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_1993_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_1993_gemeinderatswahl_data_sub[, election_year := "1993"]
hessen_1993_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_1993_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_1993_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_1993_gemeinderatswahl_data_sub$AGS_8dig <- hessen_1993_gemeinderatswahl_data_sub$AGS
hessen_1993_gemeinderatswahl_data_sub$Gebietsname <- hessen_1993_gemeinderatswahl_data_sub$Name
hessen_1993_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_1993_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_1993_gemeinderatswahl_data_sub$Wähler <- hessen_1993_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_1993_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_1993_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_1993_gemeinderatswahl_data_sub$abs_CDU <- hessen_1993_gemeinderatswahl_data_sub$CDU
hessen_1993_gemeinderatswahl_data_sub$abs_SPD <- hessen_1993_gemeinderatswahl_data_sub$SPD
hessen_1993_gemeinderatswahl_data_sub$abs_DIELINKE <- NA
hessen_1993_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_1993_gemeinderatswahl_data_sub$Gruene
hessen_1993_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_1993_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_1993_gemeinderatswahl_data_sub$abs_FDP <- hessen_1993_gemeinderatswahl_data_sub$FDP
hessen_1993_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_1993_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- NA

hessen_1993_gemeinderatswahl_data_sub$gew_CDU <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_SPD <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_DIELINKE <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_GRÜNE <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_FDP <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_1993_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- NA

hessen_1993_gemeinderatswahl_data_sub$sitze_CDU <- hessen_1993_gemeinderatswahl_data_sub$CDU_sitze
hessen_1993_gemeinderatswahl_data_sub$sitze_SPD <- hessen_1993_gemeinderatswahl_data_sub$SPD_sitze
hessen_1993_gemeinderatswahl_data_sub$sitze_DIELINKE <- NA
hessen_1993_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_1993_gemeinderatswahl_data_sub$Gruene_sitze
hessen_1993_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_1993_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_1993_gemeinderatswahl_data_sub$sitze_FDP <- hessen_1993_gemeinderatswahl_data_sub$FDP_sitze
hessen_1993_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_1993_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- NA
he_npd <- he_npd_cols("1993", hessen_1993_gemeinderatswahl_data)
hessen_1993_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_1993_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_1993_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_1993_gemeinderatswahl_data_sub <- hessen_1993_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_1993_gemeinderatswahl_data_sub <-
  hessen_1993_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_1993_gemeinderatswahl_data_sub$Turnout <- hessen_1993_gemeinderatswahl_data_sub$Wähler /
  hessen_1993_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 1997 Gemeinderatswahl ----
#### Load election data ----

hessen_1997_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "1997"
))

#### Delete white space ----
names(hessen_1997_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_1997_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_1997_gemeinderatswahl_data_sub <- hessen_1997_gemeinderatswahl_data

names(hessen_1997_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_1997_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_1997_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_1997_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_1997_gemeinderatswahl_data_sub[, election_year := "1997"]
hessen_1997_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_1997_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_1997_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_1997_gemeinderatswahl_data_sub$AGS_8dig <- hessen_1997_gemeinderatswahl_data_sub$AGS
hessen_1997_gemeinderatswahl_data_sub$Gebietsname <- hessen_1997_gemeinderatswahl_data_sub$Name
hessen_1997_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_1997_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_1997_gemeinderatswahl_data_sub$Wähler <- hessen_1997_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_1997_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_1997_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_1997_gemeinderatswahl_data_sub$abs_CDU <- hessen_1997_gemeinderatswahl_data_sub$CDU
hessen_1997_gemeinderatswahl_data_sub$abs_SPD <- hessen_1997_gemeinderatswahl_data_sub$SPD
hessen_1997_gemeinderatswahl_data_sub$abs_DIELINKE <- NA
hessen_1997_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_1997_gemeinderatswahl_data_sub$Gruene
hessen_1997_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_1997_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_1997_gemeinderatswahl_data_sub$abs_FDP <- hessen_1997_gemeinderatswahl_data_sub$FDP
hessen_1997_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_1997_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- NA

hessen_1997_gemeinderatswahl_data_sub$gew_CDU <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_SPD <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_DIELINKE <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_GRÜNE <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_FDP <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_1997_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- NA

hessen_1997_gemeinderatswahl_data_sub$sitze_CDU <- hessen_1997_gemeinderatswahl_data_sub$CDU_sitze
hessen_1997_gemeinderatswahl_data_sub$sitze_SPD <- hessen_1997_gemeinderatswahl_data_sub$SPD_sitze
hessen_1997_gemeinderatswahl_data_sub$sitze_DIELINKE <- NA
hessen_1997_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_1997_gemeinderatswahl_data_sub$Gruene_sitze
hessen_1997_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_1997_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_1997_gemeinderatswahl_data_sub$sitze_FDP <- hessen_1997_gemeinderatswahl_data_sub$FDP_sitze
hessen_1997_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_1997_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- NA
he_npd <- he_npd_cols("1997", hessen_1997_gemeinderatswahl_data)
hessen_1997_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_1997_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_1997_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_1997_gemeinderatswahl_data_sub <- hessen_1997_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_1997_gemeinderatswahl_data_sub <-
  hessen_1997_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_1997_gemeinderatswahl_data_sub$Turnout <- hessen_1997_gemeinderatswahl_data_sub$Wähler /
  hessen_1997_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2001 Gemeinderatswahl ----
#### Load election data ----

hessen_2001_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2001"
))

#### Delete white space ----
names(hessen_2001_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2001_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2001_gemeinderatswahl_data_sub <- hessen_2001_gemeinderatswahl_data

names(hessen_2001_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2001_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2001_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2001_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2001_gemeinderatswahl_data_sub[, election_year := "2001"]
hessen_2001_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2001_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2001_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2001_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2001_gemeinderatswahl_data_sub$AGS
hessen_2001_gemeinderatswahl_data_sub$Gebietsname <- hessen_2001_gemeinderatswahl_data_sub$Name
hessen_2001_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2001_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2001_gemeinderatswahl_data_sub$Wähler <- hessen_2001_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2001_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2001_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2001_gemeinderatswahl_data_sub$abs_CDU <- hessen_2001_gemeinderatswahl_data_sub$CDU
hessen_2001_gemeinderatswahl_data_sub$abs_SPD <- hessen_2001_gemeinderatswahl_data_sub$SPD
hessen_2001_gemeinderatswahl_data_sub$abs_DIELINKE <- NA
hessen_2001_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2001_gemeinderatswahl_data_sub$Gruene
hessen_2001_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_2001_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_2001_gemeinderatswahl_data_sub$abs_FDP <- hessen_2001_gemeinderatswahl_data_sub$FDP
hessen_2001_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_2001_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- NA

hessen_2001_gemeinderatswahl_data_sub$gew_CDU <- hessen_2001_gemeinderatswahl_data_sub$CDU_gew
hessen_2001_gemeinderatswahl_data_sub$gew_SPD <- hessen_2001_gemeinderatswahl_data_sub$SPD_gew
hessen_2001_gemeinderatswahl_data_sub$gew_DIELINKE <- NA
hessen_2001_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2001_gemeinderatswahl_data_sub$Gruene_gew
hessen_2001_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_2001_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_2001_gemeinderatswahl_data_sub$gew_FDP <- hessen_2001_gemeinderatswahl_data_sub$FDP_gew
hessen_2001_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_2001_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- NA

hessen_2001_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2001_gemeinderatswahl_data_sub$CDU_sitze
hessen_2001_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2001_gemeinderatswahl_data_sub$SPD_sitze
hessen_2001_gemeinderatswahl_data_sub$sitze_DIELINKE <- NA
hessen_2001_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2001_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2001_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_2001_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_2001_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2001_gemeinderatswahl_data_sub$FDP_sitze
hessen_2001_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_2001_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- NA
he_npd <- he_npd_cols("2001", hessen_2001_gemeinderatswahl_data)
hessen_2001_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2001_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2001_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2001_gemeinderatswahl_data_sub <- hessen_2001_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2001_gemeinderatswahl_data_sub <-
  hessen_2001_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2001_gemeinderatswahl_data_sub$Turnout <- hessen_2001_gemeinderatswahl_data_sub$Wähler /
  hessen_2001_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2006 Gemeinderatswahl ----
#### Load election data ----

hessen_2006_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2006"
))

#### Delete white space ----
names(hessen_2006_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2006_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2006_gemeinderatswahl_data_sub <- hessen_2006_gemeinderatswahl_data

names(hessen_2006_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2006_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2006_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2006_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2006_gemeinderatswahl_data_sub[, election_year := "2006"]
hessen_2006_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2006_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2006_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2006_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2006_gemeinderatswahl_data_sub$AGS
hessen_2006_gemeinderatswahl_data_sub$Gebietsname <- hessen_2006_gemeinderatswahl_data_sub$Name
hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2006_gemeinderatswahl_data_sub$Wähler <- hessen_2006_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2006_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2006_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2006_gemeinderatswahl_data_sub$abs_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU
hessen_2006_gemeinderatswahl_data_sub$abs_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD
hessen_2006_gemeinderatswahl_data_sub$abs_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE
hessen_2006_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene
hessen_2006_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP
hessen_2006_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler

hessen_2006_gemeinderatswahl_data_sub$gew_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU_gew
hessen_2006_gemeinderatswahl_data_sub$gew_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD_gew
hessen_2006_gemeinderatswahl_data_sub$gew_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE_gew
hessen_2006_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene_gew
hessen_2006_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP_gew
hessen_2006_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler_gew

hessen_2006_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler_sitze
he_npd <- he_npd_cols("2006", hessen_2006_gemeinderatswahl_data)
hessen_2006_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2006_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2006_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2006_gemeinderatswahl_data_sub <- hessen_2006_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2006_gemeinderatswahl_data_sub <-
  hessen_2006_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2006_gemeinderatswahl_data_sub$Turnout <- hessen_2006_gemeinderatswahl_data_sub$Wähler /
  hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2006 Gemeinderatswahl ----
#### Load election data ----

hessen_2006_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2006"
))

#### Delete white space ----
names(hessen_2006_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2006_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2006_gemeinderatswahl_data_sub <- hessen_2006_gemeinderatswahl_data

names(hessen_2006_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2006_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2006_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2006_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2006_gemeinderatswahl_data_sub[, election_year := "2006"]
hessen_2006_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2006_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2006_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2006_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2006_gemeinderatswahl_data_sub$AGS
hessen_2006_gemeinderatswahl_data_sub$Gebietsname <- hessen_2006_gemeinderatswahl_data_sub$Name
hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2006_gemeinderatswahl_data_sub$Wähler <- hessen_2006_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2006_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2006_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2006_gemeinderatswahl_data_sub$abs_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU
hessen_2006_gemeinderatswahl_data_sub$abs_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD
hessen_2006_gemeinderatswahl_data_sub$abs_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE
hessen_2006_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene
hessen_2006_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP
hessen_2006_gemeinderatswahl_data_sub$abs_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler

hessen_2006_gemeinderatswahl_data_sub$gew_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU_gew
hessen_2006_gemeinderatswahl_data_sub$gew_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD_gew
hessen_2006_gemeinderatswahl_data_sub$gew_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE_gew
hessen_2006_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene_gew
hessen_2006_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP_gew
hessen_2006_gemeinderatswahl_data_sub$gew_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler_gew

hessen_2006_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2006_gemeinderatswahl_data_sub$CDU_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2006_gemeinderatswahl_data_sub$SPD_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_DIELINKE <- hessen_2006_gemeinderatswahl_data_sub$DIELINKE_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2006_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_PIRATEN <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2006_gemeinderatswahl_data_sub$FDP_sitze
hessen_2006_gemeinderatswahl_data_sub$sitze_DiePARTEI <- NA
hessen_2006_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- hessen_2006_gemeinderatswahl_data_sub$FreieWaehler_sitze
he_npd <- he_npd_cols("2006", hessen_2006_gemeinderatswahl_data)
hessen_2006_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2006_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2006_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2006_gemeinderatswahl_data_sub <- hessen_2006_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2006_gemeinderatswahl_data_sub <-
  hessen_2006_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2006_gemeinderatswahl_data_sub$Turnout <- hessen_2006_gemeinderatswahl_data_sub$Wähler /
  hessen_2006_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2011 Gemeinderatswahl ----
#### Load election data ----

hessen_2011_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2011"
))

#### Delete white space ----
names(hessen_2011_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2011_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2011_gemeinderatswahl_data_sub <- hessen_2011_gemeinderatswahl_data

names(hessen_2011_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2011_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2011_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2011_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2011_gemeinderatswahl_data_sub[, election_year := "2011"]
hessen_2011_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2011_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2011_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2011_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2011_gemeinderatswahl_data_sub$AGS
hessen_2011_gemeinderatswahl_data_sub$Gebietsname <- hessen_2011_gemeinderatswahl_data_sub$Name
hessen_2011_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2011_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2011_gemeinderatswahl_data_sub$Wähler <- hessen_2011_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2011_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2011_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2011_gemeinderatswahl_data_sub$abs_CDU <- hessen_2011_gemeinderatswahl_data_sub$CDU
hessen_2011_gemeinderatswahl_data_sub$abs_SPD <- hessen_2011_gemeinderatswahl_data_sub$SPD
hessen_2011_gemeinderatswahl_data_sub$abs_DIELINKE <- hessen_2011_gemeinderatswahl_data_sub$DIELINKE
hessen_2011_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2011_gemeinderatswahl_data_sub$Gruene
hessen_2011_gemeinderatswahl_data_sub$abs_AfD <- NA
hessen_2011_gemeinderatswahl_data_sub$abs_PIRATEN <- hessen_2011_gemeinderatswahl_data_sub$PIRATEN
hessen_2011_gemeinderatswahl_data_sub$abs_FDP <- hessen_2011_gemeinderatswahl_data_sub$FDP
hessen_2011_gemeinderatswahl_data_sub$abs_DiePARTEI <- hessen_2011_gemeinderatswahl_data_sub$DiePartei
hessen_2011_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- hessen_2011_gemeinderatswahl_data_sub$FreieWaehler

hessen_2011_gemeinderatswahl_data_sub$gew_CDU <- hessen_2011_gemeinderatswahl_data_sub$CDU_gew
hessen_2011_gemeinderatswahl_data_sub$gew_SPD <- hessen_2011_gemeinderatswahl_data_sub$SPD_gew
hessen_2011_gemeinderatswahl_data_sub$gew_DIELINKE <- hessen_2011_gemeinderatswahl_data_sub$DIELINKE_gew
hessen_2011_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2011_gemeinderatswahl_data_sub$Gruene_gew
hessen_2011_gemeinderatswahl_data_sub$gew_AfD <- NA
hessen_2011_gemeinderatswahl_data_sub$gew_PIRATEN <- hessen_2011_gemeinderatswahl_data_sub$PIRATEN_gew
hessen_2011_gemeinderatswahl_data_sub$gew_FDP <- hessen_2011_gemeinderatswahl_data_sub$FDP_gew
hessen_2011_gemeinderatswahl_data_sub$gew_DiePARTEI <- hessen_2011_gemeinderatswahl_data_sub$DiePartei_gew
hessen_2011_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- hessen_2011_gemeinderatswahl_data_sub$FreieWaehler_gew

hessen_2011_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2011_gemeinderatswahl_data_sub$CDU_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2011_gemeinderatswahl_data_sub$SPD_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_DIELINKE <- hessen_2011_gemeinderatswahl_data_sub$DIELINKE_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2011_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_AfD <- NA
hessen_2011_gemeinderatswahl_data_sub$sitze_PIRATEN <- hessen_2011_gemeinderatswahl_data_sub$PIRATEN_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2011_gemeinderatswahl_data_sub$FDP_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_DiePARTEI <- hessen_2011_gemeinderatswahl_data_sub$DiePartei_sitze
hessen_2011_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- hessen_2011_gemeinderatswahl_data_sub$FreieWaehler_sitze
he_npd <- he_npd_cols("2011", hessen_2011_gemeinderatswahl_data)
hessen_2011_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2011_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2011_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2011_gemeinderatswahl_data_sub <- hessen_2011_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2011_gemeinderatswahl_data_sub <-
  hessen_2011_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2011_gemeinderatswahl_data_sub$Turnout <- hessen_2011_gemeinderatswahl_data_sub$Wähler /
  hessen_2011_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2016 Gemeinderatswahl ----
#### Load election data ----

hessen_2016_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2016"
))

#### Delete white space ----
names(hessen_2016_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2016_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2016_gemeinderatswahl_data_sub <- hessen_2016_gemeinderatswahl_data

names(hessen_2016_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2016_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2016_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2016_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2016_gemeinderatswahl_data_sub[, election_year := "2016"]
hessen_2016_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2016_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2016_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2016_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2016_gemeinderatswahl_data_sub$AGS
hessen_2016_gemeinderatswahl_data_sub$Gebietsname <- hessen_2016_gemeinderatswahl_data_sub$Name
hessen_2016_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2016_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2016_gemeinderatswahl_data_sub$Wähler <- hessen_2016_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2016_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2016_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2016_gemeinderatswahl_data_sub$abs_CDU <- hessen_2016_gemeinderatswahl_data_sub$CDU
hessen_2016_gemeinderatswahl_data_sub$abs_SPD <- hessen_2016_gemeinderatswahl_data_sub$SPD
hessen_2016_gemeinderatswahl_data_sub$abs_DIELINKE <- hessen_2016_gemeinderatswahl_data_sub$DIELINKE
hessen_2016_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2016_gemeinderatswahl_data_sub$Gruene
hessen_2016_gemeinderatswahl_data_sub$abs_AfD <- hessen_2016_gemeinderatswahl_data_sub$AfD
hessen_2016_gemeinderatswahl_data_sub$abs_PIRATEN <- hessen_2016_gemeinderatswahl_data_sub$PIRATEN
hessen_2016_gemeinderatswahl_data_sub$abs_FDP <- hessen_2016_gemeinderatswahl_data_sub$FDP
hessen_2016_gemeinderatswahl_data_sub$abs_DiePARTEI <- hessen_2016_gemeinderatswahl_data_sub$DiePartei
hessen_2016_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- hessen_2016_gemeinderatswahl_data_sub$FreieWaehler

hessen_2016_gemeinderatswahl_data_sub$gew_CDU <- hessen_2016_gemeinderatswahl_data_sub$CDU_gew
hessen_2016_gemeinderatswahl_data_sub$gew_SPD <- hessen_2016_gemeinderatswahl_data_sub$SPD_gew
hessen_2016_gemeinderatswahl_data_sub$gew_DIELINKE <- hessen_2016_gemeinderatswahl_data_sub$DIELINKE_gew
hessen_2016_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2016_gemeinderatswahl_data_sub$Gruene_gew
hessen_2016_gemeinderatswahl_data_sub$gew_AfD <- hessen_2016_gemeinderatswahl_data_sub$AfD_gew
hessen_2016_gemeinderatswahl_data_sub$gew_PIRATEN <- hessen_2016_gemeinderatswahl_data_sub$PIRATEN_gew
hessen_2016_gemeinderatswahl_data_sub$gew_FDP <- hessen_2016_gemeinderatswahl_data_sub$FDP_gew
hessen_2016_gemeinderatswahl_data_sub$gew_DiePARTEI <- hessen_2016_gemeinderatswahl_data_sub$DiePartei_gew
hessen_2016_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- hessen_2016_gemeinderatswahl_data_sub$FreieWaehler_gew

hessen_2016_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2016_gemeinderatswahl_data_sub$CDU_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2016_gemeinderatswahl_data_sub$SPD_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_DIELINKE <- hessen_2016_gemeinderatswahl_data_sub$DIELINKE_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2016_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_AfD <- hessen_2016_gemeinderatswahl_data_sub$AfD_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_PIRATEN <- hessen_2016_gemeinderatswahl_data_sub$PIRATEN_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2016_gemeinderatswahl_data_sub$FDP_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_DiePARTEI <- hessen_2016_gemeinderatswahl_data_sub$DiePartei_sitze
hessen_2016_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- hessen_2016_gemeinderatswahl_data_sub$FreieWaehler_sitze
he_npd <- he_npd_cols("2016", hessen_2016_gemeinderatswahl_data)
hessen_2016_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2016_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2016_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2016_gemeinderatswahl_data_sub <- hessen_2016_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2016_gemeinderatswahl_data_sub <-
  hessen_2016_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2016_gemeinderatswahl_data_sub$Turnout <- hessen_2016_gemeinderatswahl_data_sub$Wähler /
  hessen_2016_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2021 Gemeinderatswahl ----
#### Load election data ----

hessen_2021_gemeinderatswahl_data <- as.data.table(read_excel(
  "raw/hessen/overview_gemeinderatswahlen.xlsx",
  sheet = "2021"
))

#### Delete white space ----
names(hessen_2021_gemeinderatswahl_data) <- str_replace_all(
  names(hessen_2021_gemeinderatswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
hessen_2021_gemeinderatswahl_data_sub <- hessen_2021_gemeinderatswahl_data

names(hessen_2021_gemeinderatswahl_data_sub)

# Creating non-existing variables ----
hessen_2021_gemeinderatswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
hessen_2021_gemeinderatswahl_data_sub[, Bundesland := "Hessen"]
hessen_2021_gemeinderatswahl_data_sub[, Gebietsname := ""]
hessen_2021_gemeinderatswahl_data_sub[, election_year := "2021"]
hessen_2021_gemeinderatswahl_data_sub[, election_type := "Kommunalwahlen"]
hessen_2021_gemeinderatswahl_data_sub[, IDIRB := ""]
hessen_2021_gemeinderatswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
hessen_2021_gemeinderatswahl_data_sub$AGS_8dig <- hessen_2021_gemeinderatswahl_data_sub$AGS
hessen_2021_gemeinderatswahl_data_sub$Gebietsname <- hessen_2021_gemeinderatswahl_data_sub$Name
hessen_2021_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt <- hessen_2021_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt
hessen_2021_gemeinderatswahl_data_sub$Wähler <- hessen_2021_gemeinderatswahl_data_sub$Waehlerinsgesamt
hessen_2021_gemeinderatswahl_data_sub$GültigeStimmen <- hessen_2021_gemeinderatswahl_data_sub$GueltigeStimmen

hessen_2021_gemeinderatswahl_data_sub$abs_CDU <- hessen_2021_gemeinderatswahl_data_sub$CDU
hessen_2021_gemeinderatswahl_data_sub$abs_SPD <- hessen_2021_gemeinderatswahl_data_sub$SPD
hessen_2021_gemeinderatswahl_data_sub$abs_DIELINKE <- hessen_2021_gemeinderatswahl_data_sub$DIELINKE
hessen_2021_gemeinderatswahl_data_sub$abs_GRÜNE <- hessen_2021_gemeinderatswahl_data_sub$Gruene
hessen_2021_gemeinderatswahl_data_sub$abs_AfD <- hessen_2021_gemeinderatswahl_data_sub$AfD
hessen_2021_gemeinderatswahl_data_sub$abs_PIRATEN <- hessen_2021_gemeinderatswahl_data_sub$PIRATEN
hessen_2021_gemeinderatswahl_data_sub$abs_FDP <- hessen_2021_gemeinderatswahl_data_sub$FDP
hessen_2021_gemeinderatswahl_data_sub$abs_DiePARTEI <- hessen_2021_gemeinderatswahl_data_sub$DiePartei
hessen_2021_gemeinderatswahl_data_sub$abs_FREIEWÄHLER <- hessen_2021_gemeinderatswahl_data_sub$FreieWaehler

hessen_2021_gemeinderatswahl_data_sub$gew_CDU <- hessen_2021_gemeinderatswahl_data_sub$CDU_gew
hessen_2021_gemeinderatswahl_data_sub$gew_SPD <- hessen_2021_gemeinderatswahl_data_sub$SPD_gew
hessen_2021_gemeinderatswahl_data_sub$gew_DIELINKE <- hessen_2021_gemeinderatswahl_data_sub$DIELINKE_gew
hessen_2021_gemeinderatswahl_data_sub$gew_GRÜNE <- hessen_2021_gemeinderatswahl_data_sub$Gruene_gew
hessen_2021_gemeinderatswahl_data_sub$gew_AfD <- hessen_2021_gemeinderatswahl_data_sub$AfD_gew
hessen_2021_gemeinderatswahl_data_sub$gew_PIRATEN <- hessen_2021_gemeinderatswahl_data_sub$PIRATEN_gew
hessen_2021_gemeinderatswahl_data_sub$gew_FDP <- hessen_2021_gemeinderatswahl_data_sub$FDP_gew
hessen_2021_gemeinderatswahl_data_sub$gew_DiePARTEI <- hessen_2021_gemeinderatswahl_data_sub$DiePartei_gew
hessen_2021_gemeinderatswahl_data_sub$gew_FREIEWÄHLER <- hessen_2021_gemeinderatswahl_data_sub$FreieWaehler_gew

hessen_2021_gemeinderatswahl_data_sub$sitze_CDU <- hessen_2021_gemeinderatswahl_data_sub$CDU_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_SPD <- hessen_2021_gemeinderatswahl_data_sub$SPD_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_DIELINKE <- hessen_2021_gemeinderatswahl_data_sub$DIELINKE_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_GRÜNE <- hessen_2021_gemeinderatswahl_data_sub$Gruene_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_AfD <- hessen_2021_gemeinderatswahl_data_sub$AfD_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_PIRATEN <- hessen_2021_gemeinderatswahl_data_sub$PIRATEN_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_FDP <- hessen_2021_gemeinderatswahl_data_sub$FDP_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_DiePARTEI <- hessen_2021_gemeinderatswahl_data_sub$DiePartei_sitze
hessen_2021_gemeinderatswahl_data_sub$sitze_FREIEWÄHLER <- hessen_2021_gemeinderatswahl_data_sub$FreieWaehler_sitze
he_npd <- he_npd_cols("2021", hessen_2021_gemeinderatswahl_data)
hessen_2021_gemeinderatswahl_data_sub$abs_NPD_HEIMAT <- he_npd$abs
hessen_2021_gemeinderatswahl_data_sub$gew_NPD_HEIMAT <- he_npd$gew
hessen_2021_gemeinderatswahl_data_sub$sitze_NPD_HEIMAT <- he_npd$sitze

# Creating new dataframe with selected vars ----
hessen_2021_gemeinderatswahl_data_sub <- hessen_2021_gemeinderatswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

hessen_2021_gemeinderatswahl_data_sub <-
  hessen_2021_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
hessen_2021_gemeinderatswahl_data_sub$Turnout <- hessen_2021_gemeinderatswahl_data_sub$Wähler /
  hessen_2021_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


###### Hessen 2026 Gemeindevertretungswahl (15 March 2026) ----
# Source: Landeswahlleiter / 23degrees portal (semicolon CSV: row1 title, row2 headers,
# row3 position numbers, row4+ data). Party vote counts are in "<party> absolut" columns;
# these are CUMULATIVE Kumulieren/Panaschieren votes (GültigeStimmen >> Wähler). AGS_8dig
# is the 6-digit code (the "06" prefix is added at the Hessen merge below). BSW (new in
# 2026) is broken out; Volt + minor parties + local Wählergruppen fold into "other" at the
# global merge step. read via readLines (quoted, BOM CSV; line 1 = title, line 2 =
# column headers, data from line 3 — there is NO separate position-number row).
# Keep only rows whose Gebietsschlüssel is numeric (robust to any stray rows).
he26m_lines <- readLines(
  "raw/Hessen_2026_portal/Wahlergebnisse_Gemeindewahl2026_Hessen.csv",
  encoding = "UTF-8", warn = FALSE)
he26m_hdr <- gsub('^"|"$', '', trimws(strsplit(he26m_lines[2], ";")[[1]]))
he26m_rows <- lapply(strsplit(he26m_lines[3:length(he26m_lines)], ";"),
                     function(r) { r <- gsub('^"|"$', '', r); length(r) <- length(he26m_hdr); r })
he26m_rows <- he26m_rows[vapply(he26m_rows,
                     function(r) grepl("^[0-9]{6,}$", gsub("[^0-9]", "", r[1])), logical(1))]
he26m <- as.data.table(do.call(rbind, he26m_rows))
setnames(he26m, he26m_hdr)
# Drop Gemeinden that held a Mehrheitswahl (no party lists submitted): the portal
# reports no party-vote results for them (Gültige Stimmen blank), so they carry no
# proportional shares. (2 in 2026: Wohratal, Rasdorf.)
he26m <- he26m[grepl("[0-9]", `Gültige Stimmen`)]

.he26_gs <- gsub("[^0-9]", "", he26m[["Gebietsschlüssel"]])
.he26_a6 <- substr(.he26_gs, nchar(.he26_gs) - 5L, nchar(.he26_gs))  # 6-digit; "06" added at merge
.he26_a6[.he26_a6 == "415000"] <- "435014"  # Hanau: portal codes it as pseudo-kreisfrei 415000
.he26_num <- function(nm) suppressWarnings(as.numeric(gsub("[^0-9]", "", he26m[[nm]])))
hessen_2026_gemeinderatswahl_data_sub <- data.table(
  AGS_8dig = .he26_a6,
  Bundesland = "Hessen",
  Gebietsname = trimws(he26m[["Gebietsbezeichnung"]]),
  election_year = "2026",
  election_type = "Kommunalwahlen",
  IDIRB = "", IDBA = "",
  Wahlberechtigteinsgesamt = .he26_num("Wahlberechtigte"),
  Wähler = .he26_num("Wählerinnen und Wähler"),
  GültigeStimmen = .he26_num("Gültige Stimmen"),
  abs_CDU = .he26_num("CDU absolut"),
  abs_SPD = .he26_num("SPD absolut"),
  abs_DIELINKE = .he26_num("Die Linke absolut"),
  abs_GRÜNE = .he26_num("GRÜNE absolut"),
  abs_AfD = .he26_num("AfD absolut"),
  abs_PIRATEN = .he26_num("PIRATEN absolut"),
  abs_FDP = .he26_num("FDP absolut"),
  abs_DiePARTEI = .he26_num("Die PARTEI absolut"),
  abs_FREIEWÄHLER = .he26_num("FREIE WÄHLER absolut"),
  abs_BSW = .he26_num("BSW absolut"),
  # Die Heimat stood in 3 Gemeinden; like every party here, no seats are carried
  abs_NPD_HEIMAT = .he26_num("HEIMAT absolut")
)
# vote shares (same idiom as the per-year blocks above)
hessen_2026_gemeinderatswahl_data_sub <-
  hessen_2026_gemeinderatswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))
hessen_2026_gemeinderatswahl_data_sub$Turnout <-
  hessen_2026_gemeinderatswahl_data_sub$Wähler /
  hessen_2026_gemeinderatswahl_data_sub$Wahlberechtigteinsgesamt


####### Merge files and save overall output for Hessen ----
# Merge. rbindlist(fill = TRUE) coerces differing column types across the year
# blocks (as the original base rbind did) AND fills NA for the BSW columns that
# exist only from 2026 on.
hessen_kommunalwahlen <- as.data.frame(data.table::rbindlist(list(
  hessen_1989_gemeinderatswahl_data_sub,
  hessen_1993_gemeinderatswahl_data_sub,
  hessen_1997_gemeinderatswahl_data_sub,
  hessen_2001_gemeinderatswahl_data_sub,
  hessen_2006_gemeinderatswahl_data_sub,
  hessen_2011_gemeinderatswahl_data_sub,
  hessen_2016_gemeinderatswahl_data_sub,
  hessen_2021_gemeinderatswahl_data_sub,
  hessen_2026_gemeinderatswahl_data_sub
), fill = TRUE))

# Replace - with NA
hessen_kommunalwahlen[hessen_kommunalwahlen == "-"] <- NA

# Fix AGS
hessen_kommunalwahlen$AGS_8dig <- paste(
  "06",
  hessen_kommunalwahlen$AGS_8dig,
  sep = ""
)

# Save
#write_csv(hessen_kommunalwahlen, here::here("output/hessen_kommunalwahlen.csv"))

# ----
######### NIEDERSACHSEN ----
###### Niedersachsen 1991 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_1991_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_1991.xls",
  sheet = "results"
)) %>%
  filter(Einheit == "ZAHL") %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde)
  )

niedersachsen_1991_kreiswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_kreiswahlen_1991.xls",
  sheet = "results"
)) %>%
  filter(
    Einheit == "ZAHL",
    grepl(",Stadt", Name) | grepl(",Landeshptst", Name),
    nchar(Gemeinde) == 3
  ) %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde, "000")
  )

#### Delete white space ----
names(niedersachsen_1991_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_1991_gemeinderatswahlen_data),
  fixed(" "),
  ""
)
names(niedersachsen_1991_kreiswahlen_data) <- str_replace_all(
  names(niedersachsen_1991_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Bind ----
niedersachsen_1991_gemeinderatswahlen_data_sub <- niedersachsen_1991_gemeinderatswahlen_data %>%
  rbind(niedersachsen_1991_kreiswahlen_data)

#### Recoding ----
# Creating non-existing variables ----
niedersachsen_1991_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_1991_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_1991_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_1991_gemeinderatswahlen_data_sub[, election_year := "1991"]
niedersachsen_1991_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_1991_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_1991_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_1991_gemeinderatswahlen_data_sub$AGS_8dig <- niedersachsen_1991_gemeinderatswahlen_data_sub$Gemeinde
niedersachsen_1991_gemeinderatswahlen_data_sub$Gebietsname <- niedersachsen_1991_gemeinderatswahlen_data_sub$Name
niedersachsen_1991_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_1991_gemeinderatswahlen_data_sub$'Wahlberechtigte'
niedersachsen_1991_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_1991_gemeinderatswahlen_data_sub$Waehler
niedersachsen_1991_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_1991_gemeinderatswahlen_data_sub$gueltigeStimmen

niedersachsen_1991_gemeinderatswahlen_data_sub$abs_CDU <- niedersachsen_1991_gemeinderatswahlen_data_sub$CDU
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_SPD <- niedersachsen_1991_gemeinderatswahlen_data_sub$SPD
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_GRÜNE <- niedersachsen_1991_gemeinderatswahlen_data_sub$Gruene
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_AfD <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_FDP <- niedersachsen_1991_gemeinderatswahlen_data_sub$FDP
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

niedersachsen_1991_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_CDU <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_SPD <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_FDP <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
# NPD: own column in both the Gemeinde and the kreisfreie-Stadt (Kreiswahl) file
niedersachsen_1991_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_1991_gemeinderatswahlen_data_sub$NPD)
niedersachsen_1991_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_1991_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
niedersachsen_1991_gemeinderatswahlen_data_sub <- niedersachsen_1991_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_1991_gemeinderatswahlen_data_sub <-
  niedersachsen_1991_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_1991_gemeinderatswahlen_data_sub$Turnout <- niedersachsen_1991_gemeinderatswahlen_data_sub$Wähler /
  niedersachsen_1991_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Niedersachsen 1996 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_1996_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_1996.xls",
  sheet = "results"
)) %>%
  filter(Einheit == "ZAHL") %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde)
  )

niedersachsen_1996_kreiswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_kreiswahlen_1996.xls",
  sheet = "results"
)) %>%
  filter(
    Einheit == "ZAHL",
    grepl(",Stadt", Name) | grepl(",Landeshptst", Name),
    nchar(Gemeinde) == 3
  ) %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde, "000")
  )

#### Delete white space ----
names(niedersachsen_1996_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_1996_gemeinderatswahlen_data),
  fixed(" "),
  ""
)
names(niedersachsen_1996_kreiswahlen_data) <- str_replace_all(
  names(niedersachsen_1996_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Bind ----
niedersachsen_1996_gemeinderatswahlen_data_sub <- niedersachsen_1996_gemeinderatswahlen_data %>%
  rbind(niedersachsen_1996_kreiswahlen_data)

#### Recoding ----
# Creating non-existing variables ----
niedersachsen_1996_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_1996_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_1996_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_1996_gemeinderatswahlen_data_sub[, election_year := "1996"]
niedersachsen_1996_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_1996_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_1996_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_1996_gemeinderatswahlen_data_sub$AGS_8dig <- niedersachsen_1996_gemeinderatswahlen_data_sub$Gemeinde
niedersachsen_1996_gemeinderatswahlen_data_sub$Gebietsname <- niedersachsen_1996_gemeinderatswahlen_data_sub$Name
niedersachsen_1996_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_1996_gemeinderatswahlen_data_sub$`Wahlberechtigte`
niedersachsen_1996_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_1996_gemeinderatswahlen_data_sub$Waehler
niedersachsen_1996_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_1996_gemeinderatswahlen_data_sub$gueltigeStimmen

niedersachsen_1996_gemeinderatswahlen_data_sub$abs_CDU <- niedersachsen_1996_gemeinderatswahlen_data_sub$CDU
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_SPD <- niedersachsen_1996_gemeinderatswahlen_data_sub$SPD
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_DIELINKE <- niedersachsen_1996_gemeinderatswahlen_data_sub$Linke
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_GRÜNE <- niedersachsen_1996_gemeinderatswahlen_data_sub$Gruene
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_AfD <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_FDP <- niedersachsen_1996_gemeinderatswahlen_data_sub$FDP
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

niedersachsen_1996_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_CDU <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_SPD <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_FDP <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_1996_gemeinderatswahlen_data_sub$NPD)
niedersachsen_1996_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_1996_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
niedersachsen_1996_gemeinderatswahlen_data_sub <- niedersachsen_1996_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_1996_gemeinderatswahlen_data_sub <-
  niedersachsen_1996_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_1996_gemeinderatswahlen_data_sub$Turnout <- niedersachsen_1996_gemeinderatswahlen_data_sub$Wähler /
  niedersachsen_1996_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Niedersachsen 2001 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_2001_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2001.xls",
  sheet = "results"
)) %>%
  filter(Einheit == "ZAHL") %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde)
  )

niedersachsen_2001_kreiswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_kreiswahlen_2001.xls",
  sheet = "results"
)) %>%
  filter(
    Einheit == "ZAHL",
    grepl(",Stadt", Name) | grepl(",Landeshptst", Name),
    nchar(Gemeinde) == 3
  ) %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde, "000")
  )

#### Delete white space ----
names(niedersachsen_2001_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_2001_gemeinderatswahlen_data),
  fixed(" "),
  ""
)
names(niedersachsen_2001_kreiswahlen_data) <- str_replace_all(
  names(niedersachsen_2001_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Bind ----
niedersachsen_2001_gemeinderatswahlen_data_sub <- niedersachsen_2001_gemeinderatswahlen_data %>%
  rbind(niedersachsen_2001_kreiswahlen_data)

#### Recoding ----
# Creating non-existing variables ----
niedersachsen_2001_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_2001_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2001_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_2001_gemeinderatswahlen_data_sub[, election_year := "2001"]
niedersachsen_2001_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_2001_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_2001_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2001_gemeinderatswahlen_data_sub$AGS_8dig <- niedersachsen_2001_gemeinderatswahlen_data_sub$Gemeinde
niedersachsen_2001_gemeinderatswahlen_data_sub$Gebietsname <- niedersachsen_2001_gemeinderatswahlen_data_sub$Name
niedersachsen_2001_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_2001_gemeinderatswahlen_data_sub$`Wahlberechtigte`
niedersachsen_2001_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_2001_gemeinderatswahlen_data_sub$Waehler
niedersachsen_2001_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_2001_gemeinderatswahlen_data_sub$gueltigeStimmen

niedersachsen_2001_gemeinderatswahlen_data_sub$abs_CDU <- niedersachsen_2001_gemeinderatswahlen_data_sub$CDU
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_SPD <- niedersachsen_2001_gemeinderatswahlen_data_sub$SPD
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_GRÜNE <- niedersachsen_2001_gemeinderatswahlen_data_sub$Gruene
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_AfD <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_FDP <- niedersachsen_2001_gemeinderatswahlen_data_sub$FDP
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

niedersachsen_2001_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_CDU <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_SPD <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_FDP <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_2001_gemeinderatswahlen_data_sub$NPD)
niedersachsen_2001_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_2001_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
niedersachsen_2001_gemeinderatswahlen_data_sub <- niedersachsen_2001_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_2001_gemeinderatswahlen_data_sub <-
  niedersachsen_2001_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_2001_gemeinderatswahlen_data_sub$Turnout <- niedersachsen_2001_gemeinderatswahlen_data_sub$Wähler /
  niedersachsen_2001_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Niedersachsen 2006 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_2006_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2006.xls",
  sheet = "results"
)) %>%
  filter(Einheit == "ZAHL") %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde)
  )

niedersachsen_2006_kreiswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_kreiswahlen_2006.xls",
  sheet = "results"
)) %>%
  filter(
    Einheit == "ZAHL",
    grepl(",Stadt", Name) | grepl(",Landeshptst", Name),
    nchar(Gemeinde) == 3
  ) %>%
  mutate(
    Gemeinde = paste0("03", Gemeinde, "000")
  )

#### Delete white space ----
names(niedersachsen_2006_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_2006_gemeinderatswahlen_data),
  fixed(" "),
  ""
)
names(niedersachsen_2006_kreiswahlen_data) <- str_replace_all(
  names(niedersachsen_2006_kreiswahlen_data),
  fixed(" "),
  ""
)

#### Bind ----
niedersachsen_2006_gemeinderatswahlen_data_sub <- niedersachsen_2006_gemeinderatswahlen_data %>%
  rbind(niedersachsen_2006_kreiswahlen_data)

#### Recoding ----
# Creating non-existing variables ----
niedersachsen_2006_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_2006_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2006_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_2006_gemeinderatswahlen_data_sub[, election_year := "2006"]
niedersachsen_2006_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_2006_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_2006_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2006_gemeinderatswahlen_data_sub$AGS_8dig <- niedersachsen_2006_gemeinderatswahlen_data_sub$Gemeinde
niedersachsen_2006_gemeinderatswahlen_data_sub$Gebietsname <- niedersachsen_2006_gemeinderatswahlen_data_sub$Name
niedersachsen_2006_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_2006_gemeinderatswahlen_data_sub$`Wahlberechtigte`
niedersachsen_2006_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_2006_gemeinderatswahlen_data_sub$Waehler
niedersachsen_2006_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_2006_gemeinderatswahlen_data_sub$gueltigeStimmen

niedersachsen_2006_gemeinderatswahlen_data_sub$abs_CDU <- niedersachsen_2006_gemeinderatswahlen_data_sub$CDU
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_SPD <- niedersachsen_2006_gemeinderatswahlen_data_sub$SPD
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_DIELINKE <- niedersachsen_2006_gemeinderatswahlen_data_sub$Linke
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_GRÜNE <- niedersachsen_2006_gemeinderatswahlen_data_sub$Gruene
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_AfD <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_FDP <- niedersachsen_2006_gemeinderatswahlen_data_sub$FDP
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

niedersachsen_2006_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_CDU <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_SPD <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_FDP <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_2006_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Creating new dataframe with selected vars ----
niedersachsen_2006_gemeinderatswahlen_data_sub <- niedersachsen_2006_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_2006_gemeinderatswahlen_data_sub <-
  niedersachsen_2006_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_2006_gemeinderatswahlen_data_sub$Turnout <- niedersachsen_2006_gemeinderatswahlen_data_sub$Wähler /
  niedersachsen_2006_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### Niedersachsen 2011 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_2011_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2011_anzahl.xlsx",
  sheet = "summary"
))
niedersachsen_2011_gemeinderatswahlen_data_sitze <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2011_sitze.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(niedersachsen_2011_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_2011_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Merge seat counts (2011) ----
# Seat file shares the AGS key; suffix its columns with _sitze (Thueringen
# pattern) and merge onto the vote data on the raw un-prefixed AGS key.
names(niedersachsen_2011_gemeinderatswahlen_data_sitze) <- str_replace_all(
  names(niedersachsen_2011_gemeinderatswahlen_data_sitze),
  fixed(" "),
  ""
)
names(niedersachsen_2011_gemeinderatswahlen_data_sitze) <- str_c(
  names(niedersachsen_2011_gemeinderatswahlen_data_sitze),
  "_sitze"
)
niedersachsen_2011_gemeinderatswahlen_data <- merge(
  niedersachsen_2011_gemeinderatswahlen_data,
  niedersachsen_2011_gemeinderatswahlen_data_sitze,
  by.x = "AGS(Stadtkennziffer/Gemeindekennziffer)",
  by.y = "AGS(Stadtkennziffer/Gemeindekennziffer)_sitze",
  all.x = TRUE
)

#### Recoding ----
# Create new dataframe ----
niedersachsen_2011_gemeinderatswahlen_data_sub <- niedersachsen_2011_gemeinderatswahlen_data %>%
  mutate(
    `AGS(Stadtkennziffer/Gemeindekennziffer)` = paste0(
      "03",
      `AGS(Stadtkennziffer/Gemeindekennziffer)`
    )
  )

names(niedersachsen_2011_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
niedersachsen_2011_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_2011_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2011_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_2011_gemeinderatswahlen_data_sub[, election_year := "2011"]
niedersachsen_2011_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_2011_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_2011_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2011_gemeinderatswahlen_data_sub$AGS_8dig <- niedersachsen_2011_gemeinderatswahlen_data_sub$"AGS(Stadtkennziffer/Gemeindekennziffer)"
niedersachsen_2011_gemeinderatswahlen_data_sub$Gebietsname <- niedersachsen_2011_gemeinderatswahlen_data_sub$"NamederStadt/Gemeinde"
niedersachsen_2011_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_2011_gemeinderatswahlen_data_sub$'Wahlberechtigtegesamt'
niedersachsen_2011_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_2011_gemeinderatswahlen_data_sub$Wählerinsgesamt
niedersachsen_2011_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_2011_gemeinderatswahlen_data_sub$GültigeStimmen

niedersachsen_2011_gemeinderatswahlen_data_sub$abs_CDU <- niedersachsen_2011_gemeinderatswahlen_data_sub$CDU
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_SPD <- niedersachsen_2011_gemeinderatswahlen_data_sub$SPD
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_DIELINKE <- niedersachsen_2011_gemeinderatswahlen_data_sub$'DIELINKE.'
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_GRÜNE <- niedersachsen_2011_gemeinderatswahlen_data_sub$GRÜNE
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_AfD <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_PIRATEN <- niedersachsen_2011_gemeinderatswahlen_data_sub$PIRATENNiedersachsen
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_FDP <- niedersachsen_2011_gemeinderatswahlen_data_sub$FDP
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

niedersachsen_2011_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_CDU <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`CDU(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_SPD <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`SPD(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_DIELINKE <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`DIELINKE.(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_GRÜNE <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`GRÜNE(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_PIRATEN <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`PIRATENNiedersachsen(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_FDP <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`FDP(insgesamt)_sitze`)
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$NPD)
niedersachsen_2011_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_2011_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- as.numeric(niedersachsen_2011_gemeinderatswahlen_data_sub$`NPD(insgesamt)_sitze`)

# Creating new dataframe with selected vars ----
niedersachsen_2011_gemeinderatswahlen_data_sub <- niedersachsen_2011_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_2011_gemeinderatswahlen_data_sub <-
  niedersachsen_2011_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_2011_gemeinderatswahlen_data_sub$Turnout <- niedersachsen_2011_gemeinderatswahlen_data_sub$Wähler /
  niedersachsen_2011_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### Niedersachsen 2016 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_2016_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2016.xlsx",
  sheet = "anzahl"
))
# NPD: the anzahl sheet is Tabelle 4b of the same workbook with its header
# renamed, and the NPD column lost its name there. Take it by the position
# Tabelle 4b's own header gives it, proven on the values (see same_cols()),
# before the seat merge below reorders the columns.
ni16_src <- read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2016.xlsx",
  sheet = "Tabelle 4b",
  col_names = FALSE,
  col_types = "text"
)
ni16_npd_j <- src_label_col(ni16_src, "NPD")
stopifnot(same_cols(
  niedersachsen_2016_gemeinderatswahlen_data,
  ni16_src,
  pos = c(match(c("GueltigeStimmen", "CDU"), names(niedersachsen_2016_gemeinderatswahlen_data)), ni16_npd_j)
))
niedersachsen_2016_gemeinderatswahlen_data$NPD <- suppressWarnings(as.numeric(as.character(niedersachsen_2016_gemeinderatswahlen_data[[ni16_npd_j]])))
niedersachsen_2016_gemeinderatswahlen_data_sitze <- as.data.table(read_excel(
  "raw/niedersachsen/niedersachsen_gemeinderatswahlen_2016.xlsx",
  sheet = "sitze"
))

niedersachsen_2016_gemeinderatswahlen_data_sitze <-
  niedersachsen_2016_gemeinderatswahlen_data_sitze %>%
  filter(MG %in% niedersachsen_2016_gemeinderatswahlen_data$MG)

#### Merge seat counts (2016) ----
# MG (municipality name) is a unique 1:1 key in both the anzahl and sitze sheets.
niedersachsen_2016_gemeinderatswahlen_data <- merge(
  niedersachsen_2016_gemeinderatswahlen_data,
  niedersachsen_2016_gemeinderatswahlen_data_sitze[, .(
    MG,
    CDU_sitze = CDU, SPD_sitze = SPD, Gruene_sitze = Gruene,
    FDP_sitze = FDP, DIELINKE_sitze = DIELINKE, AfD_sitze = AfD
  )],
  by = "MG", all.x = TRUE
)

niedersachsen_2016_gemeinderatswahlen_data <-
  niedersachsen_2016_gemeinderatswahlen_data %>%
  mutate(
    EG = paste0("03", EG)
  )


#### Delete white space ----
names(niedersachsen_2016_gemeinderatswahlen_data) <- str_replace_all(
  names(niedersachsen_2016_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
niedersachsen_2016_gemeinderatswahlen_data_sub <- niedersachsen_2016_gemeinderatswahlen_data

names(niedersachsen_2016_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
niedersachsen_2016_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
niedersachsen_2016_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2016_gemeinderatswahlen_data_sub[, Gebietsname := ""]
niedersachsen_2016_gemeinderatswahlen_data_sub[, election_year := "2016"]
niedersachsen_2016_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_2016_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_2016_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2016_gemeinderatswahlen_data_sub$AGS_8dig <- parse_number(
  niedersachsen_2016_gemeinderatswahlen_data_sub$EG
)
niedersachsen_2016_gemeinderatswahlen_data_sub$Gebietsname <- gsub(
  "[^a-z A-Z]",
  "",
  niedersachsen_2016_gemeinderatswahlen_data_sub$MG
)
niedersachsen_2016_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_2016_gemeinderatswahlen_data_sub$'Wahlberechtigung'
niedersachsen_2016_gemeinderatswahlen_data_sub$Wähler <- niedersachsen_2016_gemeinderatswahlen_data_sub$Waehler
niedersachsen_2016_gemeinderatswahlen_data_sub$GültigeStimmen <- niedersachsen_2016_gemeinderatswahlen_data_sub$GueltigeStimmen

niedersachsen_2016_gemeinderatswahlen_data_sub$abs_CDU <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$CDU
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_SPD <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$SPD
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_DIELINKE <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$DIELINKE
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_GRÜNE <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$Gruene
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_AfD <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$AfD
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_PIRATEN <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$PIRATEN
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_FDP <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$FDP
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_DiePARTEI <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$DiePARTEI
)
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$FreieWaehler
)

niedersachsen_2016_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_CDU <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$CDU_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_SPD <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$SPD_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_DIELINKE <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$DIELINKE_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_GRÜNE <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$Gruene_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_AfD <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$AfD_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_FDP <- as.numeric(niedersachsen_2016_gemeinderatswahlen_data_sub$FDP_sitze)
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- niedersachsen_2016_gemeinderatswahlen_data_sub$NPD
niedersachsen_2016_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_2016_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA # the sitze sheet carries the main parties only

# Creating new dataframe with selected vars ----
niedersachsen_2016_gemeinderatswahlen_data_sub <- niedersachsen_2016_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_2016_gemeinderatswahlen_data_sub <-
  niedersachsen_2016_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_2016_gemeinderatswahlen_data_sub$Turnout <- as.numeric(
  niedersachsen_2016_gemeinderatswahlen_data_sub$Wähler
) /
  as.numeric(
    niedersachsen_2016_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt
  )


# Niedersachsen Cities 2011 & 2016 ----------------------------------------

niedersachsen_2011_16_staedte <- read_excel(
  "processed/niedersachsen_2011_16_staedte.xlsx"
)

niedersachsen_2011_16_staedte <- niedersachsen_2011_16_staedte %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(
    vars(matches("_XXX")),
    list(~ paste(sub("_XXX", "", .), sep = ""))
  ) %>%
  mutate(election_year = as.character(election_year))

# Calculating turnout ----
niedersachsen_2011_16_staedte$Turnout <- as.numeric(
  niedersachsen_2011_16_staedte$Wähler
) /
  as.numeric(niedersachsen_2011_16_staedte$Wahlberechtigteinsgesamt)


###### Niedersachsen 2021 Gemeinderatswahlen ----
#### Load election data ----
niedersachsen_2021_gemeinderatswahlen_data <- as.data.table(read_xlsx(
  "raw/niedersachsen/niedersachsen_kommunalwahlen_2021.xlsx",
  sheet = "M5000314",
  skip = 13
)) |>

  rename(label = 1) |>

  filter(label != "%") |>
  mutate(
    Gebietsname = lag(label),
    AGS_8dig = str_extract(Gebietsname, "^[:digit:]{6}(?= )")
  ) |>
  filter(!is.na(AGS_8dig), !str_detect(Gebietsname, "gemfr\\."), `3` != "-") |>

  mutate(
    AGS_8dig = paste0("03", AGS_8dig),
    Gebietsname = Gebietsname |> str_remove_all("[:digit:]") |> str_squish()
  ) |>

  # no samtgemeinden -- keyed on the AGS suffix (400-499), NOT on the name:
  # the raw Gebietsname column is width-truncated, so three SG rows lose their
  # ", SG" suffix ("Eschershausen-Stadtold.,S", "Lüchow (Wendland),SG",
  # "Oldendorf-Himmelpforten,S") and survived the old name test, double
  # counting 87,021 valid votes on top of their member Gemeinden.
  # (gemeindefreie Bezirke, suffix 501, are already removed by the
  # "gemfr\\." filter above.)
  filter(!(as.integer(str_sub(AGS_8dig, 6, 8)) %in% 400:499))


niedersachsen_2021_gemeinderatswahlen_data_sub <- niedersachsen_2021_gemeinderatswahlen_data

names(niedersachsen_2021_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
niedersachsen_2021_gemeinderatswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2021_gemeinderatswahlen_data_sub[, election_year := "2021"]
niedersachsen_2021_gemeinderatswahlen_data_sub[,
  election_type := "Kommunalwahlen"
]
niedersachsen_2021_gemeinderatswahlen_data_sub[, IDIRB := ""]
niedersachsen_2021_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2021_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`1`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$Wähler <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`2`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$GültigeStimmen <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`3`
)

niedersachsen_2021_gemeinderatswahlen_data_sub$abs_CDU <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`4`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_SPD <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`5`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_DIELINKE <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`22`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_GRÜNE <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`6`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_AfD <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`9`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_PIRATEN <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`41`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_FDP <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`7`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_DiePARTEI <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`23`
)
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$`31`
)

niedersachsen_2021_gemeinderatswahlen_data_sub$gew_CDU <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_SPD <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_AfD <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_FDP <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_CDU <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_SPD <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_AfD <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_FDP <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_2021_gemeinderatswahlen_data_sub$`36`) # column 36 = NPD in the header row
niedersachsen_2021_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
niedersachsen_2021_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA


# add NUTS3 level election results for Kreisfreie Städte

v_cities_nds = c(
  "Braunschweig, Stadt" = "03101000",
  "Delmenhorst, Stadt" = "03401000",
  "Emden, Stadt" = "03402000",
  "Oldenburg (Oldb), Stadt" = "03403000",
  "Osnabrück, Stadt" = "03404000",
  "Salzgitter, Stadt" = "03102000",
  "Wilhelmshaven, Stadt" = "03405000",
  "Wolfsburg, Stadt" = "03103000"
)

niedersachsen_2021_kreiswahlen_data <- as.data.table(read_csv(
  "raw/niedersachsen/niedersachsen_kreiswahlen_2021.csv"
)) |>
  mutate(AGS_8dig = paste0("03", Wahlkreis, "000")) |>

  # only keep cities
  right_join(
    tibble(AGS_8dig = v_cities_nds, Gebietsname = names(v_cities_nds)),
    by = "AGS_8dig"
  )


niedersachsen_2021_kreiswahlen_data_sub <- niedersachsen_2021_kreiswahlen_data

names(niedersachsen_2021_kreiswahlen_data_sub)

# Creating non-existing variables ----
niedersachsen_2021_kreiswahlen_data_sub[, Bundesland := "Niedersachsen"]
niedersachsen_2021_kreiswahlen_data_sub[, election_year := "2021"]
niedersachsen_2021_kreiswahlen_data_sub[, election_type := "Kommunalwahlen"]
niedersachsen_2021_kreiswahlen_data_sub[, IDIRB := ""]
niedersachsen_2021_kreiswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
niedersachsen_2021_kreiswahlen_data_sub$Wahlberechtigteinsgesamt <- niedersachsen_2021_kreiswahlen_data_sub$Wahlberechtigte
niedersachsen_2021_kreiswahlen_data_sub$Wähler <- niedersachsen_2021_kreiswahlen_data_sub$Wähler
niedersachsen_2021_kreiswahlen_data_sub$GültigeStimmen <- niedersachsen_2021_kreiswahlen_data_sub$`Gültige Stimmen`

niedersachsen_2021_kreiswahlen_data_sub$abs_CDU <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`CDU Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_SPD <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`SPD Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_DIELINKE <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`DIE LINKE. Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_GRÜNE <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`GRÜNE Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_AfD <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`AfD Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_PIRATEN <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`PIRATEN Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_FDP <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`FDP Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_DiePARTEI <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`Die PARTEI Stimmen`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_FREIEWÄHLER <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`FREIE WÄHLER Stimmen`
)

niedersachsen_2021_kreiswahlen_data_sub$sitze_CDU <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`CDU Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_SPD <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`SPD Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_DIELINKE <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`DIE LINKE. Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_GRÜNE <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`GRÜNE Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_AfD <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`AfD Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_PIRATEN <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`PIRATEN Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_FDP <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`FDP Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_DiePARTEI <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`Die PARTEI Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$sitze_FREIEWÄHLER <- as.numeric(
  niedersachsen_2021_kreiswahlen_data_sub$`FREIE WÄHLER Sitze`
)
niedersachsen_2021_kreiswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(niedersachsen_2021_kreiswahlen_data_sub$`NPD Stimmen`)
niedersachsen_2021_kreiswahlen_data_sub$sitze_NPD_HEIMAT <- as.numeric(niedersachsen_2021_kreiswahlen_data_sub$`NPD Sitze`)


# bind to dataframe
niedersachsen_2021_gemeinderatswahlen_data_sub <- bind_rows(
  niedersachsen_2021_gemeinderatswahlen_data_sub,
  niedersachsen_2021_kreiswahlen_data_sub
)


# Creating new dataframe with selected vars ----
niedersachsen_2021_gemeinderatswahlen_data_sub <- niedersachsen_2021_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]


# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

niedersachsen_2021_gemeinderatswahlen_data_sub <-
  niedersachsen_2021_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
niedersachsen_2021_gemeinderatswahlen_data_sub$Turnout <- as.numeric(
  niedersachsen_2021_gemeinderatswahlen_data_sub$Wähler
) /
  as.numeric(
    niedersachsen_2021_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt
  )


###### Niedersachsen 1981 + 1986 Gemeindewahlen ----
# The LSN compilation "Niedersachsen_1981-1996_Gemeindewahl.xml" covers four
# elections (29.09.1981, 5.10.1986, 6.10.1991, 15.09.1996). It arrived inside an
# otherwise unreferenced zip and was never ingested, so the municipal series
# began at 1991. Only 1981 and 1986 are taken here — 1991 and 1996 keep their
# existing, richer sources.
#
# The file is read straight out of the zip so nothing under raw/ changes. It is
# SpreadsheetML 2003 with the same layout as the Kreistagswahl compilation the
# county pipeline already parses: a MergeAcross="10" label row per territorial
# unit, then a "Stimmen" section whose rows are labelled "<prefix> dd.mm.yyyy".
# The only difference is the prefix — GW here, KW there — and the columns are
# identical: 1 Wahlberechtigte, 2 Wähler, 3 gültige Stimmen, 4 CDU, 5 SPD,
# 6 FDP, 7 GRÜNE, 8 Sonstige (an aggregate, skipped), 9/10 ABG.
#
# Verified against the existing data by parsing 1991 and 1996 from this same
# file: 1028 of 1029 municipalities match the shipped 1991 figures exactly, and
# every CDU share is identical. See the two source disagreements noted below.
# The script runs with the working directory set to data/municipal_elections
# (line 38), so this uses here::here() rather than a bare relative path.
ni_gw_zip <- here::here(
  "data/municipal_elections/raw/Gemeinderatswahlen-20251010T211103Z-1-001.zip"
)
ni_gw_member <- "Gemeinderatswahlen/Niedersachsen/Niedersachsen_1981-1996_Gemeindewahl.xml"

ni_gw_keep_entities <- function(codes, code_lengths, is_indented) {
  codes_6d <- codes[code_lengths == 6]
  prefixes_3d <- unique(substr(codes_6d, 1, 3))
  codes_3d <- codes[code_lengths == 3]
  kreisfrei_3d <- codes_3d[!codes_3d %in% prefixes_3d]
  keep <- rep(FALSE, length(codes))
  for (i in seq_along(codes)) {
    cl <- code_lengths[i]; cc <- codes[i]
    if (cl == 6) {
      suffix <- as.numeric(substr(cc, 4, 6))
      # A suffix of 400 or more is a Samtgemeinde, i.e. an aggregate of the
      # member Gemeinden that are listed separately. The county pipeline's
      # shared helper also keeps indented rows regardless of suffix, which lets
      # exactly one through here (Sottrum, SG 03357406) and would double-count
      # its members. Municipal rows are Gemeinden only.
      if (suffix < 400) keep[i] <- TRUE
    } else if (cl == 3 && cc %in% kreisfrei_3d) {
      keep[i] <- TRUE
    }
  }
  keep
}

ni_gw_parse <- function(zipfile, member, years_keep, prefix = "GW") {
  if (!file.exists(zipfile)) stop("NI compilation not found: ", zipfile)
  if (is.na(member)) {
    lines <- readLines(zipfile, warn = FALSE)
  } else {
    con <- unz(zipfile, member)
    lines <- tryCatch(readLines(con, warn = FALSE),
                      error = function(e) stop("Cannot read '", member, "' from ",
                                               zipfile, ": ", conditionMessage(e)))
    close(con)
  }
  if (length(lines) == 0) stop("Empty read from ", zipfile)

  merge_idx <- grep('MergeAcross="10"', lines)
  merge_text <- sapply(merge_idx, function(i) {
    m <- regmatches(lines[i], gregexpr("<Data[^>]*>([^<]*)</Data>", lines[i]))[[1]]
    if (length(m) == 0) return("")
    sub("<Data[^>]*>", "", sub("</Data>", "", m[1]))
  })
  is_geo <- !grepl("Stimmen|Anteile", merge_text)
  geo_names <- merge_text[is_geo]
  stim_idx <- merge_idx[grepl("Stimmen", merge_text)]
  antl_idx <- merge_idx[grepl("Anteile", merge_text)]
  stopifnot(length(geo_names) == length(stim_idx),
            length(geo_names) == length(antl_idx))

  codes <- sub("\\s+.*", "", trimws(geo_names))
  keep <- ni_gw_keep_entities(codes, nchar(codes), grepl("^\\s", geo_names))

  out <- list()
  for (ki in which(keep)) {
    ags <- if (nchar(codes[ki]) == 3) paste0("03", codes[ki], "000") else paste0("03", codes[ki])
    nm  <- trimws(sub("^\\s*\\S+\\s+", "", geo_names[ki]))
    for (rs in grep("<Row>", lines[(stim_idx[ki] + 1):(antl_idx[ki] - 1)])) {
      dl <- stim_idx[ki] + rs
      re <- dl - 1 + grep("</Row>", lines[dl:min(dl + 20, length(lines))])[1]
      if (is.na(re)) next
      rb <- paste(lines[dl:re], collapse = "")
      m <- regmatches(rb, gregexpr("<Data[^>]*>([^<]*)</Data>", rb))[[1]]
      vr <- sub("<Data[^>]*>", "", sub("</Data>", "", m))
      label <- trimws(vr[1]); vr <- vr[-1]
      suppressWarnings(vals <- as.numeric(vr))
      if (!grepl(paste0("^", prefix), label)) next
      dp <- strsplit(trimws(sub(paste0("^", prefix, "\\s+"), "", label)), "\\.")[[1]]
      if (length(dp) != 3) next
      yr <- as.integer(dp[3])
      if (!yr %in% years_keep) next
      out[[length(out) + 1]] <- data.table(
        AGS_8dig = ags, Gebietsname = nm, election_year = as.character(yr),
        Wahlberechtigteinsgesamt = vals[1], `Wähler` = vals[2],
        `GültigeStimmen` = vals[3],
        abs_CDU = vals[4], abs_SPD = vals[5], abs_FDP = vals[6],
        `abs_GRÜNE` = vals[7]
      )
    }
  }
  rbindlist(out)
}

niedersachsen_1981_1986_gemeindewahl <- ni_gw_parse(
  ni_gw_zip, ni_gw_member, years_keep = c(1981L, 1986L)
)

# The nine kreisfreie Städte are printed as "-" in the Gemeindewahl compilation
# because a kreisfreie Stadt holds a single council election, which the LSN
# files under Kreistagswahl instead. It is the same election, so take those rows
# from the Kreistagswahl compilation rather than leaving Hannover, Braunschweig
# and the rest out of the municipal series -- 1991 onward include them.
ni_kw_file <- here::here(
  "data/county_elections/raw/Kreistagswahlen/Niedersachsen",
  "Niedersachsen_1981-1996_Kreistagswahl.xml"
)
if (file.exists(ni_kw_file)) {
  ni_kfs <- ni_gw_parse(ni_kw_file, member = NA_character_,
                        years_keep = c(1981L, 1986L), prefix = "KW")
  ni_kfs <- ni_kfs[grepl("000$", AGS_8dig)]          # 3-digit codes = kreisfrei
  ni_have <- niedersachsen_1981_1986_gemeindewahl[
    !is.na(Wahlberechtigteinsgesamt), .(AGS_8dig, election_year)]
  ni_kfs <- ni_kfs[!ni_have, on = .(AGS_8dig, election_year)]
  niedersachsen_1981_1986_gemeindewahl <- rbindlist(list(
    niedersachsen_1981_1986_gemeindewahl[
      !ni_kfs, on = .(AGS_8dig, election_year)],
    ni_kfs), use.names = TRUE, fill = TRUE)
  cat("  filled", nrow(ni_kfs), "kreisfreie-Stadt rows from the Kreistagswahl file\n")
}

# Fill the fixed municipal schema; this source has no Linke/AfD/Piraten/PARTEI/
# Freie-Wähler breakdown and no seat counts, and "other" is derived downstream.
niedersachsen_1981_1986_gemeindewahl[, `:=`(
  Bundesland = "Niedersachsen", election_type = "Kommunalwahlen",
  IDIRB = "", IDBA = "",
  abs_DIELINKE = NA, abs_AfD = NA, abs_PIRATEN = NA,
  abs_DiePARTEI = NA, `abs_FREIEWÄHLER` = NA
)]
for (v in c("CDU","SPD","DIELINKE","GRÜNE","AfD","PIRATEN","FDP","DiePARTEI","FREIEWÄHLER")) {
  niedersachsen_1981_1986_gemeindewahl[[paste0("gew_", v)]] <- NA
  niedersachsen_1981_1986_gemeindewahl[[paste0("sitze_", v)]] <- NA
}

stopifnot(
  all(nchar(niedersachsen_1981_1986_gemeindewahl$AGS_8dig) == 8),
  !any(duplicated(niedersachsen_1981_1986_gemeindewahl[, .(AGS_8dig, election_year)])),
  all(niedersachsen_1981_1986_gemeindewahl$`Wähler` <=
        niedersachsen_1981_1986_gemeindewahl$Wahlberechtigteinsgesamt, na.rm = TRUE)
)

niedersachsen_1981_1986_gemeindewahl <- niedersachsen_1981_1986_gemeindewahl[, .(
  AGS_8dig, Bundesland, Gebietsname, election_year, election_type, IDIRB, IDBA,
  Wahlberechtigteinsgesamt, `Wähler`, `GültigeStimmen`,
  abs_CDU, abs_SPD, abs_DIELINKE, `abs_GRÜNE`, abs_AfD, abs_PIRATEN, abs_FDP,
  abs_DiePARTEI, `abs_FREIEWÄHLER`,
  gew_CDU, gew_SPD, gew_DIELINKE, `gew_GRÜNE`, gew_AfD, gew_PIRATEN, gew_FDP,
  gew_DiePARTEI, `gew_FREIEWÄHLER`,
  sitze_CDU, sitze_SPD, sitze_DIELINKE, `sitze_GRÜNE`, sitze_AfD, sitze_PIRATEN,
  sitze_FDP, sitze_DiePARTEI, `sitze_FREIEWÄHLER`
)]

niedersachsen_1981_1986_gemeindewahl <-
  niedersachsen_1981_1986_gemeindewahl %>%
  mutate_at(vars(contains('abs')),
            .funs = list(XXX = ~ . / as.numeric(`GültigeStimmen`))) %>%
  rename_at(vars(matches("abs") & matches("X")),
            list(~ paste(sub("abs_", "prop_", .), sep = "_"))) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Every state block computes its own "Turnout"; it is renamed to turnout later.
niedersachsen_1981_1986_gemeindewahl$Turnout <-
  as.numeric(niedersachsen_1981_1986_gemeindewahl$`Wähler`) /
  as.numeric(niedersachsen_1981_1986_gemeindewahl$Wahlberechtigteinsgesamt)

cat("NI 1981/1986:", nrow(niedersachsen_1981_1986_gemeindewahl), "rows\n")

####### Merge files and save overall output for Niedersachsen ----
# Merge (fill = TRUE: the 2006 files have no NPD column)
niedersachsen_kommunalwahlen <- rbindlist(list(
  niedersachsen_1991_gemeinderatswahlen_data_sub,
  niedersachsen_1996_gemeinderatswahlen_data_sub,
  niedersachsen_2001_gemeinderatswahlen_data_sub,
  niedersachsen_2006_gemeinderatswahlen_data_sub,
  niedersachsen_2011_gemeinderatswahlen_data_sub,
  niedersachsen_2016_gemeinderatswahlen_data_sub,
  niedersachsen_2021_gemeinderatswahlen_data_sub
), use.names = TRUE, fill = TRUE)

niedersachsen_kommunalwahlen <- niedersachsen_kommunalwahlen |>
  bind_rows(niedersachsen_2011_16_staedte) |>
  bind_rows(niedersachsen_1981_1986_gemeindewahl)

# Replace - with NA
niedersachsen_kommunalwahlen[niedersachsen_kommunalwahlen == "-"] <- NA


# Fix Gebietsnamen
niedersachsen_kommunalwahlen$Gebietsname <- str_replace(
  niedersachsen_kommunalwahlen$Gebietsname,
  "MG",
  ""
)
niedersachsen_kommunalwahlen$Gebietsname <- str_replace(
  niedersachsen_kommunalwahlen$Gebietsname,
  "EG",
  ""
)


# Save
#write_csv(niedersachsen_kommunalwahlen, here::here("output/niedersachsen_kommunalwahlen.csv"))

# ----
# ----

######### SACHSEN ----
###### Sachsen 1994 Gemeinderatswahlen ----
#### Load election data ----

sachsen_1994_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_1994.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_1994_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_1994_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_1994_gemeinderatswahlen_data_sub <- sachsen_1994_gemeinderatswahlen_data

# Creating non-existing variables ----
sachsen_1994_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_1994_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_1994_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_1994_gemeinderatswahlen_data_sub[, election_year := "1994"]
sachsen_1994_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_1994_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_1994_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_1994_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_1994_gemeinderatswahlen_data_sub$AGS
sachsen_1994_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_1994_gemeinderatswahlen_data_sub$Gemeindename
sachsen_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_1994_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_1994_gemeinderatswahlen_data_sub$Wähler <- sachsen_1994_gemeinderatswahlen_data_sub$Waehler
sachsen_1994_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_1994_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_1994_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_1994_gemeinderatswahlen_data_sub$CDU
sachsen_1994_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_1994_gemeinderatswahlen_data_sub$SPD
sachsen_1994_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_1994_gemeinderatswahlen_data_sub$DIELINKE
sachsen_1994_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_1994_gemeinderatswahlen_data_sub$GRUENE
sachsen_1994_gemeinderatswahlen_data_sub$abs_AfD <- NA
sachsen_1994_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sachsen_1994_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_1994_gemeinderatswahlen_data_sub$FDP
sachsen_1994_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sachsen_1994_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_1994_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_1994_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_1994_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_1994_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_1994_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_1994_gemeinderatswahlen_data_sub$NPD)
sachsen_1994_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_1994_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_1994_gemeinderatswahlen_data_sub <- sachsen_1994_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_1994_gemeinderatswahlen_data_sub <-
  sachsen_1994_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_1994_gemeinderatswahlen_data_sub$Turnout <- sachsen_1994_gemeinderatswahlen_data_sub$Wähler /
  sachsen_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_1994_gemeinderatswahlen_data_sub <- sachsen_1994_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 1999 Gemeinderatswahlen ----
#### Load election data ----

sachsen_1999_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_1999.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_1999_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_1999_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_1999_gemeinderatswahlen_data_sub <- sachsen_1999_gemeinderatswahlen_data

names(sachsen_1999_gemeinderatswahlen_data_sub)


# Creating non-existing variables ----
sachsen_1999_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_1999_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_1999_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_1999_gemeinderatswahlen_data_sub[, election_year := "1999"]
sachsen_1999_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_1999_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_1999_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_1999_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_1999_gemeinderatswahlen_data_sub$AGS
sachsen_1999_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_1999_gemeinderatswahlen_data_sub$Gemeindename
sachsen_1999_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_1999_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_1999_gemeinderatswahlen_data_sub$Wähler <- sachsen_1999_gemeinderatswahlen_data_sub$Waehler
sachsen_1999_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_1999_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_1999_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_1999_gemeinderatswahlen_data_sub$CDU
sachsen_1999_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_1999_gemeinderatswahlen_data_sub$SPD
sachsen_1999_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_1999_gemeinderatswahlen_data_sub$DIELINKE
sachsen_1999_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_1999_gemeinderatswahlen_data_sub$GRUENE
sachsen_1999_gemeinderatswahlen_data_sub$abs_AfD <- NA
sachsen_1999_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sachsen_1999_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_1999_gemeinderatswahlen_data_sub$FDP
sachsen_1999_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sachsen_1999_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_1999_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_1999_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_1999_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_1999_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_1999_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_1999_gemeinderatswahlen_data_sub$NPD)
sachsen_1999_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_1999_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_1999_gemeinderatswahlen_data_sub <- sachsen_1999_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_1999_gemeinderatswahlen_data_sub <-
  sachsen_1999_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_1999_gemeinderatswahlen_data_sub$Turnout <- sachsen_1999_gemeinderatswahlen_data_sub$Wähler /
  sachsen_1999_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


# Remove !nchar(AGS)==8 ----
sachsen_1999_gemeinderatswahlen_data_sub <- sachsen_1999_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 2004 Gemeinderatswahlen ----
#### Load election data ----

sachsen_2004_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_2004.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_2004_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_2004_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_2004_gemeinderatswahlen_data_sub <- sachsen_2004_gemeinderatswahlen_data

names(sachsen_2004_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
sachsen_2004_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_2004_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_2004_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_2004_gemeinderatswahlen_data_sub[, election_year := "2004"]
sachsen_2004_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_2004_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_2004_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_2004_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_2004_gemeinderatswahlen_data_sub$AGS
sachsen_2004_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_2004_gemeinderatswahlen_data_sub$Gemeindename
sachsen_2004_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_2004_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_2004_gemeinderatswahlen_data_sub$Wähler <- sachsen_2004_gemeinderatswahlen_data_sub$Waehler
sachsen_2004_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_2004_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_2004_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_2004_gemeinderatswahlen_data_sub$CDU
sachsen_2004_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_2004_gemeinderatswahlen_data_sub$SPD
sachsen_2004_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_2004_gemeinderatswahlen_data_sub$DIELINKE
sachsen_2004_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_2004_gemeinderatswahlen_data_sub$GRUENE
sachsen_2004_gemeinderatswahlen_data_sub$abs_AfD <- NA
sachsen_2004_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sachsen_2004_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_2004_gemeinderatswahlen_data_sub$FDP
sachsen_2004_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sachsen_2004_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_2004_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_2004_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_2004_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_2004_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_2004_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_2004_gemeinderatswahlen_data_sub$NPD)
sachsen_2004_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_2004_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_2004_gemeinderatswahlen_data_sub <- sachsen_2004_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_2004_gemeinderatswahlen_data_sub <-
  sachsen_2004_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_2004_gemeinderatswahlen_data_sub$Turnout <- sachsen_2004_gemeinderatswahlen_data_sub$Wähler /
  sachsen_2004_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_2004_gemeinderatswahlen_data_sub <- sachsen_2004_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 2009 Gemeinderatswahlen ----
#### Load election data ----

sachsen_2009_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_2009.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_2009_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_2009_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_2009_gemeinderatswahlen_data_sub <- sachsen_2009_gemeinderatswahlen_data

names(sachsen_2009_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
sachsen_2009_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_2009_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_2009_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_2009_gemeinderatswahlen_data_sub[, election_year := "2009"]
sachsen_2009_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_2009_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_2009_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_2009_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_2009_gemeinderatswahlen_data_sub$AGS
sachsen_2009_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_2009_gemeinderatswahlen_data_sub$Gemeindename
sachsen_2009_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_2009_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_2009_gemeinderatswahlen_data_sub$Wähler <- sachsen_2009_gemeinderatswahlen_data_sub$Waehler
sachsen_2009_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_2009_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_2009_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_2009_gemeinderatswahlen_data_sub$CDU
sachsen_2009_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_2009_gemeinderatswahlen_data_sub$SPD
sachsen_2009_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_2009_gemeinderatswahlen_data_sub$DIELINKE
sachsen_2009_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_2009_gemeinderatswahlen_data_sub$GRUENE
sachsen_2009_gemeinderatswahlen_data_sub$abs_AfD <- NA
sachsen_2009_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sachsen_2009_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_2009_gemeinderatswahlen_data_sub$FDP
sachsen_2009_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sachsen_2009_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_2009_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_2009_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_2009_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_2009_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_2009_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_2009_gemeinderatswahlen_data_sub$NPD)
sachsen_2009_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_2009_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_2009_gemeinderatswahlen_data_sub <- sachsen_2009_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_2009_gemeinderatswahlen_data_sub <-
  sachsen_2009_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_2009_gemeinderatswahlen_data_sub$Turnout <- sachsen_2009_gemeinderatswahlen_data_sub$Wähler /
  sachsen_2009_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_2009_gemeinderatswahlen_data_sub <- sachsen_2009_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 2014 Gemeinderatswahlen ----
#### Load election data ----

sachsen_2014_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_2014.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_2014_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_2014_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_2014_gemeinderatswahlen_data_sub <- sachsen_2014_gemeinderatswahlen_data

names(sachsen_2014_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
sachsen_2014_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_2014_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_2014_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_2014_gemeinderatswahlen_data_sub[, election_year := "2014"]
sachsen_2014_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_2014_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_2014_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_2014_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_2014_gemeinderatswahlen_data_sub$AGS
sachsen_2014_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_2014_gemeinderatswahlen_data_sub$Gemeindename
sachsen_2014_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_2014_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_2014_gemeinderatswahlen_data_sub$Wähler <- sachsen_2014_gemeinderatswahlen_data_sub$Waehler
sachsen_2014_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_2014_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_2014_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_2014_gemeinderatswahlen_data_sub$CDU
sachsen_2014_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_2014_gemeinderatswahlen_data_sub$SPD
sachsen_2014_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_2014_gemeinderatswahlen_data_sub$DIELINKE
sachsen_2014_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_2014_gemeinderatswahlen_data_sub$GRUENE
sachsen_2014_gemeinderatswahlen_data_sub$abs_AfD <- sachsen_2014_gemeinderatswahlen_data_sub$AfD
sachsen_2014_gemeinderatswahlen_data_sub$abs_PIRATEN <- sachsen_2014_gemeinderatswahlen_data_sub$PIRATEN
sachsen_2014_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_2014_gemeinderatswahlen_data_sub$FDP
sachsen_2014_gemeinderatswahlen_data_sub$abs_DiePARTEI <- sachsen_2014_gemeinderatswahlen_data_sub$DiePARTEI
sachsen_2014_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_2014_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_2014_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_2014_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_2014_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_2014_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_2014_gemeinderatswahlen_data_sub$NPD)
sachsen_2014_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_2014_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_2014_gemeinderatswahlen_data_sub <- sachsen_2014_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_2014_gemeinderatswahlen_data_sub <-
  sachsen_2014_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_2014_gemeinderatswahlen_data_sub$Turnout <- sachsen_2014_gemeinderatswahlen_data_sub$Wähler /
  sachsen_2014_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_2014_gemeinderatswahlen_data_sub <- sachsen_2014_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 2019 Gemeinderatswahlen ----
#### Load election data ----

sachsen_2019_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/sachsen/sachsen_2019.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sachsen_2019_gemeinderatswahlen_data) <- str_replace_all(
  names(sachsen_2019_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sachsen_2019_gemeinderatswahlen_data_sub <- sachsen_2019_gemeinderatswahlen_data

names(sachsen_2019_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
sachsen_2019_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_2019_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_2019_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_2019_gemeinderatswahlen_data_sub[, election_year := "2019"]
sachsen_2019_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_2019_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_2019_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_2019_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_2019_gemeinderatswahlen_data_sub$AGS
sachsen_2019_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_2019_gemeinderatswahlen_data_sub$Gemeindename
sachsen_2019_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_2019_gemeinderatswahlen_data_sub$Wahlberechtigte
sachsen_2019_gemeinderatswahlen_data_sub$Wähler <- sachsen_2019_gemeinderatswahlen_data_sub$Waehler
sachsen_2019_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_2019_gemeinderatswahlen_data_sub$gueltigeStimmen

sachsen_2019_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_2019_gemeinderatswahlen_data_sub$CDU
sachsen_2019_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_2019_gemeinderatswahlen_data_sub$SPD
sachsen_2019_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_2019_gemeinderatswahlen_data_sub$DIELINKE
sachsen_2019_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_2019_gemeinderatswahlen_data_sub$GRUENE
sachsen_2019_gemeinderatswahlen_data_sub$abs_AfD <- sachsen_2019_gemeinderatswahlen_data_sub$AfD
sachsen_2019_gemeinderatswahlen_data_sub$abs_PIRATEN <- sachsen_2019_gemeinderatswahlen_data_sub$PIRATEN
sachsen_2019_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_2019_gemeinderatswahlen_data_sub$FDP
sachsen_2019_gemeinderatswahlen_data_sub$abs_DiePARTEI <- sachsen_2019_gemeinderatswahlen_data_sub$DiePARTEI
sachsen_2019_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- sachsen_2019_gemeinderatswahlen_data_sub$FREIEWAEHLER
sachsen_2019_gemeinderatswahlen_data_sub$abs_BSW <- NA

sachsen_2019_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_2019_gemeinderatswahlen_data_sub$gew_BSW <- NA

sachsen_2019_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_BSW <- NA
sachsen_2019_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_2019_gemeinderatswahlen_data_sub$NPD)
sachsen_2019_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_2019_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sachsen_2019_gemeinderatswahlen_data_sub <- sachsen_2019_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_2019_gemeinderatswahlen_data_sub <-
  sachsen_2019_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_2019_gemeinderatswahlen_data_sub$Turnout <- sachsen_2019_gemeinderatswahlen_data_sub$Wähler /
  sachsen_2019_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_2019_gemeinderatswahlen_data_sub <- sachsen_2019_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

###### Sachsen 2024 Gemeinderatswahlen ----
#### Load election data ----

sachsen_2024_gemeinderatswahlen_data <- as.data.table(read_excel(
  'raw/sachsen/sachsen_2024.xlsx',
  sheet = 'summary'
)) |>
  clean_names()


#### Replace 'x' with NA ----
sachsen_2024_gemeinderatswahlen_data <- sachsen_2024_gemeinderatswahlen_data |>
  mutate(across(where(is.character), ~ na_if(., 'x')))

#### Recoding ----
# Create new dataframe ----
sachsen_2024_gemeinderatswahlen_data_sub <- sachsen_2024_gemeinderatswahlen_data

names(sachsen_2024_gemeinderatswahlen_data_sub)

# Creating non-existing variables ----
sachsen_2024_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sachsen_2024_gemeinderatswahlen_data_sub[, Bundesland := "Sachsen"]
sachsen_2024_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sachsen_2024_gemeinderatswahlen_data_sub[, election_year := "2024"]
sachsen_2024_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sachsen_2024_gemeinderatswahlen_data_sub[, IDIRB := ""]
sachsen_2024_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sachsen_2024_gemeinderatswahlen_data_sub$AGS_8dig <- sachsen_2024_gemeinderatswahlen_data_sub$ags
sachsen_2024_gemeinderatswahlen_data_sub$Gebietsname <- sachsen_2024_gemeinderatswahlen_data_sub$gemeindename
sachsen_2024_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sachsen_2024_gemeinderatswahlen_data_sub$wahlberechtigte
sachsen_2024_gemeinderatswahlen_data_sub$Wähler <- sachsen_2024_gemeinderatswahlen_data_sub$waehler
# Use gueltige_stimmen (total valid votes), NOT gueltige_stimmzettel (ballot papers)
# SN uses Kumulieren & Panaschieren: each voter has 3 votes, so total votes ≈ 3× ballots
sachsen_2024_gemeinderatswahlen_data_sub$GültigeStimmen <- sachsen_2024_gemeinderatswahlen_data_sub$gueltige_stimmen

sachsen_2024_gemeinderatswahlen_data_sub$abs_CDU <- sachsen_2024_gemeinderatswahlen_data_sub$cdu
sachsen_2024_gemeinderatswahlen_data_sub$abs_SPD <- sachsen_2024_gemeinderatswahlen_data_sub$spd
sachsen_2024_gemeinderatswahlen_data_sub$abs_DIELINKE <- sachsen_2024_gemeinderatswahlen_data_sub$die_linke
sachsen_2024_gemeinderatswahlen_data_sub$abs_GRÜNE <- sachsen_2024_gemeinderatswahlen_data_sub$grune
sachsen_2024_gemeinderatswahlen_data_sub$abs_AfD <- sachsen_2024_gemeinderatswahlen_data_sub$af_d
sachsen_2024_gemeinderatswahlen_data_sub$abs_PIRATEN <- sachsen_2024_gemeinderatswahlen_data_sub$piraten
sachsen_2024_gemeinderatswahlen_data_sub$abs_FDP <- sachsen_2024_gemeinderatswahlen_data_sub$fdp
sachsen_2024_gemeinderatswahlen_data_sub$abs_DiePARTEI <- sachsen_2024_gemeinderatswahlen_data_sub$die_partei
sachsen_2024_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA
sachsen_2024_gemeinderatswahlen_data_sub$abs_BSW <- sachsen_2024_gemeinderatswahlen_data_sub$bsw

sachsen_2024_gemeinderatswahlen_data_sub$gew_CDU <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_SPD <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_AfD <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_FDP <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_BSW <- NA


# Seats: Statistisches Landesamt, GR24_Sitze (Stand 01.03.2025, final results).
# "x" = the party had no list in the Gemeinde (-> NA), 0 = list without a seat.
# SZ = seats filled, SITZE = seats to be filled; seats_total takes SZ (see
# code/municipality_elections/council_seats/parse_gerda_extra.py).
sn24_seats_raw <- suppressMessages(read_excel(
  "raw/sachsen/statistik-sachsen_GR24_Sitze_SN_LK_KS_GE.xlsx",
  sheet = "GR24_EE_KS_GE", col_names = FALSE, col_types = "text"
))
sn24_head <- gsub("\\s+", " ", unlist(sn24_seats_raw[2, ], use.names = FALSE))
sn24_cols <- c(
  sitze_CDU = "SZ_ CDU", sitze_SPD = "SZ_ SPD", sitze_DIELINKE = "SZ_DIE LINKE",
  sitze_GRÜNE = "SZ_ GRÜNE", sitze_AfD = "SZ_ AfD", sitze_PIRATEN = "SZ_ PIRATEN",
  sitze_FDP = "SZ_ FDP", sitze_DiePARTEI = "SZ_Die PARTEI", sitze_BSW = "SZ_ BSW",
  sitze_NPD_HEIMAT = "SZ_ HEIMAT", sitze_FREIE_SACHSEN = "SZ_FREIE SACHSEN"
)
stopifnot(all(sapply(sn24_cols, function(h) sum(sn24_head == h, na.rm = TRUE)) == 1))
sn24_rows <- which(grepl("^14\\d{6}$", sn24_seats_raw[[6]]))
sn24_seats <- data.frame(AGS_8dig = sn24_seats_raw[[6]][sn24_rows])
for (k in names(sn24_cols)) {
  v <- sn24_seats_raw[[which(sn24_head == sn24_cols[[k]])]][sn24_rows]
  stopifnot(all(v == "x" | grepl("^\\d+$", v)))
  sn24_seats[[k]] <- as.numeric(ifelse(v == "x", NA, v))
}
sn24_row <- match(sachsen_2024_gemeinderatswahlen_data_sub$AGS_8dig, sn24_seats$AGS_8dig)
stopifnot(
  nrow(sn24_seats) == 418, !anyDuplicated(sn24_seats$AGS_8dig),
  all(sn24_seats$AGS_8dig %in% sachsen_2024_gemeinderatswahlen_data_sub$AGS_8dig),
  !anyNA(sn24_row[nchar(sachsen_2024_gemeinderatswahlen_data_sub$AGS_8dig) == 8])
)
for (k in names(sn24_cols)) sachsen_2024_gemeinderatswahlen_data_sub[[k]] <- sn24_seats[[k]][sn24_row]
sachsen_2024_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
# Die Heimat (ex-NPD) and FREIE SACHSEN (clean_names: heimat, freie_sachsen)
sachsen_2024_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- as.numeric(sachsen_2024_gemeinderatswahlen_data_sub$heimat)
sachsen_2024_gemeinderatswahlen_data_sub$abs_FREIE_SACHSEN <- as.numeric(sachsen_2024_gemeinderatswahlen_data_sub$freie_sachsen)
sachsen_2024_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sachsen_2024_gemeinderatswahlen_data_sub$gew_FREIE_SACHSEN <- NA

# Creating new dataframe with selected vars ----
sachsen_2024_gemeinderatswahlen_data_sub <- sachsen_2024_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_BSW,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_BSW,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_BSW,
  abs_NPD_HEIMAT,
  abs_FREIE_SACHSEN,
  gew_NPD_HEIMAT,
  gew_FREIE_SACHSEN,
  sitze_NPD_HEIMAT,
  sitze_FREIE_SACHSEN
)] |>
  mutate(across(
    c(starts_with('abs_'), starts_with('gew_'), starts_with('sitze_')),
    ~ as.numeric(.)
  ))

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sachsen_2024_gemeinderatswahlen_data_sub <-
  sachsen_2024_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sachsen_2024_gemeinderatswahlen_data_sub$Turnout <- sachsen_2024_gemeinderatswahlen_data_sub$Wähler /
  sachsen_2024_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

# Remove !nchar(AGS)==8 ----
sachsen_2024_gemeinderatswahlen_data_sub <- sachsen_2024_gemeinderatswahlen_data_sub %>%
  filter(nchar(AGS_8dig) == 8)

####### Merge files and save overall output for Sachsen ----
# Merge (fill = TRUE: FREIE SACHSEN exists only in 2024)
sachsen_kommunalwahlen <- rbindlist(list(
  sachsen_1994_gemeinderatswahlen_data_sub,
  sachsen_1999_gemeinderatswahlen_data_sub,
  sachsen_2004_gemeinderatswahlen_data_sub,
  sachsen_2009_gemeinderatswahlen_data_sub,
  sachsen_2014_gemeinderatswahlen_data_sub,
  sachsen_2019_gemeinderatswahlen_data_sub,
  sachsen_2024_gemeinderatswahlen_data_sub
), use.names = TRUE, fill = TRUE)

# Replace - with NA
sachsen_kommunalwahlen[sachsen_kommunalwahlen == "-"] <- NA

# Fix AGS ----
sachsen_kommunalwahlen$AGS_8dig <- stri_pad_right(
  sachsen_kommunalwahlen$AGS_8dig,
  8,
  0
)


# Save
#write_csv(sachsen_kommunalwahlen, here::here("output/sachsen_kommunalwahlen.csv"))

# ----
# ----
######### BREMEN ----
###### Bremen Bürgerschaftswahlen ----
#### Load election data ----

bremen_overall_buergerschaftswahl_data <- as.data.table(read_excel(
  "raw/bremen/bremen_summary.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(bremen_overall_buergerschaftswahl_data) <- str_replace_all(
  names(bremen_overall_buergerschaftswahl_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
bremen_overall_buergerschaftswahl_data_sub <- bremen_overall_buergerschaftswahl_data

# Creating non-existing variables ----
bremen_overall_buergerschaftswahl_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
bremen_overall_buergerschaftswahl_data_sub[, Bundesland := "Bremen"]
bremen_overall_buergerschaftswahl_data_sub[, Gebietsname := ""]
bremen_overall_buergerschaftswahl_data_sub[,
  election_type := "Bürgerschaftswahl"
]
bremen_overall_buergerschaftswahl_data_sub[, IDIRB := ""]
bremen_overall_buergerschaftswahl_data_sub[, IDBA := ""]

# Renaming existing variables ----
bremen_overall_buergerschaftswahl_data_sub$AGS_8dig <- bremen_overall_buergerschaftswahl_data_sub$AGS
bremen_overall_buergerschaftswahl_data_sub$Gebietsname <- bremen_overall_buergerschaftswahl_data_sub$Gebietseinheit
bremen_overall_buergerschaftswahl_data_sub$election_year <- bremen_overall_buergerschaftswahl_data_sub$election_year
bremen_overall_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt <- bremen_overall_buergerschaftswahl_data_sub$Wahlberechtigte
bremen_overall_buergerschaftswahl_data_sub$Wähler <- bremen_overall_buergerschaftswahl_data_sub$Wähler
bremen_overall_buergerschaftswahl_data_sub$GültigeStimmen <- bremen_overall_buergerschaftswahl_data_sub$GültigeStimmen

bremen_overall_buergerschaftswahl_data_sub$abs_CDU <- bremen_overall_buergerschaftswahl_data_sub$CDU
bremen_overall_buergerschaftswahl_data_sub$abs_SPD <- bremen_overall_buergerschaftswahl_data_sub$SPD
bremen_overall_buergerschaftswahl_data_sub$abs_DIELINKE <- bremen_overall_buergerschaftswahl_data_sub$DIELINKE
bremen_overall_buergerschaftswahl_data_sub$abs_GRÜNE <- bremen_overall_buergerschaftswahl_data_sub$GRÜNE
bremen_overall_buergerschaftswahl_data_sub$abs_AfD <- bremen_overall_buergerschaftswahl_data_sub$AfD
bremen_overall_buergerschaftswahl_data_sub$abs_PIRATEN <- bremen_overall_buergerschaftswahl_data_sub$PIRATEN
bremen_overall_buergerschaftswahl_data_sub$abs_FDP <- bremen_overall_buergerschaftswahl_data_sub$FDP
bremen_overall_buergerschaftswahl_data_sub$abs_DiePARTEI <- NA
bremen_overall_buergerschaftswahl_data_sub$abs_FREIEWÄHLER <- NA

bremen_overall_buergerschaftswahl_data_sub$gew_CDU <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_SPD <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_DIELINKE <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_GRÜNE <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_AfD <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_PIRATEN <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_FDP <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_DiePARTEI <- NA
bremen_overall_buergerschaftswahl_data_sub$gew_FREIEWÄHLER <- NA

bremen_overall_buergerschaftswahl_data_sub$sitze_CDU <- bremen_overall_buergerschaftswahl_data_sub$CDU_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_SPD <- bremen_overall_buergerschaftswahl_data_sub$SPD_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_DIELINKE <- bremen_overall_buergerschaftswahl_data_sub$DIELINKE_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_GRÜNE <- bremen_overall_buergerschaftswahl_data_sub$GRÜNE_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_AfD <- bremen_overall_buergerschaftswahl_data_sub$AfD_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_PIRATEN <- NA
bremen_overall_buergerschaftswahl_data_sub$sitze_FDP <- bremen_overall_buergerschaftswahl_data_sub$FDP_sitze
bremen_overall_buergerschaftswahl_data_sub$sitze_DiePARTEI <- NA
bremen_overall_buergerschaftswahl_data_sub$sitze_FREIEWÄHLER <- NA
bremen_overall_buergerschaftswahl_data_sub$abs_NPD_HEIMAT <- as.numeric(bremen_overall_buergerschaftswahl_data_sub$NPD)
bremen_overall_buergerschaftswahl_data_sub$gew_NPD_HEIMAT <- NA
bremen_overall_buergerschaftswahl_data_sub$sitze_NPD_HEIMAT <- NA # the seat columns lump the NPD into Andere_sitze

# Creating new dataframe with selected vars ----
bremen_overall_buergerschaftswahl_data_sub <- bremen_overall_buergerschaftswahl_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

bremen_overall_buergerschaftswahl_data_sub <-
  bremen_overall_buergerschaftswahl_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
bremen_overall_buergerschaftswahl_data_sub$Turnout <- bremen_overall_buergerschaftswahl_data_sub$Wähler /
  bremen_overall_buergerschaftswahl_data_sub$Wahlberechtigteinsgesamt

# Remove Bremen Land ----
bremen_overall_buergerschaftswahl_data_sub <- bremen_overall_buergerschaftswahl_data_sub %>%
  filter(
    !Gebietsname == "Land Bremen"
  )

####### Merge files and save overall output for Bremen ----
# Save
#write_csv(bremen_overall_buergerschaftswahl_data_sub, here::here("output/bremen_buergerschaftswahlen.csv"))

# ----
# ----
######### BRANDENBURG ----
# `freie_wahler` in Brandenburg is the party BVB / FREIE WÄHLER (Brandenburger
# Vereinigte Bürgerbewegungen / Freie Wähler), in any spelling of its name.
# Until October 2026 any list whose short name contained "Freie Wähler", "FW"
# or "Freie WG" was counted, which took in volunteer fire-brigade lists (FFW),
# local Freie Wählergemeinschaften and unrelated acronyms, and missed the
# party's own lists written in capitals. The source's list type cannot separate
# the two (the party's local lists run as Wählergruppen or Listenvereinigungen),
# so the name decides. Local "Freie Wähler X" associations stay in `other`, and
# so do the party's joint lists with another named group (AUB-, FBI /,
# .../GARTENFREUNDE, ... & Bürger für Bürger), as for every joint list.
# Is a Brandenburg list the party BVB / FREIE WÄHLER running on its own?
bb_is_bvb_fw <- function(short, long = NA_character_) {
  ws <- "[[:space:]]*"
  party <- paste0(
    "(\\bBVB\\b", ws, "[/-]?", ws, "(FREIE", ws, "W(Ä|ä)HLER|Freie", ws, "W(ä|Ä)hler|FW\\b))",
    "|(Brandenburg[a-z]*", ws, "[Vv]ereinigte", ws, "Bürgerbew[a-zA-Z.]*", ws, "[/-]?", ws,
    "(Freie|FREIE)", ws, "(Wähler|WÄHLER))"
  )
  # a name that also names another group is a joint list (-> other):
  # text before the party name, or "/", "&", "+" after it
  generic <- "^(Listenvereinigung|Wählergruppe|LV|WG)?[[:space:]:–-]*$"
  one <- function(x) {
    if (is.na(x) || !nzchar(trimws(x))) return(NA)
    m <- regexpr(party, x, perl = TRUE)
    if (m < 0) return(NA)
    pre <- trimws(substr(x, 1, m - 1))
    # the party name may recur (a list union of two party lists, Bernau 2019)
    post <- gsub(party, "", substr(x, m + attr(m, "match.length"), nchar(x)), perl = TRUE)
    !(nzchar(pre) && !grepl(generic, pre, perl = TRUE)) && !grepl("[/&+]", post)
  }
  s <- vapply(short, one, NA)
  l <- vapply(long, one, NA)
  # the short name decides when it names the party; the long name can only
  # reveal a joint list (".../ GARTENFREUNDE") or identify an abbreviated one
  ifelse(!is.na(s), s & !(l %in% FALSE), l %in% TRUE)
}

###### Brandenburg 1993 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_1993_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_1993.xlsx",
  sheet = "Ergebnis"
))

# Transpose
brandenburg_1993_gemeinderatswahlen_data_recoded <- as.data.frame(t(
  brandenburg_1993_gemeinderatswahlen_data
))

# Rename the columns with the first row (AGS)
colnames(
  brandenburg_1993_gemeinderatswahlen_data_recoded
) <- brandenburg_1993_gemeinderatswahlen_data_recoded[1, ]

# Remove the first row, since it's now in the column names
brandenburg_1993_gemeinderatswahlen_data_recoded <- brandenburg_1993_gemeinderatswahlen_data_recoded[
  -c(1:2),
]

# Remove row names
rownames(brandenburg_1993_gemeinderatswahlen_data_recoded) <- NULL


#### Recoding ----
# Fix AGS
brandenburg_1993_gemeinderatswahlen_data_recoded <- brandenburg_1993_gemeinderatswahlen_data_recoded %>%
  mutate(AGS_8dig = paste0("12", str_remove_all(AGS, " ")))

#test <- brandenburg_1993_gemeinderatswahlen_data_recoded[nchar(brandenburg_1993_gemeinderatswahlen_data_recoded$AGS_8dig) !=8,]

# Creating non-existing variables ----
brandenburg_1993_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_1993_gemeinderatswahlen_data_recoded
)
brandenburg_1993_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_1993_gemeinderatswahlen_data_recoded[, election_year := "1993"]
brandenburg_1993_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_1993_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_1993_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_1993_gemeinderatswahlen_data_recoded$Gebietsname <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$Wahlberechtigte
)
brandenburg_1993_gemeinderatswahlen_data_recoded$Wähler <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$Wähler
)
brandenburg_1993_gemeinderatswahlen_data_recoded$GültigeStimmen <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$`gültige Stimmen`
)

brandenburg_1993_gemeinderatswahlen_data_recoded$abs_CDU <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$CDU
)
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_SPD <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$SPD
)
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_DIELINKE <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$PDS
)
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_GRÜNE <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$`GRÜNE/B90`
)
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_AfD <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_PIRATEN <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_FDP <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$`F.D.P.`
)
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- as.numeric(
  brandenburg_1993_gemeinderatswahlen_data_recoded$WG
)

brandenburg_1993_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_CDU <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_SPD <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_AfD <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_FDP <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1993_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- NA

names(brandenburg_1993_gemeinderatswahlen_data_recoded)

# Creating new dataframe with selected vars ----
# Brandenburg an der Havel 1993 ----
# The workbook's column for 12051000 is corrupt in every cell (1,116,600 valid
# votes for 39,588 voters; Greens 53 though they did not stand). It is replaced
# by the official result: LDS Brandenburg, Statistischer Bericht B VII 3-3
# (Kreistage und Stadtverordnetenversammlungen der kreisfreien Städte,
# 05.12.1993, endgültig), Table 2, saved in raw/brandenburg/lds_reports/. The
# voter groups FW-BRB 20,719, Bürgerliste 8,168 and Pro Kirchmöser 2,753 go to
# `other`. The pin on the workbook's figure stops the run if it is corrected.
bb93_r <- which(brandenburg_1993_gemeinderatswahlen_data_recoded$AGS_8dig == "12051000")
stopifnot(
  length(bb93_r) == 1,
  brandenburg_1993_gemeinderatswahlen_data_recoded$GültigeStimmen[bb93_r] == 1116600
)
bb93_official <- c(
  Wahlberechtigteinsgesamt = 71007, Wähler = 39188, GültigeStimmen = 110672,
  abs_SPD = 32055, abs_DIELINKE = 21880, abs_CDU = 15672, abs_FDP = 9425,
  abs_GRÜNE = NA, abs_Wählergruppen = 20719 + 8168 + 2753
)
stopifnot(sum(bb93_official[c("abs_SPD", "abs_DIELINKE", "abs_CDU", "abs_FDP",
                              "abs_Wählergruppen")]) == bb93_official[["GültigeStimmen"]])
for (cc in names(bb93_official)) {
  set(brandenburg_1993_gemeinderatswahlen_data_recoded, bb93_r, cc,
      as.numeric(bb93_official[[cc]]))
}

brandenburg_1993_gemeinderatswahlen_data_recoded <- brandenburg_1993_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_1993_gemeinderatswahlen_data_recoded <-
  brandenburg_1993_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_1993_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_1993_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_1993_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt


###### Brandenburg 1998 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_1998_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_1998.xlsx",
  sheet = "Ergebnis"
))

# Transpose
brandenburg_1998_gemeinderatswahlen_data_recoded <- as.data.frame(t(
  brandenburg_1998_gemeinderatswahlen_data
))

# Rename the columns with the first row (AGS)
colnames(
  brandenburg_1998_gemeinderatswahlen_data_recoded
) <- brandenburg_1998_gemeinderatswahlen_data_recoded[1, ]

# Remove the first row, since it's now in the column names
brandenburg_1998_gemeinderatswahlen_data_recoded <- brandenburg_1998_gemeinderatswahlen_data_recoded[
  -c(1),
]

# Remove row names
rownames(brandenburg_1998_gemeinderatswahlen_data_recoded) <- NULL


#### Recoding ----
# Fix AGS
brandenburg_1998_gemeinderatswahlen_data_recoded <- brandenburg_1998_gemeinderatswahlen_data_recoded %>%
  mutate(AGS_8dig = str_remove_all(AGS, " ")) %>%
  filter(!is.na(AGS_8dig))

# Remove Wahlkreise
brandenburg_1998_gemeinderatswahlen_data_recoded <- brandenburg_1998_gemeinderatswahlen_data_recoded %>%
  filter(
    !AGS_name %in%
      c(
        "Uckermark",
        "Barnim",
        "Prignitz",
        "Ostprignitz-Ruppin",
        "Oberhavel",
        "Havelland",
        "Märkisch-Oderland",
        "Oder-Spree",
        "Teltow-Fläming",
        "Dahme-Spreewald",
        "Elbe-Elster",
        "Oberspreewald-Lausitz",
        "Spree-Neiße",
        "Potsdam-Mittelmark"
      )
  )

# test <- brandenburg_1998_gemeinderatswahlen_data_recoded[nchar(brandenburg_1998_gemeinderatswahlen_data_recoded$AGS_8dig) !=8,]
#
# test <- brandenburg_1998_gemeinderatswahlen_data_recoded %>%
#   filter(grepl("[^0-9]", AGS_8dig))

# Creating non-existing variables ----
brandenburg_1998_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_1998_gemeinderatswahlen_data_recoded
)
brandenburg_1998_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_1998_gemeinderatswahlen_data_recoded[, election_year := "1998"]
brandenburg_1998_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_1998_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_1998_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_1998_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_1998_gemeinderatswahlen_data_recoded$AGS_name
brandenburg_1998_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$Wahlberechtigte
)
brandenburg_1998_gemeinderatswahlen_data_recoded$Wähler <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$Wähler
)
brandenburg_1998_gemeinderatswahlen_data_recoded$GültigeStimmen <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$`gültige Stimmen`
)

brandenburg_1998_gemeinderatswahlen_data_recoded$abs_CDU <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$CDU
)
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_SPD <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$SPD
)
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_DIELINKE <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$PDS
)
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_GRÜNE <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$`GRÜNE/B90`
)
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_AfD <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_PIRATEN <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_FDP <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$`F.D.P.`
)
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- as.numeric(
  brandenburg_1998_gemeinderatswahlen_data_recoded$WG
)

brandenburg_1998_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_CDU <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_SPD <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_AfD <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_FDP <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_1998_gemeinderatswahlen_data_recoded$NPD)
brandenburg_1998_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_1998_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- NA

names(brandenburg_1998_gemeinderatswahlen_data_recoded)

# Creating new dataframe with selected vars ----
# Mittenwalde (Dahme-Spreewald) 1998 ----
# Two typos in the workbook: valid votes 3,353 for 3,853 and Greens 83 for 88,
# so the party shares summed to 1.148. Official figures: LDS Brandenburg,
# Statistischer Bericht B VII 3-98/5, Table 2, p. 63 (SPD 2,540 + CDU 1,225 +
# Greens 88 = 3,853), saved in raw/brandenburg/lds_reports/. Pinned on the typos.
bb98_r <- which(brandenburg_1998_gemeinderatswahlen_data_recoded$AGS_8dig == "12061332")
stopifnot(
  length(bb98_r) == 1,
  brandenburg_1998_gemeinderatswahlen_data_recoded$GültigeStimmen[bb98_r] == 3353,
  brandenburg_1998_gemeinderatswahlen_data_recoded$abs_GRÜNE[bb98_r] == 83
)
set(brandenburg_1998_gemeinderatswahlen_data_recoded, bb98_r, "GültigeStimmen", 3853)
set(brandenburg_1998_gemeinderatswahlen_data_recoded, bb98_r, "abs_GRÜNE", 88)

brandenburg_1998_gemeinderatswahlen_data_recoded <- brandenburg_1998_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_1998_gemeinderatswahlen_data_recoded <-
  brandenburg_1998_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_1998_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_1998_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_1998_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt


###### Brandenburg 2003 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_2003_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_2003.xlsx",
  sheet = "Ergebnis"
))
names(brandenburg_2003_gemeinderatswahlen_data) <- str_replace_all(
  names(brandenburg_2003_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recode to split by party vote ----
brandenburg_2003_gemeinderatswahlen_data_recoded <-
  brandenburg_2003_gemeinderatswahlen_data %>%
  group_by(AGS) %>%
  summarise(
    Wahlberechtigte = mean(Wahlberechtigte),
    Wähler = mean(Wähler),
    gültigeStimmen = mean(gültigeStimmen),
    Gebietsname = unique(Gemeindename)
  )
brandenburg_2003_gemeinderatswahlen_data_recoded <- as.data.frame(
  brandenburg_2003_gemeinderatswahlen_data_recoded
)

# CDU
brandenburg_2003_gemeinderatswahlen_data_CDU <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "CDU"
]
brandenburg_2003_gemeinderatswahlen_data_CDU <- brandenburg_2003_gemeinderatswahlen_data_CDU[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2003_gemeinderatswahlen_data_CDU) == "Stimmen"
] <- "CDU"
names(brandenburg_2003_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2003_gemeinderatswahlen_data_CDU) == "Sitze"
] <- "sitze_CDU"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_CDU,
  by = c('AGS'),
  all.x = TRUE
)

# SPD
brandenburg_2003_gemeinderatswahlen_data_SPD <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "SPD"
]
brandenburg_2003_gemeinderatswahlen_data_SPD <- brandenburg_2003_gemeinderatswahlen_data_SPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2003_gemeinderatswahlen_data_SPD) == "Stimmen"
] <- "SPD"
names(brandenburg_2003_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2003_gemeinderatswahlen_data_SPD) == "Sitze"
] <- "sitze_SPD"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_SPD,
  by = c('AGS'),
  all.x = TRUE
)

# FDP
brandenburg_2003_gemeinderatswahlen_data_FDP <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "FDP"
]
brandenburg_2003_gemeinderatswahlen_data_FDP <- brandenburg_2003_gemeinderatswahlen_data_FDP[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2003_gemeinderatswahlen_data_FDP) == "Stimmen"
] <- "FDP"
names(brandenburg_2003_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2003_gemeinderatswahlen_data_FDP) == "Sitze"
] <- "sitze_FDP"

brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_FDP,
  by = c('AGS'),
  all.x = TRUE
)

# DIELINKE
brandenburg_2003_gemeinderatswahlen_data_DIELINKE <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "PDS"
]
brandenburg_2003_gemeinderatswahlen_data_DIELINKE <- brandenburg_2003_gemeinderatswahlen_data_DIELINKE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2003_gemeinderatswahlen_data_DIELINKE) == "Stimmen"
] <- "DIELINKE"
names(brandenburg_2003_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2003_gemeinderatswahlen_data_DIELINKE) == "Sitze"
] <- "sitze_DIELINKE"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_DIELINKE,
  by = c('AGS'),
  all.x = TRUE
)

# GRUENE
brandenburg_2003_gemeinderatswahlen_data_GRUENE <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "GRÜNE/B 90"
]
brandenburg_2003_gemeinderatswahlen_data_GRUENE <- brandenburg_2003_gemeinderatswahlen_data_GRUENE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2003_gemeinderatswahlen_data_GRUENE) == "Stimmen"
] <- "GRUENE"
names(brandenburg_2003_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2003_gemeinderatswahlen_data_GRUENE) == "Sitze"
] <- "sitze_GRUENE"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_GRUENE,
  by = c('AGS'),
  all.x = TRUE
)

# NPD
brandenburg_2003_gemeinderatswahlen_data_NPD <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger == "NPD"
]
brandenburg_2003_gemeinderatswahlen_data_NPD <- brandenburg_2003_gemeinderatswahlen_data_NPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2003_gemeinderatswahlen_data_NPD) == "Stimmen"
] <- "NPD"
names(brandenburg_2003_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2003_gemeinderatswahlen_data_NPD) == "Sitze"
] <- "sitze_NPD"
stopifnot(!anyDuplicated(brandenburg_2003_gemeinderatswahlen_data_NPD$AGS))
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_NPD,
  by = c('AGS'),
  all.x = TRUE
)

# Wählergruppen
brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger ==
    "Wählergruppen"
]
brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Stimmen"
] <- "WAEHLERGRUPPEN"
names(brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Sitze"
] <- "sitze_WAEHLERGRUPPEN"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_WAEHLERGRUPPEN,
  by = c('AGS'),
  all.x = TRUE
)

# Einzelbewerber
brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2003_gemeinderatswahlen_data[
  brandenburg_2003_gemeinderatswahlen_data$Wahlvorschlagsträger ==
    "Einzelbewerber"
]
brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER) == "Stimmen"
] <- "EINZELBEWERBER"
names(brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER) == "Sitze"
] <- "sitze_EINZELBEWERBER"
brandenburg_2003_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_EINZELBEWERBER,
  by = c('AGS'),
  all.x = TRUE
)

brandenburg_2003_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_2003_gemeinderatswahlen_data_recoded
)

#### Recoding ----
# Creating non-existing variables ----
brandenburg_2003_gemeinderatswahlen_data_recoded[, AGS_8dig := ""] # 8 digits with leading zero
brandenburg_2003_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_2003_gemeinderatswahlen_data_recoded[, election_year := "2003"]
brandenburg_2003_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_2003_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_2003_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_2003_gemeinderatswahlen_data_recoded$AGS_8dig <- brandenburg_2003_gemeinderatswahlen_data_recoded$AGS
brandenburg_2003_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_2003_gemeinderatswahlen_data_recoded$Gebietsname
brandenburg_2003_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- brandenburg_2003_gemeinderatswahlen_data_recoded$Wahlberechtigte
brandenburg_2003_gemeinderatswahlen_data_recoded$Wähler <- brandenburg_2003_gemeinderatswahlen_data_recoded$Wähler
brandenburg_2003_gemeinderatswahlen_data_recoded$GültigeStimmen <- brandenburg_2003_gemeinderatswahlen_data_recoded$gültigeStimmen

brandenburg_2003_gemeinderatswahlen_data_recoded$abs_CDU <- brandenburg_2003_gemeinderatswahlen_data_recoded$CDU
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_SPD <- brandenburg_2003_gemeinderatswahlen_data_recoded$SPD
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_DIELINKE <- brandenburg_2003_gemeinderatswahlen_data_recoded$DIELINKE
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_GRÜNE <- brandenburg_2003_gemeinderatswahlen_data_recoded$GRUENE
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_AfD <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_PIRATEN <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_FDP <- brandenburg_2003_gemeinderatswahlen_data_recoded$FDP
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- brandenburg_2003_gemeinderatswahlen_data_recoded$`EINZELBEWERBER`
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- brandenburg_2003_gemeinderatswahlen_data_recoded$`WAEHLERGRUPPEN`

brandenburg_2003_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_CDU <- brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_CDU
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_SPD <- brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_SPD
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_DIELINKE
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_GRUENE
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_AfD <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_FDP <- brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_FDP
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- brandenburg_2003_gemeinderatswahlen_data_recoded$`sitze_WAEHLERGRUPPEN`
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- brandenburg_2003_gemeinderatswahlen_data_recoded$`sitze_EINZELBEWERBER`
brandenburg_2003_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_2003_gemeinderatswahlen_data_recoded$NPD)
brandenburg_2003_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- as.numeric(brandenburg_2003_gemeinderatswahlen_data_recoded$sitze_NPD)

names(brandenburg_2003_gemeinderatswahlen_data_recoded)

# Creating new dataframe with selected vars ----
brandenburg_2003_gemeinderatswahlen_data_recoded <- brandenburg_2003_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_2003_gemeinderatswahlen_data_recoded <-
  brandenburg_2003_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_2003_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_2003_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_2003_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt


###### Brandenburg 2008 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_2008_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_2008.xlsx",
  sheet = "Ergebnis"
))
names(brandenburg_2008_gemeinderatswahlen_data) <- str_replace_all(
  names(brandenburg_2008_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recode to split by party vote ----
brandenburg_2008_gemeinderatswahlen_data_recoded <-
  brandenburg_2008_gemeinderatswahlen_data %>%
  group_by(AGS) %>%
  summarise(
    Wahlberechtigte = mean(Wahlberechtigte),
    Wähler = mean(Wähler),
    gültigeStimmen = mean(gültigeStimmen),
    Gebietsname = unique(Gemeindename)
  )
brandenburg_2008_gemeinderatswahlen_data_recoded <- as.data.frame(
  brandenburg_2008_gemeinderatswahlen_data_recoded
)

# CDU
brandenburg_2008_gemeinderatswahlen_data_CDU <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "CDU"
]
brandenburg_2008_gemeinderatswahlen_data_CDU <- brandenburg_2008_gemeinderatswahlen_data_CDU[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2008_gemeinderatswahlen_data_CDU) == "Stimmen"
] <- "CDU"
names(brandenburg_2008_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2008_gemeinderatswahlen_data_CDU) == "Sitze"
] <- "sitze_CDU"
brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_CDU,
  by = c('AGS'),
  all.x = TRUE
)

# SPD
brandenburg_2008_gemeinderatswahlen_data_SPD <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "SPD"
]
brandenburg_2008_gemeinderatswahlen_data_SPD <- brandenburg_2008_gemeinderatswahlen_data_SPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2008_gemeinderatswahlen_data_SPD) == "Stimmen"
] <- "SPD"
names(brandenburg_2008_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2008_gemeinderatswahlen_data_SPD) == "Sitze"
] <- "sitze_SPD"
brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_SPD,
  by = c('AGS'),
  all.x = TRUE
)

# FDP
brandenburg_2008_gemeinderatswahlen_data_FDP <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "FDP"
]
brandenburg_2008_gemeinderatswahlen_data_FDP <- brandenburg_2008_gemeinderatswahlen_data_FDP[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2008_gemeinderatswahlen_data_FDP) == "Stimmen"
] <- "FDP"
names(brandenburg_2008_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2008_gemeinderatswahlen_data_FDP) == "Sitze"
] <- "sitze_FDP"

brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_FDP,
  by = c('AGS'),
  all.x = TRUE
)

# DIELINKE
brandenburg_2008_gemeinderatswahlen_data_DIELINKE <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "DIE LINKE"
]
brandenburg_2008_gemeinderatswahlen_data_DIELINKE <- brandenburg_2008_gemeinderatswahlen_data_DIELINKE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2008_gemeinderatswahlen_data_DIELINKE) == "Stimmen"
] <- "DIELINKE"
names(brandenburg_2008_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2008_gemeinderatswahlen_data_DIELINKE) == "Sitze"
] <- "sitze_DIELINKE"
brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_DIELINKE,
  by = c('AGS'),
  all.x = TRUE
)

# GRUENE
brandenburg_2008_gemeinderatswahlen_data_GRUENE <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "GRÜNE/B 90"
]
brandenburg_2008_gemeinderatswahlen_data_GRUENE <- brandenburg_2008_gemeinderatswahlen_data_GRUENE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2008_gemeinderatswahlen_data_GRUENE) == "Stimmen"
] <- "GRUENE"
names(brandenburg_2008_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2008_gemeinderatswahlen_data_GRUENE) == "Sitze"
] <- "sitze_GRUENE"
brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_GRUENE,
  by = c('AGS'),
  all.x = TRUE
)

# FW
brandenburg_2008_gemeinderatswahlen_data_FW <- dplyr::filter(
  brandenburg_2008_gemeinderatswahlen_data,
  bb_is_bvb_fw(Wahlvorschlagsträger) # 2008 has no long names
)
brandenburg_2008_gemeinderatswahlen_data_FW <- brandenburg_2008_gemeinderatswahlen_data_FW[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_FW)[
  names(brandenburg_2008_gemeinderatswahlen_data_FW) == "Stimmen"
] <- "FREIEWÄHLER"
names(brandenburg_2008_gemeinderatswahlen_data_FW)[
  names(brandenburg_2008_gemeinderatswahlen_data_FW) == "Sitze"
] <- "sitze_FREIEWÄHLER"

brandenburg_2008_gemeinderatswahlen_data_FW <- brandenburg_2008_gemeinderatswahlen_data_FW %>%
  group_by(AGS) %>%
  mutate(
    FREIEWÄHLER = sum(FREIEWÄHLER, na.rm = T),
    sitze_FREIEWÄHLER = sum(sitze_FREIEWÄHLER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_FW,
  by = c('AGS'),
  all.x = TRUE
)

# NPD
brandenburg_2008_gemeinderatswahlen_data_NPD <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$Wahlvorschlagsträger == "NPD"
]
brandenburg_2008_gemeinderatswahlen_data_NPD <- brandenburg_2008_gemeinderatswahlen_data_NPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2008_gemeinderatswahlen_data_NPD) == "Stimmen"
] <- "NPD"
names(brandenburg_2008_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2008_gemeinderatswahlen_data_NPD) == "Sitze"
] <- "sitze_NPD"
stopifnot(!anyDuplicated(brandenburg_2008_gemeinderatswahlen_data_NPD$AGS))
brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_NPD,
  by = c('AGS'),
  all.x = TRUE
)

# Wählergruppen

brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$`ArtdesWahl-vorschlags-trägers` ==
    "WG"
]
brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Stimmen"
] <- "WAEHLERGRUPPEN"
names(brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Sitze"
] <- "sitze_WAEHLERGRUPPEN"

brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN %>%
  group_by(AGS) %>%
  mutate(
    WAEHLERGRUPPEN = sum(WAEHLERGRUPPEN, na.rm = T),
    sitze_WAEHLERGRUPPEN = sum(sitze_WAEHLERGRUPPEN, na.rm = T)
  ) %>%
  distinct()

brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_WAEHLERGRUPPEN,
  by = c('AGS'),
  all.x = TRUE
)

# Einzelbewerber
brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2008_gemeinderatswahlen_data[
  brandenburg_2008_gemeinderatswahlen_data$`ArtdesWahl-vorschlags-trägers` ==
    "EB"
]
brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER) == "Stimmen"
] <- "EINZELBEWERBER"
names(brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER) == "Sitze"
] <- "sitze_EINZELBEWERBER"

brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER %>%
  group_by(AGS) %>%
  mutate(
    EINZELBEWERBER = sum(EINZELBEWERBER, na.rm = T),
    sitze_EINZELBEWERBER = sum(sitze_EINZELBEWERBER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2008_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_EINZELBEWERBER,
  by = c('AGS'),
  all.x = TRUE
)

brandenburg_2008_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_2008_gemeinderatswahlen_data_recoded
)

#### Recoding ----
# Creating non-existing variables ----
brandenburg_2008_gemeinderatswahlen_data_recoded[, AGS_8dig := ""] # 8 digits with leading zero
brandenburg_2008_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_2008_gemeinderatswahlen_data_recoded[, election_year := "2008"]
brandenburg_2008_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_2008_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_2008_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_2008_gemeinderatswahlen_data_recoded$AGS_8dig <- brandenburg_2008_gemeinderatswahlen_data_recoded$AGS
brandenburg_2008_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_2008_gemeinderatswahlen_data_recoded$Gebietsname
brandenburg_2008_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- brandenburg_2008_gemeinderatswahlen_data_recoded$Wahlberechtigte
brandenburg_2008_gemeinderatswahlen_data_recoded$Wähler <- brandenburg_2008_gemeinderatswahlen_data_recoded$Wähler
brandenburg_2008_gemeinderatswahlen_data_recoded$GültigeStimmen <- brandenburg_2008_gemeinderatswahlen_data_recoded$gültigeStimmen

brandenburg_2008_gemeinderatswahlen_data_recoded$abs_CDU <- brandenburg_2008_gemeinderatswahlen_data_recoded$CDU
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_SPD <- brandenburg_2008_gemeinderatswahlen_data_recoded$SPD
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_DIELINKE <- brandenburg_2008_gemeinderatswahlen_data_recoded$DIELINKE
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_GRÜNE <- brandenburg_2008_gemeinderatswahlen_data_recoded$GRUENE
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_AfD <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_PIRATEN <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_FDP <- brandenburg_2008_gemeinderatswahlen_data_recoded$FDP
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- brandenburg_2008_gemeinderatswahlen_data_recoded$FREIEWÄHLER
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- brandenburg_2008_gemeinderatswahlen_data_recoded$`EINZELBEWERBER`
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- brandenburg_2008_gemeinderatswahlen_data_recoded$`WAEHLERGRUPPEN`

brandenburg_2008_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_CDU <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_CDU
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_SPD <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_SPD
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_DIELINKE
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_GRUENE
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_AfD <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_FDP <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_FDP
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- brandenburg_2008_gemeinderatswahlen_data_recoded$`sitze_EINZELBEWERBER`
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- brandenburg_2008_gemeinderatswahlen_data_recoded$`sitze_WAEHLERGRUPPEN`
brandenburg_2008_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_2008_gemeinderatswahlen_data_recoded$NPD)
brandenburg_2008_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- as.numeric(brandenburg_2008_gemeinderatswahlen_data_recoded$sitze_NPD)

names(brandenburg_2008_gemeinderatswahlen_data_recoded)

# Creating new dataframe with selected vars ----
brandenburg_2008_gemeinderatswahlen_data_recoded <- brandenburg_2008_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_2008_gemeinderatswahlen_data_recoded <-
  brandenburg_2008_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_2008_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_2008_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_2008_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt


###### Brandenburg 2014 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_2014_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_2014.xlsx",
  sheet = "Ergebnis"
))
names(brandenburg_2014_gemeinderatswahlen_data) <- str_replace_all(
  names(brandenburg_2014_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recode to split by party vote ----
brandenburg_2014_gemeinderatswahlen_data_recoded <-
  brandenburg_2014_gemeinderatswahlen_data %>%
  group_by(AGS) %>%
  summarise(
    Wahlberechtigte = mean(Wahlberechtigte),
    Wähler = mean(Wähler),
    gültigeStimmen = mean(GültigeStimmen),
    Gebietsname = unique(Gemeindename)
  )
brandenburg_2014_gemeinderatswahlen_data_recoded <- as.data.frame(
  brandenburg_2014_gemeinderatswahlen_data_recoded
)

# CDU
brandenburg_2014_gemeinderatswahlen_data_CDU <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz == "CDU"
]
brandenburg_2014_gemeinderatswahlen_data_CDU <- brandenburg_2014_gemeinderatswahlen_data_CDU[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2014_gemeinderatswahlen_data_CDU) == "Stimmen"
] <- "CDU"
names(brandenburg_2014_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2014_gemeinderatswahlen_data_CDU) == "Sitze"
] <- "sitze_CDU"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_CDU,
  by = c('AGS'),
  all.x = TRUE
)

# SPD
brandenburg_2014_gemeinderatswahlen_data_SPD <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz == "SPD"
]
brandenburg_2014_gemeinderatswahlen_data_SPD <- brandenburg_2014_gemeinderatswahlen_data_SPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2014_gemeinderatswahlen_data_SPD) == "Stimmen"
] <- "SPD"
names(brandenburg_2014_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2014_gemeinderatswahlen_data_SPD) == "Sitze"
] <- "sitze_SPD"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_SPD,
  by = c('AGS'),
  all.x = TRUE
)

# FDP
brandenburg_2014_gemeinderatswahlen_data_FDP <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz == "FDP"
]
brandenburg_2014_gemeinderatswahlen_data_FDP <- brandenburg_2014_gemeinderatswahlen_data_FDP[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2014_gemeinderatswahlen_data_FDP) == "Stimmen"
] <- "FDP"
names(brandenburg_2014_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2014_gemeinderatswahlen_data_FDP) == "Sitze"
] <- "sitze_FDP"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_FDP,
  by = c('AGS'),
  all.x = TRUE
)

# DiePARTEI
brandenburg_2014_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz ==
    "Die PARTEI"
]
brandenburg_2014_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2014_gemeinderatswahlen_data_DiePARTEI[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2014_gemeinderatswahlen_data_DiePARTEI) == "Stimmen"
] <- "DiePARTEI"
names(brandenburg_2014_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2014_gemeinderatswahlen_data_DiePARTEI) == "Sitze"
] <- "sitze_DiePARTEI"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_DiePARTEI,
  by = c('AGS'),
  all.x = TRUE
)

# DIELINKE
brandenburg_2014_gemeinderatswahlen_data_DIELINKE <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz ==
    "DIE LINKE"
]
brandenburg_2014_gemeinderatswahlen_data_DIELINKE <- brandenburg_2014_gemeinderatswahlen_data_DIELINKE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2014_gemeinderatswahlen_data_DIELINKE) == "Stimmen"
] <- "DIELINKE"
names(brandenburg_2014_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2014_gemeinderatswahlen_data_DIELINKE) == "Sitze"
] <- "sitze_DIELINKE"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_DIELINKE,
  by = c('AGS'),
  all.x = TRUE
)

# AfD
brandenburg_2014_gemeinderatswahlen_data_AfD <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz == "AfD"
]
brandenburg_2014_gemeinderatswahlen_data_AfD <- brandenburg_2014_gemeinderatswahlen_data_AfD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2014_gemeinderatswahlen_data_AfD) == "Stimmen"
] <- "AfD"
names(brandenburg_2014_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2014_gemeinderatswahlen_data_AfD) == "Sitze"
] <- "sitze_AfD"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_AfD,
  by = c('AGS'),
  all.x = TRUE
)

# PIRATEN
brandenburg_2014_gemeinderatswahlen_data_PIRATEN <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz ==
    "PIRATEN"
]
brandenburg_2014_gemeinderatswahlen_data_PIRATEN <- brandenburg_2014_gemeinderatswahlen_data_PIRATEN[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2014_gemeinderatswahlen_data_PIRATEN) == "Stimmen"
] <- "PIRATEN"
names(brandenburg_2014_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2014_gemeinderatswahlen_data_PIRATEN) == "Sitze"
] <- "sitze_PIRATEN"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_PIRATEN,
  by = c('AGS'),
  all.x = TRUE
)

# GRUENE
# The 2014 file writes the party as "GRÜNE/B 90" (as in 2008). The old pattern
# 'GRÜNEN' matched nothing, so the Greens were NA in every 2014 Gemeinde until
# October 2026. Exact label, like CDU/SPD/LINKE: joint lists such as Frankfurt
# (Oder)'s "GRÜNE/B 90&BI Stadtentw." and the association list "GRÜNE LIGA" stay
# in `other`.
brandenburg_2014_gemeinderatswahlen_data_GRUENE <- dplyr::filter(
  brandenburg_2014_gemeinderatswahlen_data,
  Wahlvorschlagsträger_Kurz == "GRÜNE/B 90"
)
stopifnot(
  nrow(brandenburg_2014_gemeinderatswahlen_data_GRUENE) > 0,
  !anyDuplicated(brandenburg_2014_gemeinderatswahlen_data_GRUENE$AGS)
)
brandenburg_2014_gemeinderatswahlen_data_GRUENE <- brandenburg_2014_gemeinderatswahlen_data_GRUENE[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2014_gemeinderatswahlen_data_GRUENE) == "Stimmen"
] <- "GRUENE"
names(brandenburg_2014_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2014_gemeinderatswahlen_data_GRUENE) == "Sitze"
] <- "sitze_GRUENE"
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_GRUENE,
  by = c('AGS'),
  all.x = TRUE
)

# FW
brandenburg_2014_gemeinderatswahlen_data_FW <- dplyr::filter(
  brandenburg_2014_gemeinderatswahlen_data,
  bb_is_bvb_fw(
    Wahlvorschlagsträger_Kurz,
    .data[[grep("Lang$", names(brandenburg_2014_gemeinderatswahlen_data), value = TRUE)]]
  )
)
brandenburg_2014_gemeinderatswahlen_data_FW <- brandenburg_2014_gemeinderatswahlen_data_FW[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_FW)[
  names(brandenburg_2014_gemeinderatswahlen_data_FW) == "Stimmen"
] <- "FREIEWÄHLER"
names(brandenburg_2014_gemeinderatswahlen_data_FW)[
  names(brandenburg_2014_gemeinderatswahlen_data_FW) == "Sitze"
] <- "sitze_FREIEWÄHLER"

brandenburg_2014_gemeinderatswahlen_data_FW <- brandenburg_2014_gemeinderatswahlen_data_FW %>%
  group_by(AGS) %>%
  mutate(
    FREIEWÄHLER = sum(FREIEWÄHLER, na.rm = T),
    sitze_FREIEWÄHLER = sum(sitze_FREIEWÄHLER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_FW,
  by = c('AGS'),
  all.x = TRUE
)

# NPD
brandenburg_2014_gemeinderatswahlen_data_NPD <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$Wahlvorschlagsträger_Kurz == "NPD"
]
brandenburg_2014_gemeinderatswahlen_data_NPD <- brandenburg_2014_gemeinderatswahlen_data_NPD[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2014_gemeinderatswahlen_data_NPD) == "Stimmen"
] <- "NPD"
names(brandenburg_2014_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2014_gemeinderatswahlen_data_NPD) == "Sitze"
] <- "sitze_NPD"
stopifnot(!anyDuplicated(brandenburg_2014_gemeinderatswahlen_data_NPD$AGS))
brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_NPD,
  by = c('AGS'),
  all.x = TRUE
)

# Wählergruppen
brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$`ArtdesWahlvorschlags-trägers` ==
    "WG"
]
brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Stimmen"
] <- "WAEHLERGRUPPEN"
names(brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Sitze"
] <- "sitze_WAEHLERGRUPPEN"

brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN %>%
  group_by(AGS) %>%
  mutate(
    WAEHLERGRUPPEN = sum(WAEHLERGRUPPEN, na.rm = T),
    sitze_WAEHLERGRUPPEN = sum(sitze_WAEHLERGRUPPEN, na.rm = T)
  ) %>%
  distinct()

brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_WAEHLERGRUPPEN,
  by = c('AGS'),
  all.x = TRUE
)

# Einzelbewerber
brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2014_gemeinderatswahlen_data[
  brandenburg_2014_gemeinderatswahlen_data$`ArtdesWahlvorschlags-trägers` ==
    "EB"
]
brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER[, c(
  'AGS',
  'Stimmen',
  'Sitze'
)]
names(brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER) == "Stimmen"
] <- "EINZELBEWERBER"
names(brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER) == "Sitze"
] <- "sitze_EINZELBEWERBER"

brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER %>%
  group_by(AGS) %>%
  mutate(
    EINZELBEWERBER = sum(EINZELBEWERBER, na.rm = T),
    sitze_EINZELBEWERBER = sum(sitze_EINZELBEWERBER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2014_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_EINZELBEWERBER,
  by = c('AGS'),
  all.x = TRUE
)

brandenburg_2014_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_2014_gemeinderatswahlen_data_recoded
)

#### Recoding ----
# Creating non-existing variables ----
brandenburg_2014_gemeinderatswahlen_data_recoded[, AGS_8dig := ""] # 8 digits with leading zero
brandenburg_2014_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_2014_gemeinderatswahlen_data_recoded[, election_year := "2014"]
brandenburg_2014_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_2014_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_2014_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_2014_gemeinderatswahlen_data_recoded$AGS_8dig <- brandenburg_2014_gemeinderatswahlen_data_recoded$AGS
brandenburg_2014_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_2014_gemeinderatswahlen_data_recoded$Gebietsname
brandenburg_2014_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- brandenburg_2014_gemeinderatswahlen_data_recoded$Wahlberechtigte
brandenburg_2014_gemeinderatswahlen_data_recoded$Wähler <- brandenburg_2014_gemeinderatswahlen_data_recoded$Wähler
brandenburg_2014_gemeinderatswahlen_data_recoded$GültigeStimmen <- brandenburg_2014_gemeinderatswahlen_data_recoded$gültigeStimmen

brandenburg_2014_gemeinderatswahlen_data_recoded$abs_CDU <- brandenburg_2014_gemeinderatswahlen_data_recoded$CDU
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_SPD <- brandenburg_2014_gemeinderatswahlen_data_recoded$SPD
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_DIELINKE <- brandenburg_2014_gemeinderatswahlen_data_recoded$DIELINKE
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_GRÜNE <- brandenburg_2014_gemeinderatswahlen_data_recoded$GRUENE
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_AfD <- brandenburg_2014_gemeinderatswahlen_data_recoded$AfD
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_PIRATEN <- brandenburg_2014_gemeinderatswahlen_data_recoded$PIRATEN
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_FDP <- brandenburg_2014_gemeinderatswahlen_data_recoded$FDP
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- brandenburg_2014_gemeinderatswahlen_data_recoded$DiePARTEI
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- brandenburg_2014_gemeinderatswahlen_data_recoded$FREIEWÄHLER
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- brandenburg_2014_gemeinderatswahlen_data_recoded$`EINZELBEWERBER`
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- brandenburg_2014_gemeinderatswahlen_data_recoded$`WAEHLERGRUPPEN`

brandenburg_2014_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_CDU <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_CDU
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_SPD <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_SPD
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_DIELINKE
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_GRUENE
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_AfD <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_AfD
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_PIRATEN
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_FDP <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_FDP
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_DiePARTEI
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- brandenburg_2014_gemeinderatswahlen_data_recoded$`sitze_WAEHLERGRUPPEN`
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- brandenburg_2014_gemeinderatswahlen_data_recoded$`sitze_EINZELBEWERBER`
brandenburg_2014_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_2014_gemeinderatswahlen_data_recoded$NPD)
brandenburg_2014_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- as.numeric(brandenburg_2014_gemeinderatswahlen_data_recoded$sitze_NPD)


# Creating new dataframe with selected vars ----
brandenburg_2014_gemeinderatswahlen_data_recoded <- brandenburg_2014_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_2014_gemeinderatswahlen_data_recoded <-
  brandenburg_2014_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_2014_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_2014_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_2014_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt

###### Brandenburg 2019 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_2019_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/brandenburg/brandenburg_2019.xlsx",
  sheet = "BB_GVW2019"
))
names(brandenburg_2019_gemeinderatswahlen_data) <- str_replace_all(
  names(brandenburg_2019_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recode to split by party vote ----
brandenburg_2019_gemeinderatswahlen_data_recoded <-
  brandenburg_2019_gemeinderatswahlen_data %>%
  group_by(AGS) %>%
  summarise(Gebietsname = unique(Gemeindename))
brandenburg_2019_gemeinderatswahlen_data_recoded <- as.data.frame(
  brandenburg_2019_gemeinderatswahlen_data_recoded
)

# Wahlberechtigte
brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "Wahlberechtigt"
]
brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte <- brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte)[
  names(brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte) == "Anzahl"
] <- "Wahlberechtigte"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_Wahlberechtigte,
  by = c('AGS'),
  all.x = TRUE
)

# Wähler
brandenburg_2019_gemeinderatswahlen_data_Wähler <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "Wähler"
]
brandenburg_2019_gemeinderatswahlen_data_Wähler <- brandenburg_2019_gemeinderatswahlen_data_Wähler[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2019_gemeinderatswahlen_data_Wähler)[
  names(brandenburg_2019_gemeinderatswahlen_data_Wähler) == "Anzahl"
] <- "Wähler"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_Wähler,
  by = c('AGS'),
  all.x = TRUE
)

# gültigeStimmen
brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "Gueltig"
]
brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen <- brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen)[
  names(brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen) == "Anzahl"
] <- "gültigeStimmen"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_gültigeStimmen,
  by = c('AGS'),
  all.x = TRUE
)

# CDU
brandenburg_2019_gemeinderatswahlen_data_CDU <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "CDU"
]
brandenburg_2019_gemeinderatswahlen_data_CDU <- brandenburg_2019_gemeinderatswahlen_data_CDU[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2019_gemeinderatswahlen_data_CDU) == "Anzahl"
] <- "CDU"
names(brandenburg_2019_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2019_gemeinderatswahlen_data_CDU) == "Sitze"
] <- "sitze_CDU"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_CDU,
  by = c('AGS'),
  all.x = TRUE
)

# SPD
brandenburg_2019_gemeinderatswahlen_data_SPD <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "SPD"
]
brandenburg_2019_gemeinderatswahlen_data_SPD <- brandenburg_2019_gemeinderatswahlen_data_SPD[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2019_gemeinderatswahlen_data_SPD) == "Anzahl"
] <- "SPD"
names(brandenburg_2019_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2019_gemeinderatswahlen_data_SPD) == "Sitze"
] <- "sitze_SPD"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_SPD,
  by = c('AGS'),
  all.x = TRUE
)

# FDP
brandenburg_2019_gemeinderatswahlen_data_FDP <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "FDP"
]
brandenburg_2019_gemeinderatswahlen_data_FDP <- brandenburg_2019_gemeinderatswahlen_data_FDP[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2019_gemeinderatswahlen_data_FDP) == "Anzahl"
] <- "FDP"
names(brandenburg_2019_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2019_gemeinderatswahlen_data_FDP) == "Sitze"
] <- "sitze_FDP"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_FDP,
  by = c('AGS'),
  all.x = TRUE
)

# DiePARTEI
brandenburg_2019_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "Die PARTEI"
]
brandenburg_2019_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2019_gemeinderatswahlen_data_DiePARTEI[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2019_gemeinderatswahlen_data_DiePARTEI) == "Anzahl"
] <- "DiePARTEI"
names(brandenburg_2019_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2019_gemeinderatswahlen_data_DiePARTEI) == "Sitze"
] <- "sitze_DiePARTEI"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_DiePARTEI,
  by = c('AGS'),
  all.x = TRUE
)

# DIELINKE
brandenburg_2019_gemeinderatswahlen_data_DIELINKE <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "DIE LINKE"
]
brandenburg_2019_gemeinderatswahlen_data_DIELINKE <- brandenburg_2019_gemeinderatswahlen_data_DIELINKE[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2019_gemeinderatswahlen_data_DIELINKE) == "Anzahl"
] <- "DIELINKE"
names(brandenburg_2019_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2019_gemeinderatswahlen_data_DIELINKE) == "Sitze"
] <- "sitze_DIELINKE"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_DIELINKE,
  by = c('AGS'),
  all.x = TRUE
)

# AfD
brandenburg_2019_gemeinderatswahlen_data_AfD <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "AfD"
]
brandenburg_2019_gemeinderatswahlen_data_AfD <- brandenburg_2019_gemeinderatswahlen_data_AfD[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2019_gemeinderatswahlen_data_AfD) == "Anzahl"
] <- "AfD"
names(brandenburg_2019_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2019_gemeinderatswahlen_data_AfD) == "Sitze"
] <- "sitze_AfD"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_AfD,
  by = c('AGS'),
  all.x = TRUE
)

# PIRATEN
brandenburg_2019_gemeinderatswahlen_data_PIRATEN <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "PIRATEN"
]
brandenburg_2019_gemeinderatswahlen_data_PIRATEN <- brandenburg_2019_gemeinderatswahlen_data_PIRATEN[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2019_gemeinderatswahlen_data_PIRATEN) == "Anzahl"
] <- "PIRATEN"
names(brandenburg_2019_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2019_gemeinderatswahlen_data_PIRATEN) == "Sitze"
] <- "sitze_PIRATEN"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_PIRATEN,
  by = c('AGS'),
  all.x = TRUE
)

# GRUENE
brandenburg_2019_gemeinderatswahlen_data_GRUENE <- dplyr::filter(
  brandenburg_2019_gemeinderatswahlen_data,
  grepl('GRÜNE', Merkmal_Kurzname)
)
brandenburg_2019_gemeinderatswahlen_data_GRUENE <- brandenburg_2019_gemeinderatswahlen_data_GRUENE[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2019_gemeinderatswahlen_data_GRUENE) == "Anzahl"
] <- "GRUENE"
names(brandenburg_2019_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2019_gemeinderatswahlen_data_GRUENE) == "Sitze"
] <- "sitze_GRUENE"
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_GRUENE,
  by = c('AGS'),
  all.x = TRUE
)

# FW
brandenburg_2019_gemeinderatswahlen_data_FW <- dplyr::filter(
  brandenburg_2019_gemeinderatswahlen_data,
  # the long-name header carries line breaks between "Merkmal" and "Langname"
  bb_is_bvb_fw(
    Merkmal_Kurzname,
    .data[[grep("Langname$", names(brandenburg_2019_gemeinderatswahlen_data), value = TRUE)]]
  )
)
brandenburg_2019_gemeinderatswahlen_data_FW <- brandenburg_2019_gemeinderatswahlen_data_FW[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_FW)[
  names(brandenburg_2019_gemeinderatswahlen_data_FW) == "Anzahl"
] <- "FREIEWÄHLER"
names(brandenburg_2019_gemeinderatswahlen_data_FW)[
  names(brandenburg_2019_gemeinderatswahlen_data_FW) == "Sitze"
] <- "sitze_FREIEWÄHLER"

brandenburg_2019_gemeinderatswahlen_data_FW <- brandenburg_2019_gemeinderatswahlen_data_FW %>%
  group_by(AGS) %>%
  mutate(
    FREIEWÄHLER = sum(FREIEWÄHLER, na.rm = T),
    sitze_FREIEWÄHLER = sum(sitze_FREIEWÄHLER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_FW,
  by = c('AGS'),
  all.x = TRUE
)

# NPD
brandenburg_2019_gemeinderatswahlen_data_NPD <- brandenburg_2019_gemeinderatswahlen_data[
  brandenburg_2019_gemeinderatswahlen_data$Merkmal_Kurzname == "NPD"
]
brandenburg_2019_gemeinderatswahlen_data_NPD <- brandenburg_2019_gemeinderatswahlen_data_NPD[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2019_gemeinderatswahlen_data_NPD) == "Anzahl"
] <- "NPD"
names(brandenburg_2019_gemeinderatswahlen_data_NPD)[
  names(brandenburg_2019_gemeinderatswahlen_data_NPD) == "Sitze"
] <- "sitze_NPD"
stopifnot(!anyDuplicated(brandenburg_2019_gemeinderatswahlen_data_NPD$AGS))
brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_NPD,
  by = c('AGS'),
  all.x = TRUE
)

# Wählergruppen
brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN <- dplyr::filter(
  brandenburg_2019_gemeinderatswahlen_data,
  grepl('WG', `ArtdesWahl-vorschlags`)
)
brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Anzahl"
] <- "WAEHLERGRUPPEN"
names(brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Sitze"
] <- "sitze_WAEHLERGRUPPEN"

brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN %>%
  group_by(AGS) %>%
  mutate(
    WAEHLERGRUPPEN = sum(WAEHLERGRUPPEN, na.rm = T),
    sitze_WAEHLERGRUPPEN = sum(sitze_WAEHLERGRUPPEN, na.rm = T)
  ) %>%
  distinct()

brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_WAEHLERGRUPPEN,
  by = c('AGS'),
  all.x = TRUE
)

# Einzelbewerber
brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER <- dplyr::filter(
  brandenburg_2019_gemeinderatswahlen_data,
  grepl('EB', `ArtdesWahl-vorschlags`)
)
brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER) == "Anzahl"
] <- "EINZELBEWERBER"
names(brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER) == "Sitze"
] <- "sitze_EINZELBEWERBER"

brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER %>%
  group_by(AGS) %>%
  mutate(
    EINZELBEWERBER = sum(EINZELBEWERBER, na.rm = T),
    sitze_EINZELBEWERBER = sum(sitze_EINZELBEWERBER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2019_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_EINZELBEWERBER,
  by = c('AGS'),
  all.x = TRUE
)

brandenburg_2019_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_2019_gemeinderatswahlen_data_recoded
)

#### Recoding ----
# Creating non-existing variables ----
brandenburg_2019_gemeinderatswahlen_data_recoded[, AGS_8dig := ""] # 8 digits with leading zero
brandenburg_2019_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_2019_gemeinderatswahlen_data_recoded[, election_year := "2019"]
brandenburg_2019_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_2019_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_2019_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_2019_gemeinderatswahlen_data_recoded$AGS_8dig <- brandenburg_2019_gemeinderatswahlen_data_recoded$AGS
brandenburg_2019_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_2019_gemeinderatswahlen_data_recoded$Gebietsname
brandenburg_2019_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- brandenburg_2019_gemeinderatswahlen_data_recoded$Wahlberechtigte
brandenburg_2019_gemeinderatswahlen_data_recoded$Wähler <- brandenburg_2019_gemeinderatswahlen_data_recoded$Wähler
brandenburg_2019_gemeinderatswahlen_data_recoded$GültigeStimmen <- brandenburg_2019_gemeinderatswahlen_data_recoded$gültigeStimmen

brandenburg_2019_gemeinderatswahlen_data_recoded$abs_CDU <- brandenburg_2019_gemeinderatswahlen_data_recoded$CDU
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_SPD <- brandenburg_2019_gemeinderatswahlen_data_recoded$SPD
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_DIELINKE <- brandenburg_2019_gemeinderatswahlen_data_recoded$DIELINKE
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_GRÜNE <- brandenburg_2019_gemeinderatswahlen_data_recoded$GRUENE
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_AfD <- brandenburg_2019_gemeinderatswahlen_data_recoded$AfD
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_PIRATEN <- brandenburg_2019_gemeinderatswahlen_data_recoded$PIRATEN
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_FDP <- brandenburg_2019_gemeinderatswahlen_data_recoded$FDP
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- brandenburg_2019_gemeinderatswahlen_data_recoded$DiePARTEI
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- brandenburg_2019_gemeinderatswahlen_data_recoded$FREIEWÄHLER
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- brandenburg_2019_gemeinderatswahlen_data_recoded$`EINZELBEWERBER`
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- brandenburg_2019_gemeinderatswahlen_data_recoded$`WAEHLERGRUPPEN`

brandenburg_2019_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_CDU <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_CDU
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_SPD <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_SPD
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_DIELINKE
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_GRUENE
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_AfD <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_AfD
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_PIRATEN
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_FDP <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_FDP
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_DiePARTEI
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- brandenburg_2019_gemeinderatswahlen_data_recoded$`sitze_WAEHLERGRUPPEN`
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- brandenburg_2019_gemeinderatswahlen_data_recoded$`sitze_EINZELBEWERBER`
brandenburg_2019_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_2019_gemeinderatswahlen_data_recoded$NPD)
brandenburg_2019_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- as.numeric(brandenburg_2019_gemeinderatswahlen_data_recoded$sitze_NPD)


# Creating new dataframe with selected vars ----
brandenburg_2019_gemeinderatswahlen_data_recoded <- brandenburg_2019_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_2019_gemeinderatswahlen_data_recoded <-
  brandenburg_2019_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_2019_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_2019_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_2019_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt

###### Brandenburg 2024 Gemeinderatswahlen ----
#### Load election data ----
brandenburg_2024_gemeinderatswahlen_data <- as.data.table(read_excel(
  'raw/brandenburg/brandenburg_2024.xlsx',
  sheet = 'BB_GVW2024'
)) |>
  rename(AGS = ARS) |>
  mutate(AGS = str_c(str_sub(AGS, 1, 5), str_sub(AGS, 10)))

names(brandenburg_2024_gemeinderatswahlen_data) <- str_replace_all(
  names(brandenburg_2024_gemeinderatswahlen_data),
  fixed(' '),
  ''
)

#### Recode to split by party vote ----
brandenburg_2024_gemeinderatswahlen_data_recoded <-
  brandenburg_2024_gemeinderatswahlen_data %>%
  group_by(AGS) %>%
  summarise(Gebietsname = unique(Gemeindename))
brandenburg_2024_gemeinderatswahlen_data_recoded <- as.data.frame(
  brandenburg_2024_gemeinderatswahlen_data_recoded
)

# Wahlberechtigte
brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "Wahlberechtigt"
]
brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte <- brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte)[
  names(brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte) == "Anzahl"
] <- "Wahlberechtigte"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_Wahlberechtigte,
  by = c('AGS'),
  all.x = TRUE
)

# Wähler
brandenburg_2024_gemeinderatswahlen_data_Wähler <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "Wähler"
]
brandenburg_2024_gemeinderatswahlen_data_Wähler <- brandenburg_2024_gemeinderatswahlen_data_Wähler[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2024_gemeinderatswahlen_data_Wähler)[
  names(brandenburg_2024_gemeinderatswahlen_data_Wähler) == "Anzahl"
] <- "Wähler"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_Wähler,
  by = c('AGS'),
  all.x = TRUE
)

# gültigeStimmen
brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "Gueltig"
]
brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen <- brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen[, c(
  'AGS',
  'Anzahl'
)]
names(brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen)[
  names(brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen) == "Anzahl"
] <- "gültigeStimmen"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_gültigeStimmen,
  by = c('AGS'),
  all.x = TRUE
)

# CDU
brandenburg_2024_gemeinderatswahlen_data_CDU <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "CDU"
]
brandenburg_2024_gemeinderatswahlen_data_CDU <- brandenburg_2024_gemeinderatswahlen_data_CDU[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2024_gemeinderatswahlen_data_CDU) == "Anzahl"
] <- "CDU"
names(brandenburg_2024_gemeinderatswahlen_data_CDU)[
  names(brandenburg_2024_gemeinderatswahlen_data_CDU) == "Sitze"
] <- "sitze_CDU"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_CDU,
  by = c('AGS'),
  all.x = TRUE
)

# SPD
brandenburg_2024_gemeinderatswahlen_data_SPD <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "SPD"
]
brandenburg_2024_gemeinderatswahlen_data_SPD <- brandenburg_2024_gemeinderatswahlen_data_SPD[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2024_gemeinderatswahlen_data_SPD) == "Anzahl"
] <- "SPD"
names(brandenburg_2024_gemeinderatswahlen_data_SPD)[
  names(brandenburg_2024_gemeinderatswahlen_data_SPD) == "Sitze"
] <- "sitze_SPD"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_SPD,
  by = c('AGS'),
  all.x = TRUE
)

# FDP
brandenburg_2024_gemeinderatswahlen_data_FDP <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "FDP"
]
brandenburg_2024_gemeinderatswahlen_data_FDP <- brandenburg_2024_gemeinderatswahlen_data_FDP[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2024_gemeinderatswahlen_data_FDP) == "Anzahl"
] <- "FDP"
names(brandenburg_2024_gemeinderatswahlen_data_FDP)[
  names(brandenburg_2024_gemeinderatswahlen_data_FDP) == "Sitze"
] <- "sitze_FDP"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_FDP,
  by = c('AGS'),
  all.x = TRUE
)

# DiePARTEI
brandenburg_2024_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "Die PARTEI"
]
brandenburg_2024_gemeinderatswahlen_data_DiePARTEI <- brandenburg_2024_gemeinderatswahlen_data_DiePARTEI[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2024_gemeinderatswahlen_data_DiePARTEI) == "Anzahl"
] <- "DiePARTEI"
names(brandenburg_2024_gemeinderatswahlen_data_DiePARTEI)[
  names(brandenburg_2024_gemeinderatswahlen_data_DiePARTEI) == "Sitze"
] <- "sitze_DiePARTEI"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_DiePARTEI,
  by = c('AGS'),
  all.x = TRUE
)

# DIELINKE
brandenburg_2024_gemeinderatswahlen_data_DIELINKE <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "DIE LINKE"
]
brandenburg_2024_gemeinderatswahlen_data_DIELINKE <- brandenburg_2024_gemeinderatswahlen_data_DIELINKE[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2024_gemeinderatswahlen_data_DIELINKE) == "Anzahl"
] <- "DIELINKE"
names(brandenburg_2024_gemeinderatswahlen_data_DIELINKE)[
  names(brandenburg_2024_gemeinderatswahlen_data_DIELINKE) == "Sitze"
] <- "sitze_DIELINKE"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_DIELINKE,
  by = c('AGS'),
  all.x = TRUE
)

# AfD
brandenburg_2024_gemeinderatswahlen_data_AfD <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "AfD"
]
brandenburg_2024_gemeinderatswahlen_data_AfD <- brandenburg_2024_gemeinderatswahlen_data_AfD[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2024_gemeinderatswahlen_data_AfD) == "Anzahl"
] <- "AfD"
names(brandenburg_2024_gemeinderatswahlen_data_AfD)[
  names(brandenburg_2024_gemeinderatswahlen_data_AfD) == "Sitze"
] <- "sitze_AfD"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_AfD,
  by = c('AGS'),
  all.x = TRUE
)

# PIRATEN
brandenburg_2024_gemeinderatswahlen_data_PIRATEN <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "PIRATEN"
]
brandenburg_2024_gemeinderatswahlen_data_PIRATEN <- brandenburg_2024_gemeinderatswahlen_data_PIRATEN[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2024_gemeinderatswahlen_data_PIRATEN) == "Anzahl"
] <- "PIRATEN"
names(brandenburg_2024_gemeinderatswahlen_data_PIRATEN)[
  names(brandenburg_2024_gemeinderatswahlen_data_PIRATEN) == "Sitze"
] <- "sitze_PIRATEN"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_PIRATEN,
  by = c('AGS'),
  all.x = TRUE
)

# GRUENE
brandenburg_2024_gemeinderatswahlen_data_GRUENE <- dplyr::filter(
  brandenburg_2024_gemeinderatswahlen_data,
  grepl('GRÜNE', Merkmal_Kurzname)
)
brandenburg_2024_gemeinderatswahlen_data_GRUENE <- brandenburg_2024_gemeinderatswahlen_data_GRUENE[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2024_gemeinderatswahlen_data_GRUENE) == "Anzahl"
] <- "GRUENE"
names(brandenburg_2024_gemeinderatswahlen_data_GRUENE)[
  names(brandenburg_2024_gemeinderatswahlen_data_GRUENE) == "Sitze"
] <- "sitze_GRUENE"
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_GRUENE,
  by = c('AGS'),
  all.x = TRUE
)

# FW
brandenburg_2024_gemeinderatswahlen_data_FW <- dplyr::filter(
  brandenburg_2024_gemeinderatswahlen_data,
  # the long-name header carries line breaks between "Merkmal" and "Langname"
  bb_is_bvb_fw(
    Merkmal_Kurzname,
    .data[[grep("Langname$", names(brandenburg_2024_gemeinderatswahlen_data), value = TRUE)]]
  )
)
brandenburg_2024_gemeinderatswahlen_data_FW <- brandenburg_2024_gemeinderatswahlen_data_FW[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_FW)[
  names(brandenburg_2024_gemeinderatswahlen_data_FW) == "Anzahl"
] <- "FREIEWÄHLER"
names(brandenburg_2024_gemeinderatswahlen_data_FW)[
  names(brandenburg_2024_gemeinderatswahlen_data_FW) == "Sitze"
] <- "sitze_FREIEWÄHLER"

brandenburg_2024_gemeinderatswahlen_data_FW <- brandenburg_2024_gemeinderatswahlen_data_FW %>%
  group_by(AGS) %>%
  mutate(
    FREIEWÄHLER = sum(FREIEWÄHLER, na.rm = T),
    sitze_FREIEWÄHLER = sum(sitze_FREIEWÄHLER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_FW,
  by = c('AGS'),
  all.x = TRUE
)

# HEIMAT (Die Heimat, ex-NPD)
brandenburg_2024_gemeinderatswahlen_data_HEIMAT <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "HEIMAT"
]
brandenburg_2024_gemeinderatswahlen_data_HEIMAT <- brandenburg_2024_gemeinderatswahlen_data_HEIMAT[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_HEIMAT)[
  names(brandenburg_2024_gemeinderatswahlen_data_HEIMAT) == "Anzahl"
] <- "HEIMAT"
names(brandenburg_2024_gemeinderatswahlen_data_HEIMAT)[
  names(brandenburg_2024_gemeinderatswahlen_data_HEIMAT) == "Sitze"
] <- "sitze_HEIMAT"
stopifnot(!anyDuplicated(brandenburg_2024_gemeinderatswahlen_data_HEIMAT$AGS))
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_HEIMAT,
  by = c('AGS'),
  all.x = TRUE
)

# III. WEG (Der III. Weg)
brandenburg_2024_gemeinderatswahlen_data_IIIWEG <- brandenburg_2024_gemeinderatswahlen_data[
  brandenburg_2024_gemeinderatswahlen_data$Merkmal_Kurzname == "III. WEG"
]
brandenburg_2024_gemeinderatswahlen_data_IIIWEG <- brandenburg_2024_gemeinderatswahlen_data_IIIWEG[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_IIIWEG)[
  names(brandenburg_2024_gemeinderatswahlen_data_IIIWEG) == "Anzahl"
] <- "IIIWEG"
names(brandenburg_2024_gemeinderatswahlen_data_IIIWEG)[
  names(brandenburg_2024_gemeinderatswahlen_data_IIIWEG) == "Sitze"
] <- "sitze_IIIWEG"
stopifnot(!anyDuplicated(brandenburg_2024_gemeinderatswahlen_data_IIIWEG$AGS))
brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_IIIWEG,
  by = c('AGS'),
  all.x = TRUE
)

# Wählergruppen
brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN <- dplyr::filter(
  brandenburg_2024_gemeinderatswahlen_data,
  grepl('WG', `ArtdesWahl-vorschlags`)
)
brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Anzahl"
] <- "WAEHLERGRUPPEN"
names(brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN)[
  names(brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN) == "Sitze"
] <- "sitze_WAEHLERGRUPPEN"

brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN <- brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN %>%
  group_by(AGS) %>%
  mutate(
    WAEHLERGRUPPEN = sum(WAEHLERGRUPPEN, na.rm = T),
    sitze_WAEHLERGRUPPEN = sum(sitze_WAEHLERGRUPPEN, na.rm = T)
  ) %>%
  distinct()

brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_WAEHLERGRUPPEN,
  by = c('AGS'),
  all.x = TRUE
)

# Einzelbewerber
brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER <- dplyr::filter(
  brandenburg_2024_gemeinderatswahlen_data,
  grepl('EB', `ArtdesWahl-vorschlags`)
)
brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER[, c(
  'AGS',
  'Anzahl',
  'Sitze'
)]
names(brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER) == "Anzahl"
] <- "EINZELBEWERBER"
names(brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER)[
  names(brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER) == "Sitze"
] <- "sitze_EINZELBEWERBER"

brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER <- brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER %>%
  group_by(AGS) %>%
  mutate(
    EINZELBEWERBER = sum(EINZELBEWERBER, na.rm = T),
    sitze_EINZELBEWERBER = sum(sitze_EINZELBEWERBER, na.rm = T)
  ) %>%
  distinct()

brandenburg_2024_gemeinderatswahlen_data_recoded <- merge(
  brandenburg_2024_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_EINZELBEWERBER,
  by = c('AGS'),
  all.x = TRUE
)

brandenburg_2024_gemeinderatswahlen_data_recoded <- as.data.table(
  brandenburg_2024_gemeinderatswahlen_data_recoded
)

#### Recoding ----
# Creating non-existing variables ----
brandenburg_2024_gemeinderatswahlen_data_recoded[, AGS_8dig := ""] # 8 digits with leading zero
brandenburg_2024_gemeinderatswahlen_data_recoded[, Bundesland := "Brandenburg"]
brandenburg_2024_gemeinderatswahlen_data_recoded[, election_year := "2024"]
brandenburg_2024_gemeinderatswahlen_data_recoded[,
  election_type := "Kommunalwahlen"
]
brandenburg_2024_gemeinderatswahlen_data_recoded[, IDIRB := ""]
brandenburg_2024_gemeinderatswahlen_data_recoded[, IDBA := ""]

# Renaming existing variables ----
brandenburg_2024_gemeinderatswahlen_data_recoded$AGS_8dig <- brandenburg_2024_gemeinderatswahlen_data_recoded$AGS
brandenburg_2024_gemeinderatswahlen_data_recoded$Gebietsname <- brandenburg_2024_gemeinderatswahlen_data_recoded$Gebietsname
brandenburg_2024_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt <- brandenburg_2024_gemeinderatswahlen_data_recoded$Wahlberechtigte
brandenburg_2024_gemeinderatswahlen_data_recoded$Wähler <- brandenburg_2024_gemeinderatswahlen_data_recoded$Wähler
brandenburg_2024_gemeinderatswahlen_data_recoded$GültigeStimmen <- brandenburg_2024_gemeinderatswahlen_data_recoded$gültigeStimmen

brandenburg_2024_gemeinderatswahlen_data_recoded$abs_CDU <- brandenburg_2024_gemeinderatswahlen_data_recoded$CDU
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_SPD <- brandenburg_2024_gemeinderatswahlen_data_recoded$SPD
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_DIELINKE <- brandenburg_2024_gemeinderatswahlen_data_recoded$DIELINKE
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_GRÜNE <- brandenburg_2024_gemeinderatswahlen_data_recoded$GRUENE
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_AfD <- brandenburg_2024_gemeinderatswahlen_data_recoded$AfD
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_PIRATEN <- brandenburg_2024_gemeinderatswahlen_data_recoded$PIRATEN
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_FDP <- brandenburg_2024_gemeinderatswahlen_data_recoded$FDP
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_DiePARTEI <- brandenburg_2024_gemeinderatswahlen_data_recoded$DiePARTEI
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_FREIEWÄHLER <- brandenburg_2024_gemeinderatswahlen_data_recoded$FREIEWÄHLER
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_Gemeinsame_Wahlvorschläge <- brandenburg_2024_gemeinderatswahlen_data_recoded$`EINZELBEWERBER`
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_Wählergruppen <- brandenburg_2024_gemeinderatswahlen_data_recoded$`WAEHLERGRUPPEN`

brandenburg_2024_gemeinderatswahlen_data_recoded$gew_CDU <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_SPD <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_DIELINKE <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_GRÜNE <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_AfD <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_PIRATEN <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_FDP <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_DiePARTEI <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_FREIEWÄHLER <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_Gemeinsame_Wahlvorschläge <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_Wählergruppen <- NA

brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_CDU <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_CDU
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_SPD <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_SPD
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_DIELINKE <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_DIELINKE
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_GRÜNE <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_GRUENE
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_AfD <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_AfD
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_PIRATEN <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_PIRATEN
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_FDP <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_FDP
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_DiePARTEI <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_DiePARTEI
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER <- brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_FREIEWÄHLER
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_Gemeinsame_Wahlvorschläge <- brandenburg_2024_gemeinderatswahlen_data_recoded$`sitze_WAEHLERGRUPPEN`
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_Wählergruppen <- brandenburg_2024_gemeinderatswahlen_data_recoded$`sitze_EINZELBEWERBER`
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_NPD_HEIMAT <- as.numeric(brandenburg_2024_gemeinderatswahlen_data_recoded$HEIMAT)
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_NPD_HEIMAT <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_NPD_HEIMAT <- as.numeric(brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_HEIMAT)
brandenburg_2024_gemeinderatswahlen_data_recoded$abs_III_WEG <- as.numeric(brandenburg_2024_gemeinderatswahlen_data_recoded$IIIWEG)
brandenburg_2024_gemeinderatswahlen_data_recoded$gew_III_WEG <- NA
brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_III_WEG <- as.numeric(brandenburg_2024_gemeinderatswahlen_data_recoded$sitze_IIIWEG)


# Creating new dataframe with selected vars ----
brandenburg_2024_gemeinderatswahlen_data_recoded <- brandenburg_2024_gemeinderatswahlen_data_recoded[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_FREIEWÄHLER,
  abs_Gemeinsame_Wahlvorschläge,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_FREIEWÄHLER,
  gew_Gemeinsame_Wahlvorschläge,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_FREIEWÄHLER,
  sitze_Gemeinsame_Wahlvorschläge,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT,
  abs_III_WEG,
  gew_III_WEG,
  sitze_III_WEG
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

brandenburg_2024_gemeinderatswahlen_data_recoded <-
  brandenburg_2024_gemeinderatswahlen_data_recoded %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
brandenburg_2024_gemeinderatswahlen_data_recoded$Turnout <- brandenburg_2024_gemeinderatswahlen_data_recoded$Wähler /
  brandenburg_2024_gemeinderatswahlen_data_recoded$Wahlberechtigteinsgesamt

####### Merge files and save overall output for Brandenburg ----
# Merge (fill = TRUE: 1993 has no NPD row, and III. Weg stood only in 2024)
brandenburg_kommunalwahlen <- rbindlist(list(
  brandenburg_1993_gemeinderatswahlen_data_recoded,
  brandenburg_1998_gemeinderatswahlen_data_recoded,
  brandenburg_2003_gemeinderatswahlen_data_recoded,
  brandenburg_2008_gemeinderatswahlen_data_recoded,
  brandenburg_2014_gemeinderatswahlen_data_recoded,
  brandenburg_2019_gemeinderatswahlen_data_recoded,
  brandenburg_2024_gemeinderatswahlen_data_recoded
), use.names = TRUE, fill = TRUE)

# Replace - with NA
brandenburg_kommunalwahlen[brandenburg_kommunalwahlen == "-"] <- NA

# Fix AGS
brandenburg_kommunalwahlen$AGS_8dig <- strtrim(
  brandenburg_kommunalwahlen$AGS_8dig,
  8
)

# Save
#write_csv(brandenburg_kommunalwahlen, here::here("output/brandenburg_kommunalwahlen.csv"))

brandenburg_kommunalwahlen %>%
  group_by(election_year) %>%
  summarize(mean = mean(prop_Gemeinsame_Wahlvorschläge, na.rm = T))

######### RLP ----
###### RLP 1969-2019 Stadt- und Gemeinderatswahlen (StaLA historical series) ----
# Source: Statistisches Landesamt Rheinland-Pfalz, Sonderauswertung 111-AD26-0373
#   "Stadt- und Gemeinderatswahlen in Rheinland-Pfalz 1969-2019" (received July 2026).
#   Supersedes the former per-year raw files (raw/rlp/rlp_*.xlsx): it covers all
#   eleven Gemeinderatswahlen instead of six, carries party votes for 1994 (which
#   were entirely missing before) and adds seat counts back to 1984.
#
# NOTE: the StaLA reports every election on the CURRENT (2025) municipal
#   boundaries, i.e. this series is already boundary-harmonised at source.
#
# Layout of the party sheet: four header rows, then one row per (Gemeinde, Wahltag).
#   col 1  Schlüssel  (printed only on the first row of each Gemeinde block -> fill down)
#   col 2  Gemeindename
#   col 3  Stichtag (dd.mm.yyyy)
#   cols 4-31   "Gültige Stimmen"        (27 parties + Gesamtsumme)
#   cols 32-59  "Ungewichtete Stimmen"   (same 28 columns; only populated from 1994)
#   cols 60-87  "Sitze"                  (same 28 columns; only populated from 1984)
#   The Wahlbeteiligung sheet has the same key/name/Stichtag stub plus
#   Wahlberechtigte / Wähler / Wahlbeteiligung.
#
# RLP uses Kumulieren/Panaschieren. The "Gültige Stimmen" block holds the
#   *gewichteten* party votes, i.e. the raw votes rescaled so that they sum to the
#   number of valid ballots (Gesamtsumme is directly comparable to Wähler; the
#   raw/ungewichtete block divided by it gives 0.85-0.95 of the council size, as
#   expected when voters do not use all of their votes). The ungewichteten
#   (cumulative) votes are not carried into GERDA; they remain in the raw file.
#
# Schlüssel = Kreis(3) + Verbandsgemeinde(2) + Gemeinde(3).
#   AGS = "07" + Kreis + Gemeinde (the VG digits are not part of the AGS).

#### Load election data ----
rlp_stala_path <- "raw/rlp/stala_hist/RLP_Gemeinderatswahlen_1969-2019_StaLA.xlsx"

rlp_stala_raw <- read_excel(
  rlp_stala_path,
  sheet = "GR_Parteistimmen_Gemeindeebene",
  col_names = FALSE,
  col_types = "text"
)
rlp_stala_wb_raw <- read_excel(
  rlp_stala_path,
  sheet = "GR_Wahlbeteiligung_Gemeindeeben",
  col_names = FALSE,
  col_types = "text"
)

# Party names sit in header row 4 and are repeated identically in all three blocks
rlp_stala_parties <- as.character(unlist(
  rlp_stala_raw[4, 4:31],
  use.names = FALSE
))
stopifnot(
  length(rlp_stala_parties) == 28,
  rlp_stala_parties[28] == "Gesamtsumme",
  identical(
    as.character(unlist(rlp_stala_raw[4, 32:59], use.names = FALSE)),
    rlp_stala_parties
  ),
  identical(
    as.character(unlist(rlp_stala_raw[4, 60:87], use.names = FALSE)),
    rlp_stala_parties
  )
)

#### Recoding ----
# Build the data frame column by column: read_excel(col_names = FALSE) tibbles
# mangle names when assigned via names<-/setNames (see CLAUDE.md).
rlp_stala_rows <- 5:nrow(rlp_stala_raw)

rlp_stala <- data.frame(
  row.names = seq_along(rlp_stala_rows),
  check.names = FALSE
)
rlp_stala[["key"]] <- as.character(rlp_stala_raw[[1]])[rlp_stala_rows]
rlp_stala[["Gebietsname"]] <- as.character(rlp_stala_raw[[2]])[rlp_stala_rows]
rlp_stala[["Stichtag"]] <- as.character(rlp_stala_raw[[3]])[rlp_stala_rows]
for (i in seq_along(rlp_stala_parties)) {
  rlp_stala[[paste0("gew__", rlp_stala_parties[i])]] <- as.numeric(
    as.character(rlp_stala_raw[[3 + i]])[rlp_stala_rows]
  )
  rlp_stala[[paste0("sitze__", rlp_stala_parties[i])]] <- as.numeric(
    as.character(rlp_stala_raw[[59 + i]])[rlp_stala_rows]
  )
}

rlp_stala_wb_rows <- 5:nrow(rlp_stala_wb_raw)
rlp_stala_wb <- data.frame(
  row.names = seq_along(rlp_stala_wb_rows),
  check.names = FALSE
)
rlp_stala_wb[["key"]] <- as.character(rlp_stala_wb_raw[[1]])[rlp_stala_wb_rows]
rlp_stala_wb[["Stichtag"]] <- as.character(rlp_stala_wb_raw[[3]])[
  rlp_stala_wb_rows
]
rlp_stala_wb[["Wahlberechtigteinsgesamt"]] <- as.numeric(
  as.character(rlp_stala_wb_raw[[4]])[rlp_stala_wb_rows]
)
rlp_stala_wb[["Wähler"]] <- as.numeric(
  as.character(rlp_stala_wb_raw[[5]])[rlp_stala_wb_rows]
)

# The Schlüssel/name are printed only once per Gemeinde block -> fill down
rlp_stala <- rlp_stala |> tidyr::fill(key, Gebietsname, .direction = "down")
rlp_stala_wb <- rlp_stala_wb |> tidyr::fill(key, .direction = "down")

# The Wahlbeteiligung sheet additionally lists two Gemeinde-years without an
# election (Wähler == 0: Mudersbach 2019, Hahn 1969); they have no party row, so
# joining onto the party sheet drops them.
rlp_stala <- rlp_stala |>
  left_join(rlp_stala_wb, by = c("key", "Stichtag"))
stopifnot(!anyNA(rlp_stala$Wahlberechtigteinsgesamt))

rlp_stala <- rlp_stala |>
  mutate(
    AGS_8dig = paste0("07", substr(key, 1, 3), substr(key, 6, 8)),
    Bundesland = "RLP",
    election_year = substr(Stichtag, 7, 10),
    election_type = "Kommunalwahlen",
    IDIRB = "",
    IDBA = "",
    GültigeStimmen = gew__Gesamtsumme
  )
stopifnot(
  all(nchar(rlp_stala$AGS_8dig) == 8),
  !anyNA(rlp_stala$GültigeStimmen)
)

# Seats are only reported from 1984 onwards (0 in the source before that)
rlp_stala <- rlp_stala |>
  mutate(across(
    starts_with("sitze__"),
    ~ ifelse(as.numeric(election_year) < 1984, NA_real_, .x)
  ))

# Prefer the (unabbreviated) crosswalk names; the StaLA column is truncated
rlp_stala_names <- fread("../crosswalks/final/ags_crosswalks.csv") |>
  mutate(ags = stri_pad_left(as.character(ags), 8, 0)) |>
  filter(year == 2020, substr(ags, 1, 2) == "07") |>
  distinct(ags, cw_name = ags_name)

rlp_stala <- rlp_stala |>
  left_join(rlp_stala_names, by = c("AGS_8dig" = "ags")) |>
  mutate(Gebietsname = coalesce(cw_name, Gebietsname)) |>
  select(-cw_name)

# Map the StaLA party columns onto the fixed municipal schema. Everything not
# listed here (DKP, DS, DU, DVU, EAP, Liberale, ÖDP, REP, PP, DSU,
# TIERSCHUTZPARTEI, Volt, BIG, LKR and the Mehrheitswahl column for the
# ~1,200-1,470 Gemeinden that elect their council by majority vote) falls into
# the residual OTHER category computed in the final merge.
rlp_stala_party_map <- c(
  CDU = "CDU",
  SPD = "SPD",
  DIELINKE = "DIE LINKE",
  GRÜNE = "GRÜNE",
  AfD = "AfD",
  PIRATEN = "PIRATEN",
  FDP = "FDP",
  DiePARTEI = "Die PARTEI",
  FREIEWÄHLER = "FREIE WÄHLER",
  Wählergruppen = "Wählergruppen",
  NPD_HEIMAT = "NPD",
  III_WEG = "III. Weg"
)
stopifnot(all(rlp_stala_party_map %in% rlp_stala_parties))

for (nm in names(rlp_stala_party_map)) {
  src <- rlp_stala_party_map[[nm]]
  rlp_stala[[paste0("abs_", nm)]] <- rlp_stala[[paste0("gew__", src)]]
  rlp_stala[[paste0("gew_", nm)]] <- rlp_stala[[paste0("gew__", src)]]
  rlp_stala[[paste0("sitze_", nm)]] <- rlp_stala[[paste0("sitze__", src)]]
}

# Gemeinden electing their council by Mehrheitswahl have their votes in the
# source's own "Mehrheitswahl" column; flag them for the majority-vote rule in
# the final merge. Only rows where that column holds the whole vote count: on
# the 2025 boundaries the source back-casts to, some 1969-1989 rows combine
# then-separate Gemeinden that voted by list with ones that voted by majority
# (Bad Neuenahr-Ahrweiler 1969, CDU 48 %). Those keep their list shares and are
# flagged 0; their `other` includes the majority-vote votes.
stopifnot("Mehrheitswahl" %in% rlp_stala_parties)
rlp_mw_share <- coalesce(as.numeric(rlp_stala[["gew__Mehrheitswahl"]]), 0) /
  as.numeric(rlp_stala$GültigeStimmen)
rlp_stala$flag_majority_vote <- as.integer(!is.na(rlp_mw_share) & rlp_mw_share > 0.999)
message("RP Mehrheitswahl: ", sum(rlp_stala$flag_majority_vote), " rows flagged, ",
        sum(rlp_mw_share > 0 & rlp_mw_share <= 0.999, na.rm = TRUE), " mixed rows kept as list elections")

# Creating new dataframe with selected vars ----
rlp_kommunalwahlen <- as.data.table(rlp_stala)[, .(
  AGS_8dig,
  flag_majority_vote,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  abs_Wählergruppen,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  gew_Wählergruppen,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  sitze_Wählergruppen,
  abs_NPD_HEIMAT,
  abs_III_WEG,
  gew_NPD_HEIMAT,
  gew_III_WEG,
  sitze_NPD_HEIMAT,
  sitze_III_WEG
)]

###### RLP 2024 Stadt- und Gemeinderatswahlen (Landeswahlleiter results app) ----
# Source: the results app of the Landeswahlleiter for the Kommunalwahl of
#   9 June 2024 (https://rlp-kw24.wahlen.23degrees.eu/), mirrored to
#   raw/rlp/kw2024_23degrees/ (README there; the JSON files are gitignored
#   because they name the Ortsbuergermeister candidates) and parsed by
#   code/municipality_elections/00_rlp_kw2024_parse.py into the tracked,
#   name-free raw/rlp/kw2024_gemeinderat_parsed.csv.
# Units: 2,260 Ortsgemeinden and Staedte (GD), 29 verbandsfreie Gemeinden (VF)
#   and the 12 kreisfreie Staedte (KS); AGS = "07" + Kreis + Gemeinde, as in
#   the StaLA rows above.
# Counts as in the StaLA rows: GueltigeStimmen = valid ballots, party votes =
#   gewichtete Stimmen (they add up to the valid ballots; checked in the
#   parser), Sitze = seats. Wählergruppen are pooled as in the StaLA rows; OEDP,
#   Volt, DKP and BIG fall into the residual OTHER.
# 1,544 Gemeinden elected their council by Mehrheitswahl (no or only one list
#   admitted). The app publishes no counts for them, so they enter with
#   flag_majority_vote = 1 and every count NA. Two Gemeinden with admitted lists
#   show no result in the app and are left out. Three results are marked
#   preliminary in the app (it was never updated); they are kept.
rlp24_raw <- fread(
  "raw/rlp/kw2024_gemeinderat_parsed.csv",
  colClasses = list(character = c("ags", "geo_id")),
  encoding = "UTF-8"
)
rlp24_map <- c(
  "CDU" = "CDU", "SPD" = "SPD", "DIE LINKE" = "DIELINKE", "GRÜNE" = "GRÜNE",
  "AfD" = "AfD", "PIRATEN" = "PIRATEN", "FDP" = "FDP",
  "Die PARTEI" = "DiePARTEI", "FREIE WÄHLER" = "FREIEWÄHLER", "BSW" = "BSW",
  "NPD" = "NPD_HEIMAT", "III. Weg" = "III_WEG", "Wählergruppe" = "Wählergruppen"
)
rlp24_other <- c("ÖDP", "Volt", "DKP", "BIG")
rlp24_lists <- rlp24_raw[result_status != "none"]
stopifnot(
  all(rlp24_lists$list_label %in% c(names(rlp24_map), rlp24_other)),
  all(rlp24_raw$election_date == "2024-06-09"),
  # one unit per AGS, and the unit types do not overlap
  rlp24_raw[, uniqueN(unit_type), by = ags][, all(V1 == 1)],
  uniqueN(rlp24_raw$ags) == 2260 + 29 + 12,
  # units without a result: 1,544 Mehrheitswahl + 2 without a published result
  uniqueN(rlp24_raw[result_status == "none"]$ags) == 1546,
  uniqueN(rlp24_raw[majority_vote %in% 1L]$ags) == 1544
)
rlp24_units <- unique(rlp24_raw[
  !(result_status == "none" & is.na(majority_vote)),
  .(AGS_8dig = ags, unit_name, majority_vote, eligible_voters, number_voters,
    valid_ballots)
])
stopifnot(!anyDuplicated(rlp24_units$AGS_8dig), nrow(rlp24_units) == 2299)

rlp24_wide <- rlp24_lists[
  list_label %in% names(rlp24_map),
  .(gew = sum(votes_weighted), sitze = sum(seats)),
  by = .(AGS_8dig = ags, party = rlp24_map[list_label])
]
rlp24 <- data.table(
  AGS_8dig = rlp24_units$AGS_8dig,
  flag_majority_vote = as.integer(rlp24_units$majority_vote),
  Bundesland = "RLP",
  Gebietsname = rlp24_units$unit_name,
  election_year = "2024",
  election_type = "Kommunalwahlen",
  IDIRB = "",
  IDBA = "",
  Wahlberechtigteinsgesamt = as.numeric(rlp24_units$eligible_voters),
  Wähler = as.numeric(rlp24_units$number_voters),
  GültigeStimmen = as.numeric(rlp24_units$valid_ballots)
)
rlp24_listed <- rlp24$flag_majority_vote == 0L
for (pp in unique(rlp24_map)) {
  w <- rlp24_wide[party == pp]
  idx <- match(rlp24$AGS_8dig, w$AGS_8dig)
  # a list election without this party: 0 votes and 0 seats (turned into NA
  # with a replaced_0_with_NA flag in the final merge, like every state)
  gew <- ifelse(rlp24_listed, coalesce(as.numeric(w$gew[idx]), 0), NA_real_)
  sitze <- ifelse(rlp24_listed, coalesce(as.numeric(w$sitze[idx]), 0), NA_real_)
  set(rlp24, j = paste0("abs_", pp), value = gew)
  set(rlp24, j = paste0("gew_", pp), value = gew)
  set(rlp24, j = paste0("sitze_", pp), value = sitze)
}
# Same crosswalk names as the StaLA rows where the AGS is there in 2020
rlp24 <- rlp24 |>
  left_join(rlp_stala_names, by = c("AGS_8dig" = "ags")) |>
  mutate(Gebietsname = coalesce(cw_name, Gebietsname)) |>
  select(-cw_name) |>
  as.data.table()
# Eligible voters the app gets wrong: in VG Dierdorf the council and mayor
# files print twice the electorate of the same-day Kreistag file and of 2019.
# Withheld (NA, and so is turnout), keyed on the published counts; evidence in
# metadata/rlp_2024_withheld_counts.csv (shared with the county and mayoral
# blocks).
rlp24_withheld <- fread(
  "metadata/rlp_2024_withheld_counts.csv",
  colClasses = list(character = "ags"), encoding = "UTF-8"
)[election == "gemeinderat"]
rlp24_wi <- match(rlp24_withheld$ags, rlp24$AGS_8dig)
stopifnot(
  nrow(rlp24_withheld) == 2, !anyNA(rlp24_wi),
  all(rlp24_withheld$action == "withhold_eligible"),
  rlp24$Wahlberechtigteinsgesamt[rlp24_wi] == rlp24_withheld$published_eligible,
  rlp24$Wähler[rlp24_wi] == rlp24_withheld$published_voters
)
rlp24$Wahlberechtigteinsgesamt[rlp24_wi] <- NA_real_

stopifnot(
  # list elections have complete counts (eligible voters except the withheld
  # ones); Mehrheitswahl rows have none
  !anyNA(rlp24[flag_majority_vote == 0L, .(Wähler, GültigeStimmen)]),
  identical(sort(rlp24[flag_majority_vote == 0L & is.na(Wahlberechtigteinsgesamt),
                       AGS_8dig]), sort(rlp24_withheld$ags)),
  all(is.na(rlp24[flag_majority_vote == 1L,
                  .(Wahlberechtigteinsgesamt, Wähler, GültigeStimmen)])),
  # mapped weighted votes never exceed the valid ballots
  rlp24[flag_majority_vote == 0L,
        all(rowSums(.SD) <= GültigeStimmen),
        .SDcols = paste0("gew_", unique(rlp24_map))]
)

# The app reprints the 2019 result of every unit that voted by list in both
# years. Its figures must equal the StaLA 2019 rows (all on 2025 boundaries):
# eligible voters, voters, valid ballots and the weighted votes of every mapped
# party. Two known exceptions: Lampaden (07235072), where the app's 2019 figures
# differ from the StaLA's, and Mudersbach (07132072), which has no StaLA 2019
# row (its 2019 election shows no voters in the StaLA workbook).
rlp24_2019 <- unique(rlp24_lists[
  !is.na(valid_ballots_2019),
  .(AGS_8dig = ags, eligible_voters_2019, number_voters_2019, valid_ballots_2019)
])
rlp19 <- rlp_kommunalwahlen[election_year == "2019"]
rlp24_cmp <- merge(rlp24_2019, rlp19, by = "AGS_8dig", all.x = TRUE)
rlp24_cmp[, same := Wahlberechtigteinsgesamt == eligible_voters_2019 &
            Wähler == number_voters_2019 & GültigeStimmen == valid_ballots_2019]
rlp24_party19 <- rlp24_lists[
  !is.na(votes_weighted_2019) & list_label %in% names(rlp24_map) &
    list_label != "Wählergruppe",
  .(w19 = sum(votes_weighted_2019)),
  by = .(AGS_8dig = ags, party = rlp24_map[list_label])
]
rlp24_party19[, gerda := mapply(
  function(a, p) {
    v <- rlp19[[paste0("gew_", p)]][match(a, rlp19$AGS_8dig)]
    if (is.null(v)) NA_real_ else v
  },
  AGS_8dig, party
)]
rlp24_bad_party <- rlp24_party19[is.na(gerda) | gerda != w19, unique(AGS_8dig)]
rlp24_bad <- union(rlp24_cmp[is.na(same) | !same, AGS_8dig], rlp24_bad_party)
message("RP 2024: app's 2019 figures equal the StaLA 2019 rows in ",
        sum(rlp24_cmp$same, na.rm = TRUE), " of ", nrow(rlp24_cmp),
        " units; differing: ", paste(sort(rlp24_bad), collapse = ", "))
stopifnot(
  sum(rlp24_cmp$same, na.rm = TRUE) == 690,
  setequal(rlp24_bad, c("07235072", "07132072"))
)

rlp_kommunalwahlen <- rbindlist(list(rlp_kommunalwahlen, rlp24), fill = TRUE)
message("RP 2024: ", nrow(rlp24), " Gemeinden (", sum(rlp24_listed),
        " list elections, ", sum(!rlp24_listed), " Mehrheitswahl)")

# Calculating vote shares ----
rlp_kommunalwahlen <- rlp_kommunalwahlen %>%
  mutate_at(
    vars(contains('gew')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("gew") & matches("X")),
    list(~ paste(sub("gew_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
rlp_kommunalwahlen$Turnout <- rlp_kommunalwahlen$Wähler /
  rlp_kommunalwahlen$Wahlberechtigteinsgesamt

rlp_kommunalwahlen <- rlp_kommunalwahlen %>%
  arrange(election_year)

# Sanity checks ----
rlp_prop_cols <- grep("^prop_", names(rlp_kommunalwahlen), value = TRUE)
stopifnot(
  # twelve elections (StaLA 1969-2019 + app 2024), ~2,300 Gemeinden each, no
  # duplicated Gemeinde-year
  uniqueN(rlp_kommunalwahlen$election_year) == 12,
  nrow(rlp_kommunalwahlen) ==
    uniqueN(paste(
      rlp_kommunalwahlen$AGS_8dig,
      rlp_kommunalwahlen$election_year
    )),
  # counts are missing only for the 2024 Mehrheitswahl Gemeinden
  identical(
    which(is.na(rlp_kommunalwahlen$GültigeStimmen)),
    which(rlp_kommunalwahlen$election_year == "2024" &
            rlp_kommunalwahlen$flag_majority_vote == 1L)
  ),
  # counts must nest: valid <= voters <= eligible
  all(rlp_kommunalwahlen$GültigeStimmen <= rlp_kommunalwahlen$Wähler, na.rm = TRUE),
  all(rlp_kommunalwahlen$Wähler <= rlp_kommunalwahlen$Wahlberechtigteinsgesamt,
      na.rm = TRUE),
  # mapped shares never exceed 1
  all(
    rowSums(
      as.data.frame(rlp_kommunalwahlen)[, rlp_prop_cols],
      na.rm = TRUE
    ) <=
      1.0001
  )
)

# Save
#write_csv(rlp_kommunalwahlen, "processed/rlp_kommunalwahlen.csv")

######### Schleswig-Holstein ----
###### SH 2023 Gemeinderatswahlen ----
#### Load election data ----
sh_2023_gemeinderatswahlen_data <- read_csv2(
  'raw/schleswig_holstein/sh_2023.csv'
)

sh_2023_sheets <- excel_sheets(
  'raw/schleswig_holstein/sh_2023_feldbezeichner.xlsx'
)

sh_2023_names <- sh_2023_sheets |>
  set_names() |>
  map_dfr(
    ~ read_excel(
      'raw/schleswig_holstein/sh_2023_feldbezeichner.xlsx',
      sheet = .x,
      col_types = 'text'
    )
  ) |>
  rename(
    Gebietsname = Gemeinde
  ) |>
  mutate(
    Gebietsname = coalesce(`Gebietsname`, `Kreisfreie Stadt`),
    Regionalschlüssel = str_replace(Regionalschlüssel, '^1', '01')
  ) |>
  select(
    -`Kreisfreie Stadt`
  )

#### Recode ----
sh_2023_gemeinderatswahlen_data_sub <- sh_2023_gemeinderatswahlen_data |>
  select(Gemeinde) |>
  mutate(AGS_8dig = Gemeinde, Bundesland = 'Schleswig-Holstein') |>
  left_join(
    sh_2023_names |> select(Regionalschlüssel, Gebietsname),
    by = c('AGS_8dig' = 'Regionalschlüssel')
  ) |>
  mutate(
    AGS_8dig = as.character(AGS_8dig),
    AGS_8dig = str_pad(AGS_8dig, width = 8, side = 'right', pad = '0'),
    AGS_8dig = ifelse(
      nchar(AGS_8dig) > 8,
      paste0(substr(AGS_8dig, 1, 5), substr(AGS_8dig, 10, nchar(AGS_8dig))),
      AGS_8dig
    ),
    Gebietsname = ifelse(
      str_detect(Gebietsname, '^[A-ZÄÖÜ\\s]+$'),
      str_to_sentence(str_to_lower(Gebietsname)),
      Gebietsname
    ),
    election_year = '2023',
    election_type = 'Kommunalwahlen',
    IDIRB = '',
    IDBA = '',
  ) |>
  distinct(AGS_8dig, .keep_all = TRUE)

#### Handle Mail In Votes ----
sh_2023_gemeinderatswahlen_data_cleared <- sh_2023_gemeinderatswahlen_data |>
  group_by(Gemeinde) |>
  summarize(
    across(where(is.double), \(x) sum(x, na.rm = TRUE)),
    .groups = 'drop'
  ) |>
  rename(
    abs_CDU = D1,
    abs_SPD = D3,
    abs_DIELINKE = D7,
    abs_GRÜNE = D2,
    abs_AfD = D6,
    abs_PIRATEN = D12,
    abs_FDP = D4,
    abs_DiePARTEI = D9,
    abs_FREIEWÄHLER = D11
  ) |>
  rename(
    Wahlberechtigteinsgesamt = `Wahlberechtigte gesamt (A)`,
    Wähler = `Waehlende gesamt (B)`,
    GültigeStimmen = `Stimmen gueltige (D)`
  ) |>
  select(
    -D5,
    -D8,
    -D10,
    -D13:-D23,
    -D124,
    -matches(' ')
  ) |>
  mutate(
    across(starts_with('abs_'), as.numeric)
  )

#### Join Vote Data ----
sh_2023_gemeinderatswahlen_data_sub <- sh_2023_gemeinderatswahlen_data_sub |>
  left_join(sh_2023_gemeinderatswahlen_data_cleared, by = 'Gemeinde') |>
  mutate(
    across(
      starts_with('abs_'),
      ~NA_real_, # oder NA_character_ je nach Typ
      .names = "gew_{sub('^abs_', '', .col)}"
    ),
    across(
      starts_with('abs_'),
      ~NA_real_,
      .names = "sitze_{sub('^abs_', '', .col)}"
    )
  ) |>
  select(
    -Gemeinde
  )

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_2023_gemeinderatswahlen_data_sub <-
  sh_2023_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sh_2023_gemeinderatswahlen_data_sub$Turnout <- sh_2023_gemeinderatswahlen_data_sub$Wähler /
  sh_2023_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

#### Finalize as data.table ----
sh_2023_gemeinderatswahlen_data_sub <- as.data.table(
  sh_2023_gemeinderatswahlen_data_sub
)


###### SH 2018 Gemeinderatswahlen ----
#### Load election data ----

sh_2018_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_2018.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sh_2018_gemeinderatswahlen_data) <- str_replace_all(
  names(sh_2018_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sh_2018_gemeinderatswahlen_data_sub <- sh_2018_gemeinderatswahlen_data

names(sh_2018_gemeinderatswahlen_data)


# Creating non-existing variables ----
sh_2018_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sh_2018_gemeinderatswahlen_data_sub[, Bundesland := "Schleswig-Holstein"]
sh_2018_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sh_2018_gemeinderatswahlen_data_sub[, election_year := "2018"]
sh_2018_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sh_2018_gemeinderatswahlen_data_sub[, IDIRB := ""]
sh_2018_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sh_2018_gemeinderatswahlen_data_sub$Gebietsname <- sh_2018_gemeinderatswahlen_data_sub$Gemeindename
sh_2018_gemeinderatswahlen_data_sub$AGS_8dig <- sh_2018_gemeinderatswahlen_data_sub$Gemeindekennziffer
sh_2018_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sh_2018_gemeinderatswahlen_data_sub$Wahlberechtigte
sh_2018_gemeinderatswahlen_data_sub$Wähler <- sh_2018_gemeinderatswahlen_data_sub$Wählerinsgesamt
sh_2018_gemeinderatswahlen_data_sub$GültigeStimmen <- sh_2018_gemeinderatswahlen_data_sub$gültigeStimmen

sh_2018_gemeinderatswahlen_data_sub$abs_CDU <- sh_2018_gemeinderatswahlen_data_sub$CDU
sh_2018_gemeinderatswahlen_data_sub$abs_SPD <- sh_2018_gemeinderatswahlen_data_sub$SPD
sh_2018_gemeinderatswahlen_data_sub$abs_DIELINKE <- sh_2018_gemeinderatswahlen_data_sub$DIELINKE
sh_2018_gemeinderatswahlen_data_sub$abs_GRÜNE <- sh_2018_gemeinderatswahlen_data_sub$Gruene
sh_2018_gemeinderatswahlen_data_sub$abs_AfD <- sh_2018_gemeinderatswahlen_data_sub$AfD
sh_2018_gemeinderatswahlen_data_sub$abs_PIRATEN <- sh_2018_gemeinderatswahlen_data_sub$PIRATEN
sh_2018_gemeinderatswahlen_data_sub$abs_FDP <- sh_2018_gemeinderatswahlen_data_sub$FDP
sh_2018_gemeinderatswahlen_data_sub$abs_DiePARTEI <- sh_2018_gemeinderatswahlen_data_sub$DiePARTEI
sh_2018_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- sh_2018_gemeinderatswahlen_data_sub$FREIEWAEHLER

sh_2018_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_2018_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_2018_gemeinderatswahlen_data_sub$sitze_CDU <- sh_2018_gemeinderatswahlen_data_sub$CDU_maenner +
  sh_2018_gemeinderatswahlen_data_sub$CDU_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_SPD <- sh_2018_gemeinderatswahlen_data_sub$SPD_maenner +
  sh_2018_gemeinderatswahlen_data_sub$SPD_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_DIELINKE <- sh_2018_gemeinderatswahlen_data_sub$DIELINKE_maenner +
  sh_2018_gemeinderatswahlen_data_sub$DIELINKE_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_GRÜNE <- sh_2018_gemeinderatswahlen_data_sub$Gruene_maenner +
  sh_2018_gemeinderatswahlen_data_sub$Gruene_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_AfD <- sh_2018_gemeinderatswahlen_data_sub$AfD_maenner +
  sh_2018_gemeinderatswahlen_data_sub$AfD_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_PIRATEN <- sh_2018_gemeinderatswahlen_data_sub$PIRATEN_maenner +
  sh_2018_gemeinderatswahlen_data_sub$PIRATEN_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_FDP <- sh_2018_gemeinderatswahlen_data_sub$FDP_maenner +
  sh_2018_gemeinderatswahlen_data_sub$FDP_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- sh_2018_gemeinderatswahlen_data_sub$DiePARTEI_maenner +
  sh_2018_gemeinderatswahlen_data_sub$DiePARTEI_frauen
sh_2018_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- sh_2018_gemeinderatswahlen_data_sub$FREIEWAEHLER_maenner +
  sh_2018_gemeinderatswahlen_data_sub$FREIEWAEHLER_frauen

# Creating new dataframe with selected vars ----
sh_2018_gemeinderatswahlen_data_sub <- sh_2018_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_2018_gemeinderatswahlen_data_sub <-
  sh_2018_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sh_2018_gemeinderatswahlen_data_sub$Turnout <- sh_2018_gemeinderatswahlen_data_sub$Wähler /
  sh_2018_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### SH 2013 Gemeinderatswahlen ----
#### Load election data ----

sh_2013_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_2013.xlsx",
  sheet = "summary"
))

#### Delete white space ----
names(sh_2013_gemeinderatswahlen_data) <- str_replace_all(
  names(sh_2013_gemeinderatswahlen_data),
  fixed(" "),
  ""
)

#### Recoding ----
# Create new dataframe ----
sh_2013_gemeinderatswahlen_data_sub <- sh_2013_gemeinderatswahlen_data

# Create corrected AGS ----
sh_2013_gemeinderatswahlen_data_sub <- sh_2013_gemeinderatswahlen_data_sub %>%
  mutate(
    AGS_8dig = paste0(
      "010",
      substr(
        GemeindekennziffermitWahlbezirk,
        1,
        nchar(GemeindekennziffermitWahlbezirk) - 3
      )
    )
  )

# Summarize by Gemeinde ----
sh_2013_gemeinderatswahlen_data_sub <- sh_2013_gemeinderatswahlen_data_sub %>%
  group_by(Gemeindename, AGS_8dig) %>%
  summarise(
    Wahlberechtigte = sum(Wahlberechtigte, na.rm = T),
    Wählerinsgesamt = sum(Wählerinsgesamt, na.rm = T),
    gültigeStimmen = sum(gültigeStimmen, na.rm = T),
    CDU = sum(CDU, na.rm = T),
    SPD = sum(SPD, na.rm = T),
    GRÜNE = sum(GRÜNE, na.rm = T),
    FDP = sum(FDP, na.rm = T),
    PIRATEN = sum(PIRATEN, na.rm = T),
    DIELINKE = sum(DIELINKE, na.rm = T),
    NPD = sum(NPD, na.rm = T),
    FREIEWÄHLER = sum(FREIEWÄHLER, na.rm = T),
    DiePARTEI = sum(DiePARTEI, na.rm = T)
  ) %>%
  ungroup()

sh_2013_gemeinderatswahlen_data_sub <- as.data.table(
  sh_2013_gemeinderatswahlen_data_sub
)

# Creating non-existing variables ----
sh_2013_gemeinderatswahlen_data_sub$Bundesland <- "Schleswig-Holstein"
sh_2013_gemeinderatswahlen_data_sub$Gebietsname <- ""
sh_2013_gemeinderatswahlen_data_sub$election_year <- "2013"
sh_2013_gemeinderatswahlen_data_sub$election_type <- "Gemeinderatswahlen"
sh_2013_gemeinderatswahlen_data_sub$IDIRB <- ""
sh_2013_gemeinderatswahlen_data_sub$IDBA <- ""

# Renaming existing variables ----
sh_2013_gemeinderatswahlen_data_sub$Gebietsname <- sh_2013_gemeinderatswahlen_data_sub$Gemeindename
sh_2013_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sh_2013_gemeinderatswahlen_data_sub$Wahlberechtigte
sh_2013_gemeinderatswahlen_data_sub$Wähler <- sh_2013_gemeinderatswahlen_data_sub$Wählerinsgesamt
sh_2013_gemeinderatswahlen_data_sub$GültigeStimmen <- sh_2013_gemeinderatswahlen_data_sub$gültigeStimmen

sh_2013_gemeinderatswahlen_data_sub$abs_CDU <- sh_2013_gemeinderatswahlen_data_sub$CDU
sh_2013_gemeinderatswahlen_data_sub$abs_SPD <- sh_2013_gemeinderatswahlen_data_sub$SPD
sh_2013_gemeinderatswahlen_data_sub$abs_DIELINKE <- sh_2013_gemeinderatswahlen_data_sub$DIELINKE
sh_2013_gemeinderatswahlen_data_sub$abs_GRÜNE <- sh_2013_gemeinderatswahlen_data_sub$GRÜNE
sh_2013_gemeinderatswahlen_data_sub$abs_AfD <- NA
sh_2013_gemeinderatswahlen_data_sub$abs_PIRATEN <- sh_2013_gemeinderatswahlen_data_sub$PIRATEN
sh_2013_gemeinderatswahlen_data_sub$abs_FDP <- sh_2013_gemeinderatswahlen_data_sub$FDP
sh_2013_gemeinderatswahlen_data_sub$abs_DiePARTEI <- sh_2013_gemeinderatswahlen_data_sub$DiePARTEI
sh_2013_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- sh_2013_gemeinderatswahlen_data_sub$FREIEWÄHLER

sh_2013_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_2013_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_2013_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sh_2013_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- sh_2013_gemeinderatswahlen_data_sub$NPD
sh_2013_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sh_2013_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sh_2013_gemeinderatswahlen_data_sub <- sh_2013_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]
# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_2013_gemeinderatswahlen_data_sub <-
  sh_2013_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sh_2013_gemeinderatswahlen_data_sub$Turnout <- sh_2013_gemeinderatswahlen_data_sub$Wähler /
  sh_2013_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt

###### SH 2008 Gemeinderatswahlen ----
#### Load election data ----

sh_2008_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_2008.xls",
  sheet = "summary"
))

#### Summarize data to fix poor data structure ----
sh_2008_gemeinderatswahlen_data_sub <-
  sh_2008_gemeinderatswahlen_data %>%
  mutate(AGS_processed = paste0("010", substr(Gemeindekennziffer, 1, 5))) %>%
  group_by(Gemeindename) %>%
  summarise(
    Wahlberechtigte = sum(Wahlberechtigteinsgesamt),
    Wähler = sum(Waehler),
    gültigeStimmen = sum(gueltigeStimmen),
    CDU = sum(CDU),
    SPD = sum(SPD),
    Gruene = sum(Gruene),
    FDP = sum(FDP),
    DIELINKE = sum(DIELINKE),
    NPD = sum(NPD),
    AGS_8dig = first(AGS_processed)
  )
sh_2008_gemeinderatswahlen_data_sub <- as.data.table(
  sh_2008_gemeinderatswahlen_data_sub
)

#### Recoding ----
# Creating non-existing variables ----
sh_2008_gemeinderatswahlen_data_sub[, Bundesland := "Schleswig-Holstein"]
sh_2008_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sh_2008_gemeinderatswahlen_data_sub[, election_year := "2008"]
sh_2008_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sh_2008_gemeinderatswahlen_data_sub[, IDIRB := ""]
sh_2008_gemeinderatswahlen_data_sub[, IDBA := ""]


# Renaming existing variables ----
sh_2008_gemeinderatswahlen_data_sub$Gebietsname <- sh_2008_gemeinderatswahlen_data_sub$Gemeindename
sh_2008_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- sh_2008_gemeinderatswahlen_data_sub$Wahlberechtigte
sh_2008_gemeinderatswahlen_data_sub$Wähler <- sh_2008_gemeinderatswahlen_data_sub$Wähler
sh_2008_gemeinderatswahlen_data_sub$GültigeStimmen <- sh_2008_gemeinderatswahlen_data_sub$gültigeStimmen

sh_2008_gemeinderatswahlen_data_sub$abs_CDU <- sh_2008_gemeinderatswahlen_data_sub$CDU
sh_2008_gemeinderatswahlen_data_sub$abs_SPD <- sh_2008_gemeinderatswahlen_data_sub$SPD
sh_2008_gemeinderatswahlen_data_sub$abs_DIELINKE <- sh_2008_gemeinderatswahlen_data_sub$DIELINKE
sh_2008_gemeinderatswahlen_data_sub$abs_GRÜNE <- sh_2008_gemeinderatswahlen_data_sub$Gruene
sh_2008_gemeinderatswahlen_data_sub$abs_AfD <- NA
sh_2008_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sh_2008_gemeinderatswahlen_data_sub$abs_FDP <- sh_2008_gemeinderatswahlen_data_sub$FDP
sh_2008_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sh_2008_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

sh_2008_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_2008_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_2008_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA
sh_2008_gemeinderatswahlen_data_sub$abs_NPD_HEIMAT <- sh_2008_gemeinderatswahlen_data_sub$NPD
sh_2008_gemeinderatswahlen_data_sub$gew_NPD_HEIMAT <- NA
sh_2008_gemeinderatswahlen_data_sub$sitze_NPD_HEIMAT <- NA

# Creating new dataframe with selected vars ----
sh_2008_gemeinderatswahlen_data_sub <- sh_2008_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER,
  abs_NPD_HEIMAT,
  gew_NPD_HEIMAT,
  sitze_NPD_HEIMAT
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_2008_gemeinderatswahlen_data_sub <-
  sh_2008_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))

# Calculating turnout ----
sh_2008_gemeinderatswahlen_data_sub$Turnout <- sh_2008_gemeinderatswahlen_data_sub$Wähler /
  sh_2008_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### SH 2003 Gemeinderatswahlen ----
#### Load election data ----

sh_2003_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_2003.xlsx",
  sheet = "summary"
))
sh_2003_gemeinderatswahlen_data_sub <- sh_2003_gemeinderatswahlen_data

#### Recoding ----
# Creating non-existing variables ----
sh_2003_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sh_2003_gemeinderatswahlen_data_sub[, Bundesland := "Schleswig-Holstein"]
sh_2003_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sh_2003_gemeinderatswahlen_data_sub[, election_year := "2003"]
sh_2003_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sh_2003_gemeinderatswahlen_data_sub[, IDIRB := ""]
sh_2003_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sh_2003_gemeinderatswahlen_data_sub$Gebietsname <- sh_2003_gemeinderatswahlen_data_sub$Gemeindename
sh_2003_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt
)
sh_2003_gemeinderatswahlen_data_sub$Wähler <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$Waehler
)
sh_2003_gemeinderatswahlen_data_sub$GültigeStimmen <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$gueltigeStimmen
)

sh_2003_gemeinderatswahlen_data_sub$abs_CDU <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$CDU
)
sh_2003_gemeinderatswahlen_data_sub$abs_SPD <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$SPD
)
sh_2003_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
sh_2003_gemeinderatswahlen_data_sub$abs_GRÜNE <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$Gruene
)
sh_2003_gemeinderatswahlen_data_sub$abs_AfD <- NA
sh_2003_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sh_2003_gemeinderatswahlen_data_sub$abs_FDP <- as.numeric(
  sh_2003_gemeinderatswahlen_data_sub$FDP
)
sh_2003_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sh_2003_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

sh_2003_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_2003_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_2003_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sh_2003_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Fix AGS ----
sh_2003_gemeinderatswahlen_data_sub <- sh_2003_gemeinderatswahlen_data_sub %>%
  mutate(
    AGS_8dig = paste0("01 0", Gemeindekennziffer)
  ) %>%
  mutate(
    AGS_8dig = str_replace(AGS_8dig, " ", ""),
    AGS_8dig = str_replace(AGS_8dig, " ", "")
  )

# Creating new dataframe with selected vars ----
sh_2003_gemeinderatswahlen_data_sub <- sh_2003_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_2003_gemeinderatswahlen_data_sub <-
  sh_2003_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))


# Calculating turnout ----
sh_2003_gemeinderatswahlen_data_sub$Turnout <- sh_2003_gemeinderatswahlen_data_sub$Wähler /
  sh_2003_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### SH 1998 Gemeinderatswahlen ----
#### Load election data ----

sh_1998_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_1998.xlsx",
  sheet = "summary"
))
sh_1998_gemeinderatswahlen_data_sub <- sh_1998_gemeinderatswahlen_data

#### Recoding ----
# Creating non-existing variables ----
sh_1998_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sh_1998_gemeinderatswahlen_data_sub[, Bundesland := "Schleswig-Holstein"]
sh_1998_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sh_1998_gemeinderatswahlen_data_sub[, election_year := "1998"]
sh_1998_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sh_1998_gemeinderatswahlen_data_sub[, IDIRB := ""]
sh_1998_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sh_1998_gemeinderatswahlen_data_sub$Gebietsname <- sh_1998_gemeinderatswahlen_data_sub$Gemeindename
sh_1998_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt
)
sh_1998_gemeinderatswahlen_data_sub$Wähler <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$Wahler
)
sh_1998_gemeinderatswahlen_data_sub$GültigeStimmen <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$gueltigeStimmen
)

sh_1998_gemeinderatswahlen_data_sub$abs_CDU <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$CDU
)
sh_1998_gemeinderatswahlen_data_sub$abs_SPD <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$SPD
)
sh_1998_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
sh_1998_gemeinderatswahlen_data_sub$abs_GRÜNE <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$Gruene
)
sh_1998_gemeinderatswahlen_data_sub$abs_AfD <- NA
sh_1998_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sh_1998_gemeinderatswahlen_data_sub$abs_FDP <- as.numeric(
  sh_1998_gemeinderatswahlen_data_sub$FDP
)
sh_1998_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sh_1998_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

sh_1998_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_1998_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_1998_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sh_1998_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Fix AGS ----
sh_1998_gemeinderatswahlen_data_sub <- sh_1998_gemeinderatswahlen_data_sub %>%
  mutate(
    AGS_8dig = paste0("01 0", Gemeindekennziffer)
  ) %>%
  mutate(
    AGS_8dig = str_replace(AGS_8dig, " ", ""),
    AGS_8dig = str_replace(AGS_8dig, " ", "")
  )

# Creating new dataframe with selected vars ----
sh_1998_gemeinderatswahlen_data_sub <- sh_1998_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_1998_gemeinderatswahlen_data_sub <-
  sh_1998_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))


# Calculating turnout ----
sh_1998_gemeinderatswahlen_data_sub$Turnout <- sh_1998_gemeinderatswahlen_data_sub$Wähler /
  sh_1998_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


###### SH 1994 Gemeinderatswahlen ----
#### Load election data ----

sh_1994_gemeinderatswahlen_data <- as.data.table(read_excel(
  "raw/schleswig_holstein/sh_1994.xlsx",
  sheet = "summary"
))
sh_1994_gemeinderatswahlen_data_sub <- sh_1994_gemeinderatswahlen_data

#### Recoding ----
# Creating non-existing variables ----
sh_1994_gemeinderatswahlen_data_sub[, AGS_8dig := ""] # 8 digits with leading zero
sh_1994_gemeinderatswahlen_data_sub[, Bundesland := "Schleswig-Holstein"]
sh_1994_gemeinderatswahlen_data_sub[, Gebietsname := ""]
sh_1994_gemeinderatswahlen_data_sub[, election_year := "1994"]
sh_1994_gemeinderatswahlen_data_sub[, election_type := "Kommunalwahlen"]
sh_1994_gemeinderatswahlen_data_sub[, IDIRB := ""]
sh_1994_gemeinderatswahlen_data_sub[, IDBA := ""]

# Renaming existing variables ----
sh_1994_gemeinderatswahlen_data_sub$Gebietsname <- sh_1994_gemeinderatswahlen_data_sub$Gemeindename
sh_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt
)
sh_1994_gemeinderatswahlen_data_sub$Wähler <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$Waehler
)
sh_1994_gemeinderatswahlen_data_sub$GültigeStimmen <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$gueltigeStimmen
)

sh_1994_gemeinderatswahlen_data_sub$abs_CDU <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$CDU
)
sh_1994_gemeinderatswahlen_data_sub$abs_SPD <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$SPD
)
sh_1994_gemeinderatswahlen_data_sub$abs_DIELINKE <- NA
sh_1994_gemeinderatswahlen_data_sub$abs_GRÜNE <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$Gruene
)
sh_1994_gemeinderatswahlen_data_sub$abs_AfD <- NA
sh_1994_gemeinderatswahlen_data_sub$abs_PIRATEN <- NA
sh_1994_gemeinderatswahlen_data_sub$abs_FDP <- as.numeric(
  sh_1994_gemeinderatswahlen_data_sub$FDP
)
sh_1994_gemeinderatswahlen_data_sub$abs_DiePARTEI <- NA
sh_1994_gemeinderatswahlen_data_sub$abs_FREIEWÄHLER <- NA

sh_1994_gemeinderatswahlen_data_sub$gew_CDU <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_SPD <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_DIELINKE <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_GRÜNE <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_AfD <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_PIRATEN <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_FDP <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_DiePARTEI <- NA
sh_1994_gemeinderatswahlen_data_sub$gew_FREIEWÄHLER <- NA

sh_1994_gemeinderatswahlen_data_sub$sitze_CDU <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_SPD <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_DIELINKE <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_GRÜNE <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_AfD <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_PIRATEN <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_FDP <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_DiePARTEI <- NA
sh_1994_gemeinderatswahlen_data_sub$sitze_FREIEWÄHLER <- NA

# Fix AGS ----
sh_1994_gemeinderatswahlen_data_sub <- sh_1994_gemeinderatswahlen_data_sub %>%
  mutate(
    AGS_8dig = paste0("01 0", Gemeindekennziffer)
  ) %>%
  mutate(
    AGS_8dig = str_replace(AGS_8dig, " ", ""),
    AGS_8dig = str_replace(AGS_8dig, " ", "")
  )

# Creating new dataframe with selected vars ----
sh_1994_gemeinderatswahlen_data_sub <- sh_1994_gemeinderatswahlen_data_sub[, .(
  AGS_8dig,
  Bundesland,
  Gebietsname,
  election_year,
  election_type,
  IDIRB,
  IDBA,
  Wahlberechtigteinsgesamt,
  Wähler,
  GültigeStimmen,
  abs_CDU,
  abs_SPD,
  abs_DIELINKE,
  abs_GRÜNE,
  abs_AfD,
  abs_PIRATEN,
  abs_FDP,
  abs_DiePARTEI,
  abs_FREIEWÄHLER,
  gew_CDU,
  gew_SPD,
  gew_DIELINKE,
  gew_GRÜNE,
  gew_AfD,
  gew_PIRATEN,
  gew_FDP,
  gew_DiePARTEI,
  gew_FREIEWÄHLER,
  sitze_CDU,
  sitze_SPD,
  sitze_DIELINKE,
  sitze_GRÜNE,
  sitze_AfD,
  sitze_PIRATEN,
  sitze_FDP,
  sitze_DiePARTEI,
  sitze_FREIEWÄHLER
)]

# Calculating vote shares ----
# https://stackoverflow.com/questions/45947787/create-new-variables-with-mutate-at-while-keeping-the-original-ones

sh_1994_gemeinderatswahlen_data_sub <-
  sh_1994_gemeinderatswahlen_data_sub %>%
  mutate_at(
    vars(contains('abs')),
    .funs = list(XXX = ~ . / as.numeric(GültigeStimmen))
  ) %>%
  rename_at(
    vars(matches("abs") & matches("X")),
    list(~ paste(sub("abs_", "prop_", .), sep = "_"))
  ) %>%
  rename_at(vars(matches("_XXX")), list(~ paste(sub("_XXX", "", .), sep = "")))


# Calculating turnout ----
sh_1994_gemeinderatswahlen_data_sub$Turnout <- sh_1994_gemeinderatswahlen_data_sub$Wähler /
  sh_1994_gemeinderatswahlen_data_sub$Wahlberechtigteinsgesamt


####### Merge files and save overall output for SH ----
# Merge (fill = TRUE: only the 2008 and 2013 files name the NPD)
sh_kommunalwahlen <- rbindlist(list(
  sh_1994_gemeinderatswahlen_data_sub,
  sh_1998_gemeinderatswahlen_data_sub,
  sh_2003_gemeinderatswahlen_data_sub,
  sh_2008_gemeinderatswahlen_data_sub,
  sh_2013_gemeinderatswahlen_data_sub,
  sh_2018_gemeinderatswahlen_data_sub,
  sh_2023_gemeinderatswahlen_data_sub
), use.names = TRUE, fill = TRUE)

# Replace - with NA
sh_kommunalwahlen[sh_kommunalwahlen == "-"] <- NA

# Fix AGS
sh_kommunalwahlen$AGS_8dig <- stri_pad_left(sh_kommunalwahlen$AGS_8dig, 8, 0)

# 1994-2013: outside the four kreisfreie Städte these are KREISWAHL results.
# Statistikamt Nord published per-Gemeinde votes for 1994-2013 only for the
# "Gemeindewahl in den kreisfreien Städten und Kreiswahl in den Kreisen" (the
# 1994 report says so: its Gemeinde lines show Kreiswahl votes and Gemeindewahl
# seats); the Gemeindewahl in the kreisangehörigen Gemeinden appears only as
# seats. The files read above are those Kreiswahl tables: the 2008 file's own
# Datei-Information names DatenK2008Wb.xls as the Kreiswahl, the 2013 file is
# byte-identical to the county pipeline's Kreistag file, and 1998/2003 equal
# the Kreiswahl polling-district sums and the Kreiswahl report. Published as
# Gemeindewahl until 2026-09 (shares identical to county_elec_* in ~1,100
# Gemeinden per year). The same figures remain in county_elec_* under their
# own name; they are dropped here for good. The Gemeindewahl votes do not exist
# at Statistikamt Nord: asked in 2025 (reply 25.03.2025), it sent 1998/2003
# "Gemeindewahl" files that hold only the seat distribution, said the 2013
# Gemeindewahl was not recorded, and has earlier years on paper only; the
# published GERDA article (Scientific Data 2025) says the same. Do not request
# them again. The kreisfreie Städte's rows are their Ratsversammlung
# (Gemeindewahl) results and stay.
sh_krfr <- c("01001000", "01002000", "01003000", "01004000")
sh_kreiswahl_rows <- as.integer(sh_kommunalwahlen$election_year) <= 2013 &
  !sh_kommunalwahlen$AGS_8dig %in% sh_krfr
stopifnot(
  sum(!sh_kreiswahl_rows & as.integer(sh_kommunalwahlen$election_year) <= 2013) == 4 * 5,
  sum(sh_kreiswahl_rows) > 5000
)
cat("SH: dropping", sum(sh_kreiswahl_rows),
    "Kreiswahl rows (kreisangehörige Gemeinden 1994-2013)\n")
sh_kommunalwahlen <- sh_kommunalwahlen[!sh_kreiswahl_rows, ]

###### SH 1974-1990 Gemeindewahlen, kreisfreie Städte ----
# The Landesamt's volumes of 1974-1990 (transcribed for GERDA, December
# 2026) print, inside a Kreis, council seats next to Kreiswahl votes, as the
# files of 1994-2013 do. By the rule above, only the four kreisfreie Städte'
# Ratsversammlung results enter (votes and seats); the Kreiswahl votes are in
# county_elec_unharm and the seats of the other Gemeinden are not published
# (no votes). Reading, checks and caveats: historical_councils_1969_1990.R and
# raw/schleswig_holstein/historical_1974_1990/README.md.
source(here::here("code/municipality_elections/historical_councils_1969_1990.R"))
sh_hist_gemeindewahlen_data_sub <- hist_sh_municipal()
stopifnot(all(sh_hist_gemeindewahlen_data_sub$AGS_8dig %in% sh_krfr))
sh_kommunalwahlen <- rbindlist(list(sh_kommunalwahlen, sh_hist_gemeindewahlen_data_sub),
                               use.names = TRUE, fill = TRUE)

# Save
#write_csv(sh_kommunalwahlen, "processed/sh_kommunalwahlen.csv")

# ----
# ----
# ----
########## MERGE FINAL FILES ----

# Merge ----
kommunalwahlen_merge <- rbindlist(
  list(
    baden_wuerttemberg_kommunalwahlen,
    bayern_kommunalwahlen,
    berlin_kommunalwahlen,
    brandenburg_kommunalwahlen,
    bremen_overall_buergerschaftswahl_data_sub,
    hamburg_kommunalwahlen,
    hessen_kommunalwahlen,
    mecklenburg_vorpommern_kommunalwahlen,
    niedersachsen_kommunalwahlen,
    nrw_kommunalwahlen,
    rlp_kommunalwahlen,
    saarland_kommunalwahlen_data_sub,
    sachsen_anhalt_kommunalwahlen,
    sachsen_kommunalwahlen,
    sh_kommunalwahlen,
    thueringen_kommunalwahlen
  ),
  fill = TRUE
)

# Fix AGS ----
kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(
    AGS_8dig = if_else(
      str_length(AGS_8dig) == 7,
      str_pad(AGS_8dig, width = 8, side = "left", pad = "0"),
      AGS_8dig
    )
  ) %>%
  filter(!str_length(AGS_8dig) %in% c(10, 4)) %>%
  mutate(AGS_8dig = if_else(AGS_8dig == "04", "04011000", AGS_8dig)) %>%
  filter(!is.na(AGS_8dig))


# Majority-vote rule ----
# In a Gemeinde that elects its council by Mehrheitswahl (no or only one
# admissible list), voters pick individual candidates. A party label on a
# candidate is not a party list, so party shares and seats are not defined
# there: every named party's votes, shares and seats are set to NA, and `other`
# holds the whole vote. Rheinland-Pfalz and Thüringen 2024 always worked this
# way; until October 2026 Thüringen 1994-2019 credited the candidates' party
# labels to the parties (e.g. Büttstedt 2019 "CDU 94.8 %").
# flag_majority_vote: 1 = Mehrheitswahl, 0 = list election, NA = the source
# does not say (every state except Thüringen and Rheinland-Pfalz).
mw_parties <- c(
  "CDU", "SPD", "DIELINKE", "GRÜNE", "AfD", "PIRATEN", "FDP", "DiePARTEI",
  "FREIEWÄHLER", "BSW", "NPD_HEIMAT", "FREIE_SACHSEN", "III_WEG"
)
mw_cols <- intersect(
  as.vector(outer(c("abs_", "gew_", "sitze_", "prop_"), mw_parties, paste0)),
  names(kommunalwahlen_merge)
)
mw_rows <- which(kommunalwahlen_merge$flag_majority_vote %in% 1L)
stopifnot(length(mw_rows) > 0)
for (cc in mw_cols) set(kommunalwahlen_merge, i = mw_rows, j = cc, value = NA)

# Change FW and remainder category ----
kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(across(starts_with("abs_"), ~ as.numeric(.x))) %>%
  rowwise %>%
  mutate(
    abs_OTHER = (GültigeStimmen -
      sum(
        abs_CDU,
        abs_SPD,
        abs_DIELINKE,
        abs_GRÜNE,
        abs_AfD,
        abs_PIRATEN,
        abs_FDP,
        abs_DiePARTEI,
        abs_FREIEWÄHLER,
        abs_BSW,
        abs_NPD_HEIMAT,
        abs_FREIE_SACHSEN,
        abs_III_WEG,
        na.rm = T
      )),
    prop_OTHER = (1 -
      sum(
        prop_CDU,
        prop_SPD,
        prop_DIELINKE,
        prop_GRÜNE,
        prop_AfD,
        prop_PIRATEN,
        prop_FDP,
        prop_DiePARTEI,
        prop_FREIEWÄHLER,
        prop_BSW,
        prop_NPD_HEIMAT,
        prop_FREIE_SACHSEN,
        prop_III_WEG,
        na.rm = T
      ))
  ) %>%
  dplyr::select(
    AGS_8dig:GültigeStimmen,
    flag_majority_vote,
    starts_with('abs_') & !matches('^abs_OTHER$'),
    abs_OTHER,
    starts_with('gew_') & !matches('^gew_OTHER$'),
    starts_with('sitze_') & !matches('^sitze_OTHER$'),
    starts_with('prop_') & !matches('^prop_OTHER$'),
    prop_OTHER,
    Turnout,
    any_of("sa_date"),
    -contains('gemeinsame_wahlvorschläge'),
    -contains('wählergruppen')
  ) %>%
  ungroup()

# Change vote_share to NA where == 0, create indicator variables to show where this is the case ----
kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(
    replaced_0_with_NA_CDU = case_when(
      abs_CDU == 0 ~ 1,
      abs_CDU != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_SPD = case_when(
      abs_SPD == 0 ~ 1,
      abs_SPD != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_DIELINKE = case_when(
      abs_DIELINKE == 0 ~ 1,
      abs_DIELINKE != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_GRÜNE = case_when(
      abs_GRÜNE == 0 ~ 1,
      abs_GRÜNE != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_AfD = case_when(
      abs_AfD == 0 ~ 1,
      abs_AfD != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_PIRATEN = case_when(
      abs_PIRATEN == 0 ~ 1,
      abs_PIRATEN != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_FDP = case_when(
      abs_FDP == 0 ~ 1,
      abs_FDP != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_DiePARTEI = case_when(
      abs_DiePARTEI == 0 ~ 1,
      abs_DiePARTEI != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_FDP = case_when(
      abs_FDP == 0 ~ 1,
      abs_FDP != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_FREIEWÄHLER = case_when(
      abs_FREIEWÄHLER == 0 ~ 1,
      abs_FREIEWÄHLER != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_BSW = case_when(
      abs_BSW == 0 ~ 1,
      abs_BSW != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_NPD_HEIMAT = case_when(
      abs_NPD_HEIMAT == 0 ~ 1,
      abs_NPD_HEIMAT != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_FREIE_SACHSEN = case_when(
      abs_FREIE_SACHSEN == 0 ~ 1,
      abs_FREIE_SACHSEN != 0 ~ 0,
      TRUE ~ 0
    ),
    replaced_0_with_NA_III_WEG = case_when(
      abs_III_WEG == 0 ~ 1,
      abs_III_WEG != 0 ~ 0,
      TRUE ~ 0
    )
  )

kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(
    abs_CDU = ifelse(replaced_0_with_NA_CDU == 1, NA, abs_CDU),
    prop_CDU = ifelse(replaced_0_with_NA_CDU == 1, NA, prop_CDU),
    abs_SPD = ifelse(replaced_0_with_NA_SPD == 1, NA, abs_SPD),
    prop_SPD = ifelse(replaced_0_with_NA_SPD == 1, NA, prop_SPD),
    abs_DIELINKE = ifelse(replaced_0_with_NA_DIELINKE == 1, NA, abs_DIELINKE),
    prop_DIELINKE = ifelse(replaced_0_with_NA_DIELINKE == 1, NA, prop_DIELINKE),
    abs_GRÜNE = ifelse(replaced_0_with_NA_GRÜNE == 1, NA, abs_GRÜNE),
    prop_GRÜNE = ifelse(replaced_0_with_NA_GRÜNE == 1, NA, prop_GRÜNE),
    abs_AfD = ifelse(replaced_0_with_NA_AfD == 1, NA, abs_AfD),
    prop_AfD = ifelse(replaced_0_with_NA_AfD == 1, NA, prop_AfD),
    abs_PIRATEN = ifelse(replaced_0_with_NA_PIRATEN == 1, NA, abs_PIRATEN),
    prop_PIRATEN = ifelse(replaced_0_with_NA_PIRATEN == 1, NA, prop_PIRATEN),
    abs_FDP = ifelse(replaced_0_with_NA_FDP == 1, NA, abs_FDP),
    prop_FDP = ifelse(replaced_0_with_NA_FDP == 1, NA, prop_FDP),
    abs_DiePARTEI = ifelse(
      replaced_0_with_NA_DiePARTEI == 1,
      NA,
      abs_DiePARTEI
    ),
    prop_DiePARTEI = ifelse(
      replaced_0_with_NA_DiePARTEI == 1,
      NA,
      prop_DiePARTEI
    ),
    abs_FREIEWÄHLER = ifelse(
      replaced_0_with_NA_FREIEWÄHLER == 1,
      NA,
      abs_FREIEWÄHLER
    ),
    prop_FREIEWÄHLER = ifelse(
      replaced_0_with_NA_FREIEWÄHLER == 1,
      NA,
      prop_FREIEWÄHLER
    ),
    abs_BSW = ifelse(
      replaced_0_with_NA_BSW == 1,
      NA,
      abs_BSW
    ),
    prop_BSW = ifelse(
      replaced_0_with_NA_BSW == 1,
      NA,
      prop_BSW
    ),
    abs_NPD_HEIMAT = ifelse(replaced_0_with_NA_NPD_HEIMAT == 1, NA, abs_NPD_HEIMAT),
    prop_NPD_HEIMAT = ifelse(replaced_0_with_NA_NPD_HEIMAT == 1, NA, prop_NPD_HEIMAT),
    abs_FREIE_SACHSEN = ifelse(replaced_0_with_NA_FREIE_SACHSEN == 1, NA, abs_FREIE_SACHSEN),
    prop_FREIE_SACHSEN = ifelse(replaced_0_with_NA_FREIE_SACHSEN == 1, NA, prop_FREIE_SACHSEN),
    abs_III_WEG = ifelse(replaced_0_with_NA_III_WEG == 1, NA, abs_III_WEG),
    prop_III_WEG = ifelse(replaced_0_with_NA_III_WEG == 1, NA, prop_III_WEG)
  )

kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(
    prop_CDU = ifelse(abs_CDU == 0, NA, prop_CDU),
    prop_SPD = ifelse(abs_SPD == 0, NA, prop_SPD),
    prop_DIELINKE = ifelse(abs_DIELINKE == 0, NA, prop_DIELINKE),
    prop_GRÜNE = ifelse(abs_GRÜNE == 0, NA, prop_GRÜNE),
    prop_AfD = ifelse(abs_AfD == 0, NA, prop_AfD),
    prop_PIRATEN = ifelse(abs_PIRATEN == 0, NA, prop_PIRATEN),
    prop_FDP = ifelse(abs_FDP == 0, NA, prop_FDP),
    prop_DiePARTEI = ifelse(abs_DiePARTEI == 0, NA, prop_DiePARTEI),
    prop_FREIEWÄHLER = ifelse(abs_FREIEWÄHLER == 0, NA, prop_FREIEWÄHLER),
    prop_BSW = ifelse(abs_BSW == 0, NA, prop_BSW),
    prop_NPD_HEIMAT = ifelse(abs_NPD_HEIMAT == 0, NA, prop_NPD_HEIMAT),
    prop_FREIE_SACHSEN = ifelse(abs_FREIE_SACHSEN == 0, NA, prop_FREIE_SACHSEN),
    prop_III_WEG = ifelse(abs_III_WEG == 0, NA, prop_III_WEG)
  )

# Fix prop_other ----
kommunalwahlen_merge <- kommunalwahlen_merge %>%
  mutate(
    prop_OTHER = ifelse(prop_OTHER < 0, 0, prop_OTHER)
  )

# Transform some variables for congruence reasons -------------------------

kommunalwahlen_merge <- kommunalwahlen_merge |>
  rename(
    ags = AGS_8dig,
    state = Bundesland,
    ags_name = Gebietsname,
    eligible_voters = Wahlberechtigteinsgesamt,
    number_voters = Wähler,
    valid_votes = GültigeStimmen,
    turnout = Turnout
  ) |>
  select(-IDIRB, -IDBA) |>
  mutate(
    turnout = as.numeric(turnout),
    eligible_voters = as.numeric(eligible_voters),
    sitze_CDU = as.numeric(sitze_CDU),
    sitze_SPD = as.numeric(sitze_SPD),
    sitze_GRÜNE = as.numeric(sitze_GRÜNE),
    sitze_FDP = as.numeric(sitze_FDP),
    sitze_DIELINKE = as.numeric(sitze_DIELINKE),
    sitze_AfD = as.numeric(sitze_AfD),
    sitze_PIRATEN = as.numeric(sitze_PIRATEN),
    sitze_DiePARTEI = as.numeric(sitze_DiePARTEI),
    sitze_FREIEWÄHLER = as.numeric(sitze_FREIEWÄHLER),
    sitze_BSW = as.numeric(sitze_BSW),
    sitze_NPD_HEIMAT = as.numeric(sitze_NPD_HEIMAT),
    sitze_FREIE_SACHSEN = as.numeric(sitze_FREIE_SACHSEN),
    sitze_III_WEG = as.numeric(sitze_III_WEG)
  )


kommunalwahlen_merge <- kommunalwahlen_merge |>
  # change column names that start with sitze_ to seats_
  rename_with(~ str_replace(., "sitze_", "seats_"), starts_with("sitze_")) |>
  rename_with(~ str_replace(., "gew_", "weighted_"), starts_with("gew_")) |>
  # all variable names to lower
  rename_with(tolower, everything())

glimpse(kommunalwahlen_merge)

# Add election dates ------------------------------------------------

# output file containing combinations of state_name and election_year
# file is then used to scrap election_year from google searches
# see code/municipality_elections/other/01_scrap_municipal_elections_dates.ipynb for details

kommunalwahlen_merge |>
  distinct(state, election_year) |>
  # just developing acronyms
  mutate(
    state = case_when(
      state == "RLP" ~ "Rhineland-Palatinate",
      state == "NRW" ~ "North Rhine-Westphalia",
      .default = state
    )
  ) |>
  write_csv(
    file = here::here(
      "data/municipal_elections/processed/municipal_elections_combinations.csv"
    )
  )

## import it back with the election dates, fix two missing values, and join it back to original data
election_dates <- data.table::fread(here::here(
  "data/municipal_elections/processed/municipal_elections_dates.csv"
)) |>
  mutate(
    year = as.character(year),
    extracted_date = lubridate::parse_date_time(
      ifelse(extracted_date == "NULL", NA, extracted_date),
      orders = c("mdy", "ymd")
    ),
    # reverting back to previous state names to match the original data
    state = case_when(
      state == "Rhineland-Palatinate" ~ "RLP",
      state == "North Rhine-Westphalia" ~ "NRW",
      .default = state
    )
  ) |>
  rename(election_year = year, election_date = extracted_date)

# check if there are missing values for election dates
if (election_dates |> filter(is.na(election_date)) |> nrow() > 0) {
  message("There are missing values in the election dates.")
  print(election_dates |> filter(is.na(election_date)))
} else {
  message("No missing values in the election dates.")
}

# there are two, for Sachsen-Anhalt in 2005 and 2006

kommunalwahlen_merge <- kommunalwahlen_merge |>
  left_join(election_dates, by = c("state", "election_year")) |>
  relocate(election_date, .after = election_year)

# Sachsen-Anhalt 2024: the source dates every Gemeinde itself (VG Vorharz voted
# on 15.09.2024, not with the rest on 09.06.2024), so it overrides the
# one-date-per-state-year table.
sa_2024_dates_join <- sa_2024_dates |>
  transmute(
    ags = AGS_8dig, state = "Sachsen-Anhalt", election_year = "2024",
    sa_2024_date = as.POSIXct(sa_2024_date, tz = "UTC")
  )
kommunalwahlen_merge <- kommunalwahlen_merge |>
  left_join(sa_2024_dates_join, by = c("ags", "state", "election_year")) |>
  mutate(election_date = if_else(!is.na(sa_2024_date), sa_2024_date, election_date)) |>
  select(-sa_2024_date)
stopifnot(sum(kommunalwahlen_merge$state == "Sachsen-Anhalt" &
              kommunalwahlen_merge$election_year == "2024" &
              format(kommunalwahlen_merge$election_date, "%Y-%m-%d") == "2024-09-15") == 7)

# Sachsen-Anhalt 2001-2015: the source's own date per row (sa_date, set in the
# Sachsen-Anhalt blocks) replaces the one-date-per-state-year table.
stopifnot(all(is.na(kommunalwahlen_merge$sa_date) |
                kommunalwahlen_merge$state == "Sachsen-Anhalt"),
          all(substr(kommunalwahlen_merge$sa_date, 1, 4) ==
                kommunalwahlen_merge$election_year, na.rm = TRUE))
kommunalwahlen_merge <- kommunalwahlen_merge |>
  mutate(election_date = if_else(
    !is.na(sa_date), as.POSIXct(sa_date, tz = "UTC"), election_date
  )) |>
  select(-sa_date)
stopifnot(!anyNA(kommunalwahlen_merge$election_date[kommunalwahlen_merge$state == "Sachsen-Anhalt"]))

# One label per kind of election. The state blocks wrote whatever their source
# said ("Kommunalwahlen", "kommunalwahlen", "Kommunalwahl", "Gemeinderatswahlen",
# and "Kreiswahlen" for the 25 Bavarian kreisfreie Städte of 1990, whose
# Stadtrat election is a Gemeindewahl). The city-states keep their own election.
kommunalwahlen_merge <- kommunalwahlen_merge |>
  mutate(election_type = case_when(
    election_type %in% c("Kommunalwahlen", "kommunalwahlen", "Kommunalwahl",
                         "Gemeinderatswahlen", "Kreiswahlen") ~ "Gemeinderatswahl",
    election_type == "Buergerschaftswahl (Gesamtstimmen Landesliste)" ~
      "Bürgerschaftswahl (Gesamtstimmen Landesliste)",
    election_type %in% c("Bürgerschaftswahl", "Abgeordnetenhauswahl (Zweitstimmen)") ~
      election_type,
    .default = NA_character_
  ))
stopifnot(!anyNA(kommunalwahlen_merge$election_type))

# German elections are held on Sundays. The date table carried two weekday
# typos until 2026-09 (Niedersachsen 1981 as 29.09., Sachsen-Anhalt 2024 as
# 11.06. -- both Tuesdays).
not_sunday <- kommunalwahlen_merge |>
  filter(!is.na(election_date), format(election_date, "%u") != "7") |>
  distinct(state, election_year, election_date)
if (nrow(not_sunday) > 0) print(not_sunday)
stopifnot(nrow(not_sunday) == 0)


# Reduce to prop_ only ----------------------------------------------------

kommunalwahlen_merge <- kommunalwahlen_merge |>
  select(
    ags,
    ags_name,
    state,
    election_year,
    election_date,
    election_type,
    eligible_voters,
    number_voters,
    valid_votes,
    turnout,
    starts_with("prop_"),
    starts_with("seats_"),
    starts_with("replaced"),
    flag_majority_vote
  )

glimpse(kommunalwahlen_merge)

# change names
kommunalwahlen_merge <- kommunalwahlen_merge |>
  rename_with(~ str_replace(., "prop_", ""), starts_with("prop_")) |>
  rename_with(~ str_replace(., "cdu", "cdu_csu")) |>
  rename_with(~ str_replace(., "diepartei", "die_partei")) |>
  rename_with(~ str_replace(., "freiewähler", "freie_wahler")) |>
  rename_with(~ str_replace(., "grüne", "gruene")) |>
  rename_with(~ str_replace(., "dielinke", "linke_pds")) |>
  # the far-right columns are appended by the fill = TRUE merges; keep every
  # party block in one order, ending with other
  relocate(npd_heimat, freie_sachsen, iii_weg, .after = bsw) |>
  relocate(seats_npd_heimat, seats_freie_sachsen, seats_iii_weg, .after = seats_bsw) |>
  relocate(
    replaced_0_with_na_npd_heimat, replaced_0_with_na_freie_sachsen,
    replaced_0_with_na_iii_weg, .after = replaced_0_with_na_bsw
  )

# Sort ----------------------------------------------------
kommunalwahlen_merge <- kommunalwahlen_merge %>%
  arrange(
    state,
    election_year,
    election_date,
    election_type,
    ags,
    ags_name,
    eligible_voters,
    number_voters,
    valid_votes,
    turnout,
    cdu_csu,
    spd,
    linke_pds,
    gruene,
    afd,
    piraten,
    fdp,
    die_partei,
    freie_wahler,
    bsw,
    other,
    across(starts_with('replaced'))
  )


# Ensure consistent types ----
state_name_to_code <- c(
  "Baden-Wuerttemberg" = "08", "Bayern" = "09", "Berlin" = "11",
  "Brandenburg" = "12", "Bremen" = "04", "Hamburg" = "02",
  "Hessen" = "06", "Mecklenburg-Vorpommern" = "13", "Niedersachsen" = "03",
  "NRW" = "05", "RLP" = "07", "Saarland" = "10",
  "Sachsen" = "14", "Sachsen-Anhalt" = "15", "Schleswig-Holstein" = "01",
  "Thueringen" = "16"
)
kommunalwahlen_merge <- kommunalwahlen_merge |>
  mutate(
    state = state_name_to_code[state],
    election_year = as.integer(election_year)
  )

# Voter counts corrected or withheld (October 2026) ---------------------
# In 15 rows the source's voter count is too low: the valid votes exceed three
# times the voters, though every voter has three votes. Mostly the postal
# voters were left out of the count while their votes were kept, so the votes
# and party shares are right. Where an official document gives the correct
# count it is used; otherwise number_voters and turnout are withheld (NA).
# Each row is pinned on the published counts, so a corrected source stops the
# run. Rows and evidence: data/municipal_elections/metadata/voter_count_corrections.csv
voter_fix <- data.table::fread(
  here::here("data/municipal_elections/metadata/voter_count_corrections.csv"),
  colClasses = list(character = "ags")
)
for (i in seq_len(nrow(voter_fix))) {
  r <- which(kommunalwahlen_merge$ags == voter_fix$ags[i] &
               kommunalwahlen_merge$election_year == voter_fix$election_year[i])
  stopifnot(
    length(r) == 1,
    kommunalwahlen_merge$number_voters[r] == voter_fix$published_voters[i],
    kommunalwahlen_merge$valid_votes[r] == voter_fix$published_valid[i]
  )
  kommunalwahlen_merge$number_voters[r] <- voter_fix$corrected_voters[i]
  kommunalwahlen_merge$turnout[r] <-
    voter_fix$corrected_voters[i] / kommunalwahlen_merge$eligible_voters[r]
}

# Bayern: party seats 1996-2020 (December 2026) --------------------------
# The Landesamt's party table (bayern_all_parties_copy.xlsx) has weighted votes
# (gew_) and seats (sitze_) of eight parties for every Gemeinde and election;
# the yearly vote files used above have no seats. A party that stood but won no
# seat has an empty seat cell there and gets 0; a party that did not stand
# stays NA. Every cell is checked on its votes, so a seat cannot land on the
# wrong Gemeinde or party. The 2020 seats equal those of the Landesamt's report
# B7361C (checked in 04_municipal_lists_by_2020.R). Die PARTEI and DIE FRANKEN
# are not in the table: like their votes, their seats are not shown.
by_tab <- as.data.frame(suppressMessages(read_excel(
  "raw/bayern/bayern_all_parties_copy.xlsx", sheet = "master", col_types = "text"
)))
by_tab <- by_tab[!grepl("444$", by_tab$AGS), ]         # gemeindefreie Gebiete
by_tab$ags <- paste0("0", by_tab$AGS, ifelse(nchar(by_tab$AGS) == 4, "000", ""))
# Two Gemeinden named Holzheim carry the code of the one in Landkreis
# Dillingen. The second stands in the block of Landkreis Neu-Ulm: 09775126.
by_holz <- which(by_tab$ags == "09773140")
stopifnot(length(by_holz) == 2, by_tab$GEMEINDE[by_holz] == "Holzheim",
          substr(by_tab$ags[by_holz[2] + c(-1, 1)], 1, 5) == "09775")
by_tab$ags[by_holz[2]] <- "09775126"
by_party <- c(cdu_csu = "CSU", spd = "SPD", linke_pds = "DIELINKE", gruene = "GRUENE",
              afd = "AfD", piraten = "PIRATEN", fdp = "FDP", freie_wahler = "FREIEWAEHLER")
for (y in c(1996, 2002, 2008, 2014, 2020)) {
  r <- which(kommunalwahlen_merge$state == "09" & kommunalwahlen_merge$election_year == y)
  i <- match(kommunalwahlen_merge$ags[r], by_tab$ags)
  stopifnot(length(r) == 2056, !anyNA(i), !anyDuplicated(i))
  for (p in names(by_party)) {
    votes <- as.numeric(by_tab[[paste("gew", by_party[[p]], y, sep = "_")]][i])
    seats <- as.numeric(by_tab[[paste("sitze", by_party[[p]], y, sep = "_")]][i])
    share <- kommunalwahlen_merge[[p]][r]
    valid <- kommunalwahlen_merge$valid_votes[r]
    col <- paste0("seats_", p)
    stopifnot(
      is.na(votes) == is.na(share),                    # same parties stood
      abs(votes - share * valid) < 1.01 | is.na(votes),   # with the same votes
      is.na(seats) | !is.na(votes),
      is.na(seats) | (seats > 0 & seats == round(seats)),
      all(is.na(kommunalwahlen_merge[[col]][r]))       # nothing overwritten
    )
    kommunalwahlen_merge[[col]][r] <- ifelse(!is.na(votes) & is.na(seats), 0, seats)
  }
}

# Council size: seats_total (November 2026) ------------------------------
# The party seat columns cover the named parties only, so they do not add up
# to the council. seats_total is the number of council seats filled at the
# election (excluding the mayor), one value per Gemeinde-election, from
# data/municipal_elections/processed/council_seats_total.csv. That table is
# built by code/municipality_elections/00_council_seats_total.py from GERDA's
# own raw files and from statistical-office files contributed in November
# 2026; seats_total_source names the source document (one row per source in
# data/municipal_elections/metadata/council_seats_sources.csv). Where both
# give a total, GERDA's own raw file is used.
# Key: (ags, election_year) outside Sachsen-Anhalt, where it is unique, and
# (ags, election_date) in Sachsen-Anhalt, where 34 codes held two council
# elections in 2009 (07.06.2009 and, enlarged, later in the year). The
# table's election_date is filled for Sachsen-Anhalt rows only.
seats_tot <- data.table::fread(
  here::here("data/municipal_elections/processed/council_seats_total.csv"),
  colClasses = list(character = c("ags", "election_date", "seats_total_source"))
)
seats_tot[is.na(election_date), election_date := ""]
stopifnot(
  !anyDuplicated(seats_tot[, .(ags, election_year, election_date)]),
  all(nchar(seats_tot$ags) == 8),
  all(seats_tot$seats_total > 0),
  all((substr(seats_tot$ags, 1, 2) == "15") == (seats_tot$election_date != ""))
)
seats_src <- data.table::fread(
  here::here("data/municipal_elections/metadata/council_seats_sources.csv")
)
stopifnot(all(seats_tot$seats_total_source %in% seats_src$source_id))
kommunalwahlen_merge <- kommunalwahlen_merge |>
  mutate(seats_date_key = if_else(state == "15", format(election_date, "%Y-%m-%d"), ""))
stopifnot(
  !anyNA(kommunalwahlen_merge$seats_date_key),
  !anyDuplicated(with(kommunalwahlen_merge, paste(ags, election_year, seats_date_key)))
)
seats_join <- seats_tot |>
  transmute(ags, election_year = as.integer(election_year), seats_date_key = election_date,
            seats_total = as.numeric(seats_total), seats_total_source)
# A Sachsen-Anhalt value must not miss its row because the dates differ.
seats_date_miss <- seats_join |>
  filter(substr(ags, 1, 2) == "15") |>
  anti_join(kommunalwahlen_merge, by = c("ags", "election_year", "seats_date_key")) |>
  semi_join(kommunalwahlen_merge, by = c("ags", "election_year"))
if (nrow(seats_date_miss) > 0) print(seats_date_miss)
stopifnot(nrow(seats_date_miss) == 0)
n_before <- nrow(kommunalwahlen_merge)
kommunalwahlen_merge <- kommunalwahlen_merge |>
  left_join(seats_join, by = c("ags", "election_year", "seats_date_key")) |>
  select(-seats_date_key)
stopifnot(nrow(kommunalwahlen_merge) == n_before)
# A council cannot be smaller than the seats of the named parties.
named_party_seats <- kommunalwahlen_merge |>
  select(starts_with("seats_"), -seats_total, -seats_total_source) |>
  as.matrix() |>
  rowSums(na.rm = TRUE)
stopifnot(with(kommunalwahlen_merge, all(is.na(seats_total) | seats_total >= named_party_seats)))
message("seats_total filled: ", sum(!is.na(kommunalwahlen_merge$seats_total)), " of ",
        nrow(kommunalwahlen_merge), " rows")
print(kommunalwahlen_merge |>
        group_by(state) |>
        summarise(rows = n(), with_seats_total = sum(!is.na(seats_total))), n = 20)
kommunalwahlen_merge <- kommunalwahlen_merge |>
  relocate(seats_total, seats_total_source, .after = seats_iii_weg)

# Add state_name and relocate metadata to the front ---------------------
kommunalwahlen_merge <- kommunalwahlen_merge |>
  mutate(state_name = haschaR::state_id_to_names(substr(as.character(ags), 1, 2))) |>
  dplyr::relocate(dplyr::any_of(c(
    "ags", "election_year", "election_date",
    "ags_name", "state_name", "state"
  )))

# Save ----

# ---------------------------------------------------------------------------
# force_utf8(): make every character column valid UTF-8 before publishing
# ---------------------------------------------------------------------------
# Some sources are Latin-1 and R carries their strings with a declared "latin1"
# encoding. R itself renders those correctly, so nothing looks wrong in the
# session or the .rds — but fwrite writes the raw bytes, which leaves the
# published CSV mixed-encoding and not valid UTF-8. Anything reading it as UTF-8
# (pandas, csv.reader, the website's dashboard generator) then fails outright on
# names like München, Altötting or Hanse- und Universitätsstadt Rostock.
# Normalise at the write point so this cannot depend on which source a row
# came from.
force_utf8 <- function(df) {
  chr <- names(df)[vapply(df, is.character, logical(1))]
  for (cc in chr) df[[cc]] <- enc2utf8(df[[cc]])
  bad <- vapply(chr, function(cc) sum(!validUTF8(df[[cc]]), na.rm = TRUE), integer(1))
  if (any(bad > 0)) {
    stop("Non-UTF-8 strings remain after conversion in: ",
         paste(names(bad)[bad > 0], collapse = ", "))
  }
  df
}

kommunalwahlen_merge <- force_utf8(kommunalwahlen_merge)

write_rds(
  kommunalwahlen_merge,
  file = here::here("data/municipal_elections/final/municipal_unharm.rds"), compress = "gz"
)
fwrite(
  kommunalwahlen_merge,
  file = here::here("data/municipal_elections/final/municipal_unharm.csv")
)

# View(kommunalwahlen_merge)

#kommunalwahlen_merge <- read_rds(file=here::here("data/municipal_elections/final/municipal_unharm.rds"))

# inspect -----------------------------------------------------------------

glimpse(kommunalwahlen_merge)

test <- kommunalwahlen_merge %>%
  filter(ags == "07133080", election_year == "2019")


# check number of munis in schleswig holstein per year

kommunalwahlen_merge %>%
  filter(state == "Schleswig-Holstein") %>%
  group_by(election_year) %>%
  summarise(n = n_distinct(ags))


### END
