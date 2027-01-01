### Harmonize BTW electoral results at muni level 1980-2025
# Harmonize to 2021 municipality borders
# Vincent Heddesheimer, Hanno Hilbig
# November 2025

rm(list = ls())

# Disallow scientific notation: leads to errors when loading data
source("code/shared/harmonization_audit.R")

# Mail-in allocation variant: GERDA_MAILIN_METHOD = "raked" (default) or
# "proportional" (reads and writes the _proportional files). See
# code/shared/mailin_raking.R.
source("code/shared/mailin_raking.R")
mailin_suffix <- gerda_mailin_suffix()
if (mailin_suffix != "" && is.null(getOption("gerda.audit_dir"))) options(gerda.audit_dir = "data/data_checks/harmonization/proportional")

options(scipen = 999)
pacman::p_load(
  "tidyverse",
  "data.table",
  "haschaR"
)

conflict_prefer("filter", "dplyr")
conflict_prefer("year", "lubridate")

# Read crosswalk files ----------------------------------------------------
cw <- fread("data/crosswalks/final/ags_crosswalks.csv") |>
  as_tibble() |>
  mutate(
    ags = pad_zero_conditional(ags, 7),
    # fread may infer ags_21 as numeric when values look like integers —
    # coerce to character to avoid type mismatches with df25$ags_21 later.
    # The second argument of pad_zero_conditional() is the length to MATCH, not
    # the width to pad TO: it prepends a "0" iff nchar(x) == str_len. Passing 8
    # here (as this line did from 2026-04 to 2026-07) therefore left states
    # 01-09 — which fread strips to 7 digits — untouched, and prepended a zero
    # to states 10-16, which keep all 8. Saarland 10041100 became "010041100",
    # a 9-character code that merely looks like Schleswig-Holstein. The result:
    # Saarland, Berlin, Brandenburg, Mecklenburg-Vorpommern, Sachsen,
    # Sachsen-Anhalt and Thüringen had NO rows under their real AGS in any
    # election from 1990 to 2017 — 2,463 municipalities x 8 years = 19,704 rows,
    # some 11 million votes per year, filed under a Schleswig-Holstein prefix.
    # The nchar(ags) == 8 hard stop before the save would have caught it.
    ags_21 = pad_zero_conditional(as.character(ags_21), 7)
  )

# 1980-1987: BBSR's crosswalks start in 1990. The three West German elections of
# the 1980s use the 1990 rows of their codes, with the code changes pinned in
# data/federal_elections/municipality_level/metadata/pre1990_code_changes.csv
# (GitHub issue #13; see code/shared/federal_pre1990.R).
source("code/shared/federal_pre1990.R")
cw <- bind_rows(cw, gerda_pre1990_crosswalk(cw))

# how many ags_21 for each year?
cw |>
  distinct(ags_21, year) |>
  count(year) |>
  print(n = Inf)

## DF : in year 2021, was the muni ever part of a merger?

cw_info_ever_merged_ags_21 <- cw %>%
  group_by(ags_21, year) %>%
  count() %>%
  ungroup() %>%
  group_by(ags_21) %>%
  summarise(ever_merged = any(n > 1)) %>%
  ungroup()


# Read unharmonized election data -----------------------------------------

df <- gerda_read_election_source(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds")) |>
  as_tibble() |>
  # remove population & area that were used for weighting multi mail-in districts
  dplyr::select(-c(pop, area)) |>
  # drop ags_name/state_name from unharm to avoid conflict with crosswalk's ags_name;
  # these are re-added at the end from the 2021 crosswalk
  dplyr::select(-any_of(c("ags_name", "state_name"))) |>
  # two Kreis rows of 1980 and 1983 with eligible voters but no voters belong
  # to no Gemeinde
  gerda_pre1990_drop() |>
  arrange(ags, election_year)

table(df$election_year)

# check Hamburg & Berlin
df |>
  dplyr::filter(state == "02" | state == "11") |>
  dplyr::filter(election_year < 2021) |>
  select(ags, election_year, state) |>
  as.data.frame()


# Vote shares to votes ----------------------------------------------------
names(df)

df <- df |>
  mutate(
    across(cdu:far_left_w_linke, ~ .x * number_voters)
  )

# Naive merge with unharmonized election data -----------------------------------

glimpse(df)
glimpse(cw)

# bind with crosswalks
df_naive_merge <- df |>
  left_join_check_obs(cw, by = c("ags", "election_year" = "year")) |>
  arrange(ags, election_year)

# number of obs increases: but this is wanted, as we want to harmonize the data

# is there any ags that did not get merged to ags_21?
not_merged_naive <- df_naive_merge %>%
  dplyr::filter(election_year < 2021) %>%
  dplyr::filter(is.na(ags_21)) %>%
  dplyr::select(ags, election_year) %>%
  distinct() %>%
  mutate(id = paste0(ags, "_", election_year))

not_merged_naive
# If we do not follow the steps below, there are >1,600 cases.
# We found these by the below code.

# dplyr::filter out all observations for ags that were not merged
obs_not_merged_ags <- df_naive_merge %>%
  dplyr::filter(ags %in% not_merged_naive$ags) %>%
  dplyr::select(ags, ags_name, election_year)

# how often do these ags appear in the data?
table(obs_not_merged_ags$ags)
# some one time, some two, some three

# get all ags that appear one time in obs_not_merged_ags
one_time_ags <- obs_not_merged_ags %>%
  group_by(ags) %>%
  dplyr::filter(n() == 1) %>%
  dplyr::select(ags, election_year) %>%
  mutate(id = paste0(ags, "_", election_year)) %>%
  distinct()

# the great majority of one-timers are from 1990
# 1. attempt: use 1991 as crosswalk year for these ags
# This worked very well! Reduced from 1656 cases to 266 cases!

# fill out the missing values in ags_name:employees with the values for which values are existing
cw_not_merged <- cw |>
  dplyr::filter(ags %in% not_merged_naive$ags)

# Dealing with unsuccessful mergers ---------------------------------------

# define cases where we want to use year - 1
ags_year_cw <- not_merged_naive %>%
  dplyr::filter(
    grepl("^031", id) | # id starts with 031
      grepl("^05", id) |
      id == "07143217_1994" | # id equals 07143217_1994
      grepl("^12", id) | # id starts with 120
      grepl("^14", id) | # id starts with 14
      grepl("^15", id) | # id starts with 15
      grepl("^16", id) # id starts with 16
  ) %>%
  pull(id)

# apply the rules
df <- df |>
  mutate(
    id = paste0(ags, "_", election_year),
    # 1. AGS where we have to change the ags for the respective year but where the year does not change
    ags = case_when(
      id == "16063057_1994" ~ "16063094", # Moorgrund
      TRUE ~ ags
    ),
    year_cw = case_when(
      # 2. Define year for the ones who only exist in 1990 (so that they don't get changes by the next rule)
      id == "15144280_1990" ~ 1990,
      id == "15228170_1990" ~ 1990,
      id == "15228220_1990" ~ 1990,
      id == "15228280_1990" ~ 1990,
      id == "15228380_1990" ~ 1990,
      id == "15320590_1990" ~ 1990,
      id == "15336010_1990" ~ 1990,
      id == "15336290_1990" ~ 1990,
      id == "15336660_1990" ~ 1990,
      id == "16022540_1990" ~ 1990,
      # 3. if in 1990, try 1991 as merge year
      id %in% not_merged_naive[not_merged_naive$election_year == 1990, ]$id ~ 1991,
      # 4. change year for remaining cases
      id == "15085255_2013" ~ 2010,
      id == "14082220_1994" ~ 1993, # Krumbach (but also have to change ags)
      id == "14085170_1994" ~ 1993, # Naunhof (but also have to change ags)
      id == "16063047_1994" ~ 1993, # Kupfersuhl (but also have to change ags)
      id == "16063056_1994" ~ 1993, # Möhra (but also have to change ags)
      id == "16063057_1994" ~ 1994, # Moorgrund (but also have to change ags)
      id == "16069022_1994" ~ 1993, # Heßberg (but also have to change ags)
      id == "16073098_1994" ~ 1993, # Weißen (but also have to change ags)
      id == "12071180_1998" ~ 1996, # Horno (but also have to change ags)
      # 5. if not in 1990, try year - 1
      id %in% not_merged_naive[not_merged_naive$election_year > 1990, ]$id ~ election_year - 1,
      TRUE ~ election_year
    ),
    # 6. wrong third digit: checked with election results Leitband
    # and manually matched ags names btw. election results & crosswalk files
    ags = case_when(
      id == "15144280_1990" ~ "15044280", # REINHARZ
      id == "15228170_1990" ~ "15028170", # KLEINHERINGEN
      id == "15228220_1990" ~ "15028220", # LISSDORF
      id == "15228280_1990" ~ "15028280", # NEIDSCHUETZ
      id == "15228380_1990" ~ "15028380", # WETTABURG
      id == "15320590_1990" ~ "15020590", # WEDRINGEN
      id == "15336010_1990" ~ "15036010", # ABBENDORF
      id == "15336290_1990" ~ "15036290", # HOLZHAUSEN
      id == "15336660_1990" ~ "15036660", # WADDEKATH
      id == "16022540_1990" ~ "15036710", # WOLMERSDORF
      id == "14082220_1994" ~ "14032270", # Krumbach (but also have to change year_cw)
      id == "14085170_1994" ~ "14031310", # Naunhof (but also have to change year_cw)
      id == "16063047_1994" ~ "16016410", # Kupfersuhl (but also have to change year_cw)
      id == "16063056_1994" ~ "16015420", # Möhra (but also have to change year_cw)
      id == "16069022_1994" ~ "16023360", # Heßberg (but also have to change year_cw)
      id == "16073098_1994" ~ "16033700", # Weißen (but also have to change year_cw)
      id == "12071180_1998" ~ "12071180", # Horno (but also have to change year_cw)
      TRUE ~ ags
    )
  )

# Streitholz non existent in crosswalks
# https://www.destatis.de/DE/Themen/Laender-Regionen/Regionales/Gemeindeverzeichnis/Namens-Grenz-Aenderung/1991.html
streitholz <- data.frame(
  ags = "16022540", ags_name = "Streitholz", year = 1990,
  area_cw = 1, pop_cw = 1,
  area = 1.59, population = 0.104,
  ags_21 = "16061049", ags_name_21 = "Hohes Kreuz",
  emp_cw = NA, employees = NA,
  stringsAsFactors = FALSE
)

names(cw)

# bind to cw
cw <- cw |>
  bind_rows(streitholz) |>
  arrange(ags, year)

# Merge crosswalks with election data -------------------------------------

# Merge crosswalks
df_cw <- df |>
  left_join_check_obs(cw, by = c("ags", "year_cw" = "year"))
# number of obs increases: but this is wanted, as we want to harmonize the data

glimpse(df_cw)

# is there any ags that did not get merged to ags_21?
not_merged <- df_cw %>%
  dplyr::filter(election_year < 2021) %>%
  dplyr::filter(is.na(ags_21)) %>%
  dplyr::select(ags, election_year) %>%
  distinct()
not_merged
# now, there is no unsuccessful merge.

gerda_audit_mapping(
  df |> filter(election_year < 2021), df_cw |> filter(election_year < 2021),
  "id", "ags_21", "federal_muni_21_historical", target_codes = cw$ags_21,
  allow_zero_weight_sum = TRUE)

# Hard stop: every source row must hand out exactly 100% of its votes ---------
# `ags_crosswalks.csv` is a FORWARD map: pop_cw is the share of the SOURCE unit that ends
# up in each target, so it must sum to 1 within one source row. Grouped on `id`
# (the ORIGINAL ags + year), because several source rows may legitimately be
# routed through one crosswalk entry by the remaps above. Relabelling a forward
# weight as a backward one -- the defect fixed in the 2021 chain below --
# shows up here as a source row handing out 200%, 400% or more. A group carrying
# no votes cannot fabricate any, so the stop is keyed on votes, not weights.
w_chk_pre <- df_cw |>
  dplyr::filter(election_year < 2021, !is.na(ags_21)) |>
  group_by(id) |>
  summarise(w = sum(pop_cw, na.rm = TRUE),
            valid_votes = first(valid_votes), .groups = "drop") |>
  dplyr::filter(abs(w - 1) > 0.01) |>
  mutate(votes_at_risk = coalesce(valid_votes, 0) * abs(w - 1))
if (nrow(w_chk_pre) > 0) {
  print(as.data.frame(w_chk_pre |> arrange(desc(votes_at_risk), desc(abs(w - 1)))),
        max = 2000)
  cat("source rows whose crosswalk weights do not sum to 1:", nrow(w_chk_pre),
      "| of these carrying votes:", sum(w_chk_pre$votes_at_risk > 0),
      "| votes at risk:", round(sum(w_chk_pre$votes_at_risk)), "\n")
}
stopifnot(sum(w_chk_pre$votes_at_risk) < 0.5)
cat("[OK] no pre-2021 source row fabricates or loses votes via crosswalk weights\n")

# Flag the cases where we had to change the ags (1980-1987: the pinned code changes)
df_cw <- df_cw |>
  mutate(
    flag_unsuccessful_naive_merge = ifelse(
      id %in% not_merged_naive$id | id %in% gerda_pre1990_changed_ids(), 1, 0)
  )

table(df_cw$flag_unsuccessful_naive_merge, useNA = "ifany")

glimpse(df_cw)

## Check means of some variables by year

agg_df <- df_cw %>%
  group_by(election_year) %>%
  summarise(
    mean_valid_votes = mean(valid_votes, na.rm = TRUE),
    mean_number_voters = mean(number_voters, na.rm = TRUE),
    mean_population = mean(population, na.rm = TRUE),
    mean_cdu_csu = mean(cdu_csu, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols = contains("mean"),
    names_to = "variable", values_to = "value"
  )

# ## Distribution

# ggplot(agg_df, aes(x = election_year, y = value, color = variable)) +
#   geom_point() +
#   theme_hanno() +
#   labs(
#     title = "Descriptives of BTW data",
#     x = "Year",
#     y = "Mean value"
#   ) +
#   theme(legend.position = "bottom") +
#   scale_color_brewer(palette = "Set1", name = "") +
#   facet_wrap(~variable, scales = "free_y")


# Inspect 2021 and 2025 election data -------------------------------------

# AGS in 2025 but not in 2021
df_25 <- df_cw %>%
  dplyr::filter(election_year == 2025) %>%
  dplyr::select(ags, election_year) %>%
  distinct()

df_21 <- df_cw %>%
  dplyr::filter(election_year == 2021) %>%
  dplyr::select(ags, election_year) %>%
  distinct()

df_25 %>%
  anti_join(df_21, by = "ags") %>%
  print(n = Inf)
# 91 munis in 2025 but not in 2021

# AGS in 2021 but not in 2025
df_21 %>%
  anti_join(df_25, by = "ags") %>%
  print(n = Inf)
# 56 munis in 2021 but not in 2025


# Crosswalk 2025 BTW data to 2021 level -----------------------------------

glimpse(df_cw)

# Load necessary crosswalks

full_cw <- read_rds("data/crosswalks/final/ags_1990_to_2025_crosswalk.rds")
cw_2023_25 <- read_rds("data/crosswalks/final/crosswalk_ags_2023_to_2025.rds")
cw_21_23 <- read_rds("data/crosswalks/final/crosswalk_ags_2021_to_2023.rds")


# Build 2025 -> 2021 crosswalk chain ---------------------------------------
# crosswalk_ags_2021_to_2023 and crosswalk_ags_2023_to_2025 are FORWARD maps:
# their weights are the share of the SOURCE unit that ends up in each target.
# They cannot be turned into backward weights by relabelling the columns — which
# is what this script did until 2026-07. The claim that pop_cw "already sums to 1
# within ags_25" was never true: 20 ags_25 codes had donor weights summing to as
# much as 11. Every 2021 constituent of a post-2021 merger was therefore handed a
# FULL-VALUE copy of its 2025 unit's result, fabricating votes in BTW 2025:
# Thüringen +118,569 (+8.95%), Brandenburg +63,352 (+3.85%), Bayern +10,719,
# Hessen +4,632, Schleswig-Holstein +3,528, Sachsen +3,145, Mecklenburg-Vorpommern
# +2,846 — 33 ags_25 codes in all, one of them (16061119 Uder) at weight 11.0.
# Correct inversion: chain the two forward maps into 2021 -> 2025, weight each
# 2021 unit by its 2021 population, and normalise WITHIN the 2025 unit, i.e.
#   backward weight = pop_21_constituent / pop_25_unit
# This is the same construction as code/municipality_elections/02_municipal_harm.R.

# Step 1: forward chain 2021 -> 2023 -> 2025
cw_21_to_25 <- cw_21_23 |>
  transmute(
    ags_21       = ags_2021,
    ags_23       = ags_2023,
    pop_w_21_23  = w_pop,
    area_w_21_23 = w_area
  ) |>
  left_join(
    cw_2023_25 |>
      transmute(ags_23 = ags, ags_25, pop_w_23_25 = pop_cw, area_w_23_25 = area_cw),
    by = "ags_23", relationship = "many-to-many"
  ) |>
  mutate(
    ags_25       = coalesce(ags_25, ags_23), # 2023 code unchanged in 2025
    pop_w_21_25  = pop_w_21_23 * coalesce(pop_w_23_25, 1),
    area_w_21_25 = area_w_21_23 * coalesce(area_w_23_25, 1)
  ) |>
  group_by(ags_21, ags_25) |>
  summarise(
    pop_w_21_25  = sum(pop_w_21_25, na.rm = TRUE),
    area_w_21_25 = sum(area_w_21_25, na.rm = TRUE),
    .groups = "drop"
  )

# 2023 units without a 2021 ancestor map to themselves. These are the three
# extra-municipal territories the GV extract carries (07000999 / 10042999
# deutsch-luxemburgisches Hoheitsgebiet, 13000999 Küstengewässer).
cw_21_to_25 <- bind_rows(
  cw_21_to_25,
  cw_2023_25 |>
    dplyr::filter(!ags %in% cw_21_23$ags_2023) |>
    transmute(ags_21 = ags, ags_25, pop_w_21_25 = pop_cw, area_w_21_25 = area_cw)
)

# Hard stop: every 2021 unit must give away exactly 100% of itself going forward.
fwd_chk <- cw_21_to_25 |>
  group_by(ags_21) |>
  summarise(pop_sum = sum(pop_w_21_25), .groups = "drop") |>
  dplyr::filter(abs(pop_sum - 1) > 0.01)
if (nrow(fwd_chk) > 0) print(as.data.frame(fwd_chk), max = 500)
stopifnot(nrow(fwd_chk) == 0)

# Step 2: invert by 2021 population mass.
# The 2021 Gemeindeverzeichnis is read again further down as `ags21` (to fill
# area/population for the 2021 rows); here we only need the population mass that
# turns the forward chain into a backward one, so keep it a separate, minimal read.
pop_21 <- read_excel(path = "data/crosswalks/raw/31122021_Auszug_GV.xlsx", sheet = 2) |>
  dplyr::select(
    Land = `...3`, RB = `...4`, Kreis = `...5`, Gemeinde = `...7`,
    area = `...9`, population = `...10`
  ) |>
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags_21 = paste0(Land, RB, Kreis, Gemeinde),
    population_21 = as.numeric(population) / 1000,
    area_21 = as.numeric(area)
  ) |>
  slice(6:16065) |>
  dplyr::filter(!is.na(Gemeinde)) |>
  dplyr::select(ags_21, population_21, area_21)

cw_25_to_21 <- cw_21_to_25 |>
  left_join(pop_21, by = "ags_21") |>
  mutate(
    mass_pop  = coalesce(population_21, 0) * pop_w_21_25,
    mass_area = coalesce(area_21, 0) * area_w_21_25
  ) |>
  group_by(ags_25) |>
  mutate(
    tot_pop  = sum(mass_pop),
    tot_area = sum(mass_area),
    n_parts  = n(),
    pop_w_25_21 = case_when(
      tot_pop > 0  ~ mass_pop / tot_pop,
      tot_area > 0 ~ mass_area / tot_area, # unpopulated 2025 units
      TRUE         ~ 1 / n_parts
    ),
    area_w_25_21 = case_when(
      tot_area > 0 ~ mass_area / tot_area,
      TRUE         ~ 1 / n_parts
    )
  ) |>
  ungroup() |>
  # a 2021 constituent without inhabitants receives no votes; keeping it would
  # add an all-zero row for the 2025 election
  dplyr::filter(pop_w_25_21 > 0) |>
  transmute(
    ags_25, ags_21, pop_w_25_21, area_w_25_21,
    population = tot_pop, area = tot_area
  )

# Hard stop: every 2025 unit must hand out exactly 100% of its result.
chain_chk <- cw_25_to_21 |>
  group_by(ags_25) |>
  summarise(pop_sum = sum(pop_w_25_21), .groups = "drop") |>
  dplyr::filter(abs(pop_sum - 1) > 0.01)
if (nrow(chain_chk) > 0) print(as.data.frame(chain_chk), max = 500)
stopifnot(nrow(chain_chk) == 0)
# (area weights may fall slightly short of 1 where an unpopulated sliver was
#  dropped above; that is intended and affects no vote count.)

glimpse(cw_25_to_21)

# Distribute raw 2025 votes to 2021 borders
df25 <- df %>% # one row per 2025 AGS, votes already in counts
  dplyr::filter(election_year == 2025) %>%
  left_join(cw_25_to_21, by = c("ags" = "ags_25")) %>%
  mutate(
    ags_21 = as.character(ags_21),
    # the 2025 -> 2021 chain has no fallback: an unmatched 2025 code stops the
    # script below
    flag_unsuccessful_naive_merge = 0
  ) %>%
  rename(
    pop_cw = pop_w_25_21,
    area_cw = area_w_25_21
  )

gerda_audit_mapping(df |> filter(election_year == 2025), df25, "id", "ags_21",
                    "federal_muni_21_backward", target_codes = cw$ags_21)
gerda_audit_mapping(
  df |> filter(election_year == 2021),
  df |> filter(election_year == 2021) |> mutate(ags_21 = ags),
  "id", "ags_21", "federal_muni_21_identity", weight = NULL, target_codes = cw$ags_21)
stopifnot(all(df$election_year < 2021 | df$election_year %in% c(2021, 2025)))

# HARD STOP: an AGS the chain cannot place is silently deleted from the output
# together with all of its votes.
allowed_unmatched_25 <- character(0) # (ags, election_year) ids allowed to fail
not_merged_25 <- df25 |>
  dplyr::filter(is.na(ags_21)) |>
  dplyr::select(ags, election_year, id, valid_votes) |>
  distinct()
if (nrow(not_merged_25) > 0) {
  print(as.data.frame(not_merged_25 %>% arrange(ags)), max = 2000)
  cat("unmatched 2025 rows:", nrow(not_merged_25),
      "| valid votes at stake:", sum(not_merged_25$valid_votes, na.rm = TRUE), "\n")
}
stopifnot(all(not_merged_25$id %in% allowed_unmatched_25))

# Every source row must hand out exactly 100% of itself across its 2021 targets.
# Grouped on `id` (the ORIGINAL ags + year), not on the possibly remapped ags:
# several source rows may legitimately be routed through one crosswalk entry.
w_chk_25 <- df25 |>
  dplyr::filter(!is.na(ags_21)) |>
  group_by(id) |>
  summarise(w = sum(pop_cw, na.rm = TRUE), .groups = "drop") |>
  dplyr::filter(abs(w - 1) > 0.01)
if (nrow(w_chk_25) > 0) print(as.data.frame(w_chk_25), max = 2000)
stopifnot(nrow(w_chk_25) == 0)
cat("[OK] 2025 -> 2021 chain conserves every source row's votes\n")

glimpse(df25)


# Harmonize ---------------------------------------------------------------

df_cw$election_year

names(df_cw)

table(df_cw$election_year)

## Votes: weighted sum -----------------------------------------------------
votes <- df_cw |>
  dplyr::filter(election_year < 2021) |>
  dplyr::mutate(ags_21 = as.character(ags_21)) |>
  bind_rows(df25 |> dplyr::mutate(ags_21 = as.character(ags_21))) |>
  group_by(ags_21, election_year) |>
  summarise(
    # Gemeinden the source counts inside a neighbour are NA rows (01 script).
    # A target made up only of them has no result: blanked below, as the
    # na.rm sums would otherwise publish it as 0.
    pooled_only = all(flag_pooled == 1 & is.na(valid_votes)),
    flag_pooled = gerda_flag_max(flag_pooled, pop_cw),
    unique_mailin = gerda_flag_max(unique_mailin, pop_cw),
    unique_multi_mailin = gerda_flag_max(unique_multi_mailin, pop_cw),
    flag_no_mailin_district = gerda_flag_max(flag_no_mailin_district, pop_cw),
    # 1 if any source row that contributes to the 2021 unit needed a fallback
    # (dropped here until 2026-12, so the column was NA in every year but 2021)
    flag_unsuccessful_naive_merge = gerda_flag_max(flag_unsuccessful_naive_merge, pop_cw),
    across(
      # unique_mailin sits inside this range and would be summed over the max() above
      c(eligible_voters_orig:far_left_w_linke, -unique_mailin, -flag_no_mailin_district),
      ~ sum(.x * pop_cw, na.rm = TRUE)
    )
  ) |>
  # Round
  mutate(across(
    eligible_voters_orig:far_left_w_linke,
    ~ round(.x, digits = 0)
  )) |>
  ungroup() |>
  mutate(across(eligible_voters_orig:far_left_w_linke, ~ ifelse(pooled_only, NA_real_, .x))) |>
  select(-pooled_only)

table(votes$election_year)

## Population & area: weighted sum -----------------------------------------
area_pop <- df_cw |>
  dplyr::filter(election_year < 2021) |>
  dplyr::mutate(ags_21 = as.character(ags_21)) |>
  bind_rows(df25 |> dplyr::mutate(ags_21 = as.character(ags_21))) |>
  group_by(ags_21, election_year) |>
  summarise(
    area = sum(area * area_cw, na.rm = TRUE),
    population = sum(population * pop_cw, na.rm = TRUE)
  ) |>
  # Round
  mutate(
    area = round(area, digits = 2),
    population = round(population, digits = 1),
    # no covariates before 1990 (the na.rm sums above would publish 0)
    across(c(area, population), ~ ifelse(election_year < 1990, NA_real_, .x))
  ) |>
  ungroup()

# Get population & area for 2021
ags21 <- read_excel(path = "data/crosswalks/raw/31122021_Auszug_GV.xlsx", sheet = 2) |>
  dplyr::select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    ags_name = `...8`,
    area = `...9`,
    population = `...10`
  ) |>
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde),
    election_year = 2021,
    population = as.numeric(population) / 1000
  ) |>
  slice(6:16065) |>
  dplyr::filter(!is.na(Gemeinde)) |>
  dplyr::select(ags, ags_name, election_year, area, population)


# check which ags in unharm df in 2021 are not in ags21
df |>
  dplyr::filter(election_year == 2021) |>
  anti_join(ags21, by = "ags")
# they are all in ags21

# check which ags in ags21 are not in unharm df in 2021
ags21 |>
  anti_join(df |> dplyr::filter(election_year == 2021), by = "ags") |>
  select(ags, ags_name, area, population) |>
  arrange(population) |>
  print(n = Inf) 
# they just really don't exist in the 2021 raw data


ags_21 <- ags21 |> select(-ags_name)

# Get population & area for 2025 (map to 2021 boundaries via crosswalk)
# BBSR's 31.12.2024 on 2025 boundaries, through the hand-built key
ags25_raw <- read_rds("data/crosswalks/final/crosswalk_ags_2024_to_2025.rds") |>
  group_by(ags_25) |>
  summarise(
    area = sum(area * area_cw, na.rm = TRUE),
    population = sum(population * pop_cw, na.rm = TRUE),
    .groups = "drop"
  )

# Map 2025 data to 2021 boundaries using crosswalk
ags25 <- ags25_raw |>
  rename(area_25 = area, population_25 = population) |>
  left_join(cw_25_to_21, by = "ags_25") |>
  group_by(ags_21) |>
  summarise(
    area = sum(area_25 * area_w_25_21, na.rm = TRUE),
    population = sum(population_25 * pop_w_25_21, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    election_year = 2025,
    area = round(area, digits = 2),
    population = round(population, digits = 1),
    ags_21 = pad_zero_conditional(ags_21, 7)
  ) |>
  select(ags = ags_21, election_year, area, population)


# Create full df ----------------------------------------------------------

glimpse(votes)
table(votes$election_year)
names(df_cw)

# Bind back to dataframe
df_harm <- votes |>
  # Rename ags
  left_join_check_obs(area_pop, by = c("ags_21", "election_year")) |>
  rename(ags = ags_21) |>
  mutate(ags = pad_zero_conditional(ags, 7)) |>
  # Bind 2021 data (that was unharmonized)
  bind_rows(df_cw |>
    dplyr::filter(election_year == 2021) |>
    # if value is NA, fill in 0
    mutate(
      across(
        cdu:far_left_w_linke,
        ~ ifelse(is.na(.x) & flag_pooled == 0, 0, .x)
      ),
      unique_multi_mailin = 0
    )) |>
  # Create state variable
  mutate(
    ags = pad_zero_conditional(ags, 7),
    state = str_sub(ags, end = -7),
    county = substr(ags, 1, 5)
  ) |>
  relocate(state, .after = election_year)

# Continue transformation
df_harm <- df_harm |>
  left_join_check_obs(ags21, by = c("ags", "election_year")) |>
  left_join_check_obs(ags25, by = c("ags", "election_year")) |>
  mutate(
    # Convert all area/population columns to numeric first
    area.x = as.numeric(area.x),
    area.y = as.numeric(area.y),
    area = as.numeric(area),
    population.x = as.numeric(population.x),
    population.y = as.numeric(population.y),
    population = as.numeric(population),
    # Use area/population from ags21 or ags25 if available and not NA/0, otherwise keep original
    # Priority: for 2025 the mapped 31.12.2024 values already in area and population,
    # otherwise ags21 (area.x) > ags25 (area.y) > original (area)
    area = ifelse(election_year == 2025 & !is.na(area), area,
           ifelse(!is.na(area.x) & area.x > 0, area.x,
           ifelse(!is.na(area.y) & area.y > 0, area.y, area))),
    population = ifelse(election_year == 2025 & !is.na(population), population,
                 ifelse(!is.na(population.x) & population.x > 0, population.x,
                 ifelse(!is.na(population.y) & population.y > 0, population.y, population)))
  ) |>
  dplyr::select(-c(area.x, area.y, population.x, population.y))

# Calculate vote share & turnout ------------------------------------------

## First: row sum of votes for all parties

names(df_harm)

glimpse(df_harm)

row_sums <- df_harm %>%
  dplyr::select(-c(far_left, far_left_w_linke, far_right, cdu_csu)) %>%
  dplyr::select(cdu:zentrum) %>%
  rowSums(na.rm = TRUE)

summary(row_sums)

## Giant row sum?
## I checked and this seems to be units above the municipality level
## But we should maybe still investigate?

## Merge to data
df_harm <- df_harm %>%
  mutate(
    total_votes = row_sums,
    flag_total_votes_incongruent = ifelse(total_votes != valid_votes, 1, 0),
    total_votes_incogruence = round(total_votes - valid_votes),
    perc_total_votes_incogruence = total_votes_incogruence / valid_votes
  )

### inspect incongruence ----

table(df_harm$total_votes_incogruence, useNA = "ifany")
table(df_harm$flag_total_votes_incongruent, useNA = "ifany")
mean(df_harm$flag_total_votes_incongruent)

df_harm |>
  dplyr::filter(unique_mailin == 1 & flag_total_votes_incongruent == 1) |>
  select(ags, election_year, total_votes, valid_votes, unique_mailin, flag_total_votes_incongruent)
# no place that has unique_mailin == 1 has this problem



### plot incongruence -------------------------------------------------------

# histogram
df_harm %>%
  # filter(flag_total_votes_incongruent == 1) %>%
  ggplot(aes(x = total_votes_incogruence)) +
  geom_histogram(bins = 50) +
  # number of observations above each bar
  geom_text(
    aes(label = stat(count)),
    stat = "count",
    vjust = -0.5,
    # angle = 90,
    size = 3
  ) +
  theme_hanno() +
  labs(
    x = "Difference between own calculation of total votes\nand total votes in data",
    y = "Count"
  ) +
  # increase max of y-axis to make room for text
  scale_y_continuous(limits = c(0, 65000)) +
  # x axis labels for all values
  scale_x_continuous(breaks = seq(-18, 6, by = 1)) +
  # axis labels a bit smaller
  theme(
    axis.text.x = element_text(size = 9),
    axis.text.y = element_text(size = 9)
  )

ggsave("output/figures/total_votes_incongruence_hist.pdf", width = 7.5, height = 4)

# ts_to_overleaf("code")


# check total_votes vs. other vote variables
inspect <- df_harm |>
  dplyr::select(
    ags, election_year,
    eligible_voters, number_voters, valid_votes,
    total_votes,
    unique_mailin, flag_total_votes_incongruent, total_votes_incogruence, perc_total_votes_incogruence
  )

# inspect_98 <- df_harm |>
#   dplyr::filter(ags == "05111000" & election_year == 1998) |>
#   pivot_longer(
#     cols = c(cdu:zentrum),
#     names_to = "variable",
#     values_to = "value"
#   ) |>
#   dplyr::filter(value != 0) |>
#   dplyr::select(variable, value) |>
#   dplyr::filter(variable != "cdu_csu")

# inspect_90 <- df_harm |>
#   dplyr::filter(ags == "12053000" & election_year == 1990) |>
#   pivot_longer(
#     cols = c(cdu:zentrum),
#     names_to = "variable",
#     values_to = "value"
#   ) |>
#   dplyr::filter(value != 0) |>
#   dplyr::select(variable, value) |>
#   dplyr::filter(variable != "cdu_csu")


# inspect different vote counts
inspect <- df_harm |>
  dplyr::select(
    ags, election_year,
    eligible_voters, number_voters, valid_votes, total_votes
  )

# is total votes anywhere higher than number of voters?
inspect |>
  dplyr::filter(total_votes > number_voters) |>
  mutate(
    diff = total_votes - number_voters
  ) |>
  arrange(desc(diff))
# yes in 138 cases, but the highest difference is 5 votes
## We use the number of voters for calculating turnout

names(df_harm)

# calculate vote share & turnout
df_harm <- df_harm |>
  mutate(
    across(cdu:far_left_w_linke, ~ .x / total_votes),
    turnout = number_voters / eligible_voters_orig,
    flag_naive_turnout_above_1 = ifelse(turnout > 1, 1, 0),
    turnout = ifelse(turnout > 1, number_voters_orig / eligible_voters_orig, turnout),
    turnout_wo_mailin = number_voters_orig / eligible_voters_orig
  ) |>
  # Relocate columns
  relocate(cdu_csu, .after = perc_total_votes_incogruence) |>
  relocate(far_right, .after = cdu_csu) |>
  relocate(far_left, .after = far_right) |>
  relocate(far_left_w_linke, .after = far_left) |>
  relocate(county, .after = state) |>
  relocate(flag_unsuccessful_naive_merge, .after = population) |>
  relocate(flag_naive_turnout_above_1, .after = population) |>
  dplyr::select(-dplyr::any_of(c("ags_name", "ags_name_21", "emp_cw", "employees", "year_cw", "id"))) |>
  # arrange
  arrange(ags, election_year)



# Election date ---------------------------------------------------

df <- df |> mutate(election_date = case_when(
  election_year == "1953" ~ lubridate::ymd("1953-09-06"),
  election_year == "1957" ~ lubridate::ymd("1957-09-15"),
  election_year == "1961" ~ lubridate::ymd("1961-09-17"),
  election_year == "1965" ~ lubridate::ymd("1965-09-19"),
  election_year == "1969" ~ lubridate::ymd("1969-09-28"),
  election_year == "1972" ~ lubridate::ymd("1972-11-19"),
  election_year == "1976" ~ lubridate::ymd("1976-10-03"),
  election_year == "1980" ~ lubridate::ymd("1980-10-05"),
  election_year == "1983" ~ lubridate::ymd("1983-03-06"),
  election_year == "1987" ~ lubridate::ymd("1987-01-25"),
  election_year == "1990" ~ lubridate::ymd("1990-12-02"),
  election_year == "1994" ~ lubridate::ymd("1994-10-16"),
  election_year == "1998" ~ lubridate::ymd("1998-09-27"),
  election_year == "2002" ~ lubridate::ymd("2002-09-22"),
  election_year == "2005" ~ lubridate::ymd("2005-09-18"),
  election_year == "2009" ~ lubridate::ymd("2009-09-27"),
  election_year == "2013" ~ lubridate::ymd("2013-09-22"),
  election_year == "2017" ~ lubridate::ymd("2017-09-24"),
  election_year == "2021" ~ lubridate::ymd("2021-09-26"),
  election_year == "2025" ~ lubridate::ymd("2025-02-23"),
  .default = NA
), .after = election_year)

# check whether missing values for election_date
if (df |> filter(is.na(election_date)) |> nrow() > 0) {
  message("Missing values for election_date")
} else {
  message("No missing values for election_date")
}

# Party votes to NA if no votes in year -----------------------------------

# Identify parties that did not receive any votes in a given election year
no_votes_parties <- df_harm %>%
  group_by(election_year) %>%
  summarise(across(cdu:zentrum, ~ all(. == 0), .names = "all_zero_{col}")) %>%
  pivot_longer(cols = starts_with("all_zero_"), names_to = "party", values_to = "all_zero") %>%
  mutate(party = sub("all_zero_", "", party)) %>%
  dplyr::select(election_year, party, all_zero)

# Recode 0 vote shares to NA for parties that did not receive any votes in an election year
df_harm <- df_harm %>%
  pivot_longer(cols = cdu:zentrum, names_to = "party", values_to = "vote_share") %>%
  left_join(no_votes_parties, by = c("election_year", "party")) %>%
  mutate(vote_share = if_else(all_zero == TRUE & vote_share == 0, NA_real_, vote_share)) %>%
  dplyr::select(-all_zero) %>%
  pivot_wider(names_from = "party", values_from = "vote_share")

glimpse(df_harm)

# Relocate
df_harm <- df_harm |>
  dplyr::select(
    ags:turnout_wo_mailin,
    cdu:zentrum,
    cdu_csu:far_left_w_linke,
    flag_naive_turnout_above_1:perc_total_votes_incogruence,
    flag_pooled,
    area_cw:population
  )


# Add metadata columns: election_date, ags_name, state_name -----------------

fed_date_lookup <- read_rds(
  paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds")
) |>
  dplyr::distinct(election_year, election_date)

# Build AGS -> ags_name lookup in base R to avoid NSE issues in outer scope
.cw_raw <- read_rds("data/crosswalks/final/ags_crosswalks.rds")
.cw_df  <- data.frame(
  ags      = as.character(.cw_raw$ags_21),
  ags_name = .cw_raw$ags_name_21,
  stringsAsFactors = FALSE
)
.cw_df <- .cw_df[!is.na(.cw_df$ags_name), ]
.cw_df <- .cw_df[!duplicated(.cw_df$ags), ]
ags21_name_lookup <- tibble::as_tibble(.cw_df)
rm(.cw_raw, .cw_df)

df_harm <- df_harm |>
  # Drop any ags_name carried in from earlier joins (the ags21 Gemeindeverzeichnis
  # merge above brings its own, which dplyr suffixes to ags_name.x/.y). They are
  # stale and incomplete; ags21_name_lookup below is the single source of truth.
  # Without this the suffixed leftover survives into the published file.
  dplyr::select(-dplyr::any_of(c("ags_name", "ags_name.x", "ags_name.y"))) |>
  dplyr::left_join(fed_date_lookup, by = "election_year", relationship = "many-to-one") |>
  dplyr::left_join(ags21_name_lookup, by = "ags", relationship = "many-to-one") |>
  dplyr::mutate(state_name = haschaR::state_id_to_names(substr(ags, 1, 2))) |>
  dplyr::relocate(ags, election_year, election_date, ags_name, state_name, state)

stopifnot(sum(grepl("^ags_name", names(df_harm))) == 1)


# Hard stop: every published AGS is a real 2021 municipality -----------------
# A file harmonised to 2021 borders may only carry 8-character 2021
# Gemeindeschlüssel. Both halves of that are asserted, because either alone is
# blind to half the failure modes: a width check misses a well-formed code that
# no longer exists in 2021, and a set-membership check misses nothing here only
# because the width check runs first — a mis-padded code is not in the universe
# either, so the two together pin the identifier down completely.
# This is the invariant that would have caught the mis-padding fixed at the top
# of this script, which for three months filed every municipality of Saarland,
# Berlin, Brandenburg, Mecklenburg-Vorpommern, Sachsen, Sachsen-Anhalt and
# Thüringen under a 9-character Schleswig-Holstein code in 1990-2017.
# Mirrors the identifier invariant in docs/audit_2026-07_mayoral_council.md §7.
ags21_universe <- unique(ags21$ags)
stopifnot(length(ags21_universe) > 10000, all(nchar(ags21_universe) == 8))

id_chk <- df_harm |>
  dplyr::mutate(problem = dplyr::case_when(
    is.na(ags) ~ "ags missing",
    nchar(ags) != 8 ~ "ags not 8 characters",
    !ags %in% ags21_universe ~ "ags not a 2021 municipality",
    TRUE ~ NA_character_
  )) |>
  dplyr::filter(!is.na(problem)) |>
  dplyr::count(problem, ags, name = "n_rows", sort = TRUE)
if (nrow(id_chk) > 0) {
  print(as.data.frame(head(id_chk, 50)))
  cat("offending AGS codes:", nrow(id_chk), "| rows:", sum(id_chk$n_rows), "\n")
}
stopifnot(nrow(id_chk) == 0)
cat("[OK] every AGS is an 8-character 2021 municipality\n")

dup_chk <- df_harm |>
  dplyr::count(ags, election_year) |>
  dplyr::filter(n > 1)
if (nrow(dup_chk) > 0) print(as.data.frame(head(dup_chk, 50)))
stopifnot(nrow(dup_chk) == 0)
cat("[OK] (ags, election_year) is unique\n")


# Hard stop: harmonisation reallocates votes, it never creates or loses them --
# Nationally the harmonised total must equal the unharmonised one to rounding.
# Per state-year it need not, but only in 1990 and only because harmonising to
# 2021 borders moves territory that has since changed Land: Amt Neuhaus from
# Mecklenburg-Vorpommern to Niedersachsen, plus a few municipalities across the
# MV/BB and TH/SN lines. Those transfers balance against each other — 1990:
# MV -9,598 against BB +5,901 and NI +3,696 (one vote short, from rounding), and
# TH -7,247 against SN +7,247 — so they cancel nationally and are real
# reallocation, not loss. Measured against `df`, which already carries the 1990
# ags remaps above, so Sachsen-Anhalt reconciles exactly here even though it
# gains Wolmersdorf's 63 votes relative to the raw unharmonised file.
# From 1994 on no such transfer remains, so every state-year there is held to
# the national tolerance; so are 1980-1987, when no West German territory changed
# Land.
# A state that silently vanished from the output would show here as -100 %, and
# one that absorbed another's rows as a large positive: this check fails on the
# mis-padding defect independently of the identifier check above.
recon <- dplyr::full_join(
  df |>
    dplyr::transmute(st = substr(ags, 1, 2), election_year, valid_votes) |>
    dplyr::group_by(st, election_year) |>
    dplyr::summarise(unharm = sum(valid_votes, na.rm = TRUE), .groups = "drop"),
  df_harm |>
    dplyr::transmute(st = substr(ags, 1, 2), election_year, valid_votes) |>
    dplyr::group_by(st, election_year) |>
    dplyr::summarise(harm = sum(valid_votes, na.rm = TRUE), .groups = "drop"),
  by = c("st", "election_year")
) |>
  dplyr::mutate(
    unharm = dplyr::coalesce(unharm, 0),
    harm = dplyr::coalesce(harm, 0),
    # a state-year present in the output but absent upstream is fabrication, and
    # has no denominator: report it as infinite rather than dividing by zero
    pct = dplyr::case_when(
      unharm > 0 ~ 100 * (harm - unharm) / unharm,
      harm > 0 ~ Inf,
      TRUE ~ 0
    ),
    tol = ifelse(election_year == 1990, 1.5, 0.01)
  )

recon_bad <- recon |>
  dplyr::filter(!is.finite(pct) | abs(pct) > tol) |>
  dplyr::arrange(dplyr::desc(abs(pct)))
print(as.data.frame(recon |>
  dplyr::filter(abs(pct) > 0.001) |>
  dplyr::arrange(dplyr::desc(abs(pct)))))
if (nrow(recon_bad) > 0) {
  cat("state-years outside tolerance:", nrow(recon_bad), "\n")
}
stopifnot(nrow(recon_bad) == 0)
cat("[OK] valid_votes reconcile to the unharmonised file in every state-year\n")

nat <- dplyr::full_join(
  df |>
    dplyr::group_by(election_year) |>
    dplyr::summarise(unharm = sum(valid_votes, na.rm = TRUE), .groups = "drop"),
  df_harm |>
    dplyr::group_by(election_year) |>
    dplyr::summarise(harm = sum(valid_votes, na.rm = TRUE), .groups = "drop"),
  by = "election_year"
) |>
  dplyr::mutate(pct = 100 * (harm - unharm) / unharm)
print(as.data.frame(nat))
stopifnot(nrow(nat) > 0, all(is.finite(nat$pct)), max(abs(nat$pct)) < 0.01)
cat("[OK] national valid_votes reconcile to the unharmonised file in every year\n")

# Hard stop: flag_unsuccessful_naive_merge reaches every harmonised row --------
# (1) 0/1 in every row. (2) Every source row that the rules above moved to
# another code or crosswalk year is flagged. (3) Recomputed from the source
# rows, a unit is flagged iff a flagged source row gives it a positive weight.
stopifnot(all(df_harm$flag_unsuccessful_naive_merge %in% c(0, 1)))
flag_remapped <- df_cw |>
  dplyr::filter(election_year < 2021, year_cw != election_year | ags != substr(id, 1, 8))
stopifnot(nrow(flag_remapped) > 0, all(flag_remapped$flag_unsuccessful_naive_merge == 1))
flag_expected <- df_cw |>
  dplyr::filter(election_year < 2021) |>
  dplyr::select(ags_21, election_year, pop_cw, flag_unsuccessful_naive_merge) |>
  dplyr::mutate(ags_21 = as.character(ags_21)) |>
  bind_rows(df25 |>
    dplyr::select(ags_21, election_year, pop_cw, flag_unsuccessful_naive_merge) |>
    dplyr::mutate(ags_21 = as.character(ags_21))) |>
  dplyr::mutate(ags = pad_zero_conditional(ags_21, 7)) |>
  group_by(ags, election_year) |>
  summarise(flag_expected = as.numeric(any(flag_unsuccessful_naive_merge == 1 & pop_cw > 0, na.rm = TRUE)),
            .groups = "drop")
flag_chk <- df_harm |>
  dplyr::filter(election_year != 2021) |>
  dplyr::select(ags, election_year, flag_unsuccessful_naive_merge) |>
  dplyr::full_join(flag_expected, by = c("ags", "election_year")) |>
  dplyr::filter(is.na(flag_unsuccessful_naive_merge) | is.na(flag_expected) |
                  flag_unsuccessful_naive_merge != flag_expected)
if (nrow(flag_chk) > 0) print(as.data.frame(flag_chk), max = 200)
stopifnot(nrow(flag_chk) == 0)
print(table(df_harm$election_year, df_harm$flag_unsuccessful_naive_merge))
cat("[OK] flag_unsuccessful_naive_merge is 0/1 in every row and matches its source rows\n")


# Save --------------------------------------------------------------------

# Elections after the covariates' last year take that year's values, marked as in
# state_harm_* (BBSR's last year is 31.12.2024).
df_harm <- df_harm |>
  mutate(flag_covars_carried_forward = as.integer(election_year > 2024))

# `ags` already is the 2021 code. The bound 2021 rows bring an all-NA `ags_21` along.
if ("ags_21" %in% names(df_harm)) stopifnot(all(is.na(df_harm$ags_21)))
df_harm <- df_harm |> dplyr::select(-dplyr::any_of("ags_21"))

## Save this now:

# Write .csv file
fwrite(df_harm, file = paste0("data/federal_elections/municipality_level/final/federal_muni_harm_21", mailin_suffix, ".csv"))
write_rds(df_harm, paste0("data/federal_elections/municipality_level/final/federal_muni_harm_21", mailin_suffix, ".rds"), compress = "gz")
gerda_copy_legacy_raked("data/federal_elections/municipality_level/final/federal_muni_harm_21")



# Inspect -----------------------------------------------------------------

df_harm <- read_rds(paste0("data/federal_elections/municipality_level/final/federal_muni_harm_21", mailin_suffix, ".rds")) |>
  arrange(ags, election_year)

table(df_harm$election_year)


## Inspect turnout ---------------------------------------------------------

insp <- df_harm |>
  # dplyr::filter(election_year == 2021) |>
  dplyr::filter(state == "07") |>
  arrange(ags, election_year) |>
  dplyr::select(ags, election_year, eligible_voters_orig:number_voters, turnout, turnout_wo_mailin, unique_mailin:unique_multi_mailin, )


## other -------------------------------------------------------------------


# count number of municipalities
df_harm |>
  distinct(ags) |>
  nrow()

# count number of election years
df_harm |>
  distinct(election_year) |>
  nrow()

# count number of ags in each election year
df_harm |>
  group_by(election_year) |>
  summarise(n = n_distinct(ags))

glimpse(df_harm)

# inspect 2021
inspect <- df_harm |>
  dplyr::filter(election_year == 2021)

# Berlin
inspect <- df_harm |>
  dplyr::filter(state == "11")


names(df_harm)

# Check for missing values in election_year
df_harm |>
  dplyr::filter(is.na(election_year))

# check turnout > 1
df_harm |>
  dplyr::filter(turnout > 1)


# Number of munis within shared mail in districts in 2021 ------------------

glimpse(df_harm)

# number of ags with unique_mailin == 0 in each election
n_joint <- df_harm |>
  # donors without a source row (flag_pooled, 2021/2025) carry no mail-in data
  dplyr::filter(!(flag_pooled == 1 & is.na(unique_mailin))) |>
  group_by(election_year) |>
  summarise(
    n = n_distinct(ags),
    n_ags_joint_mailin = sum(unique_mailin == 0),
    ags_share = n_ags_joint_mailin / n * 100,
    n_voters = sum(eligible_voters),
    n_voters_joint_mailin = sum(eligible_voters[unique_mailin == 0]),
    n_voters_joint_mailin_share = n_voters_joint_mailin / n_voters * 100
  ) |>
  ungroup()

# View(n_joint)


mailin_df <- read_rds("data/federal_elections/municipality_level/additional/mailin_df.rds")


# merge
n_joint <- n_joint |>
  left_join_check_obs(mailin_df, by = "election_year")


# plot number of districts, number of munis per district und share of voters in these districts over time
n_joint |>
  pivot_longer(cols = c(mailin_join, n_ags_joint_mailin, n_voters_joint_mailin_share), names_to = "variable", values_to = "value") |>
  mutate(
    variable = case_when(
      variable == "mailin_join" ~ "Number of joint mail-in voting districts (count)",
      variable == "n_ags_joint_mailin" ~ "Number of municipalities in joint mail-in voting district (count)",
      variable == "n_voters_joint_mailin_share" ~ "Share of voters in joint mail-in voting district (%)"
    ),
    # round the share to 0 decimal places
    value = round(value, 0),
    # election year as factor
    election_year = factor(election_year)
  ) |>
  ggplot(aes(x = election_year, y = value)) +
  geom_col() +
  # value of mailin_join as text above each year
  geom_text(aes(label = value), vjust = -0.5) +
  theme_hanno() +
  labs(
    x = "Election",
    y = "" # remove y axis label since it's in the titles now
  ) +
  # increase max of y-axis to make room for text
  scale_y_continuous(limits = function(x) c(0, max(x) * 1.1)) +
  facet_wrap(~variable, scales = "free_y", nrow = 3) +
  scale_x_discrete(breaks = c(1990, 1994, 1998, 2002, 2005, 2009, 2013, 2017, 2021, 2025))

ggsave("output/figures/n_mailin.pdf", width = 7, height = 7)

# move_plots_to_overleaf("code")




### END
