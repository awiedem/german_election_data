### Harmonize BTW electoral results at county level 1990-2025
# Vincent Heddesheimer
# Created: June, 18, 2024
# Last updated: March 2026

rm(list = ls())

# Disallow scientific notation: leads to errors when loading data
source("code/shared/harmonization_audit.R")

options(scipen = 999)

# conflict: prefer filter from dplyr
conflict_prefer("filter", "dplyr")
conflict_prefer("year", "lubridate")


# Read crosswalk files ----------------------------------------------------
cw <- fread("data/crosswalks/final/cty_crosswalks.csv") |>
  mutate(county_code = pad_zero_conditional(county_code, 4),
         county_code_21 = pad_zero_conditional(county_code_21, 4))

glimpse(cw)

# how many county_code_21 for each year?
cw |>
  distinct(county_code_21, year) |>
  count(year)

## DF : in year 2021, was the muni ever part of a merger?

cw_info_ever_merged_cc_21 <- cw %>%
  group_by(county_code_21, year) %>%
  count() %>%
  ungroup() %>%
  group_by(county_code_21) %>%
  summarise(ever_merged = any(n > 1)) %>%
  ungroup()
cw_info_ever_merged_cc_21 |>
  print(n=Inf)

# Eisenach in cw?
cw |>
  filter(str_detect(county_name, "Eisenach"))

# Read unharmonized election data -----------------------------------------

df <- gerda_read_election_source("data/federal_elections/county_level/final/federal_cty_unharm.rds", keys = c("ags", "year")) |>
  mutate(election_year = year) |>
  filter(election_year >= 1990)

# These are explicitly flagged state-level postal totals, not counties. The
# source supplies no county allocation; retain them in the unharmonized data
# and report their excluded counts instead of inventing a distribution.
postal_exceptions <- tibble(
  ags = c("12999", "13999", "14999", "15999", "12999", "13999"),
  election_year = c(1994, 1994, 1994, 1994, 1998, 1998),
  reason = "Postal votes without a county assignment in the source",
  evidence = "01_federal_cty_unharm.R: flag_briefwahl_agg; official Kreis workbook")
postal_keys <- gerda_key(postal_exceptions, c("ags", "election_year"))
stopifnot(all(df$flag_briefwahl_agg[gerda_key(df, c("ags", "election_year")) %in% postal_keys] == 1L))
df <- gerda_exclude_documented(df, postal_exceptions, c("ags", "election_year"), "federal_county_21")
# This flag identifies the excluded state totals and remains in the source file.
df <- df |> select(-flag_briefwahl_agg)

# Verify that there are no duplicates in the election data
df |>
  group_by(ags, election_year) %>%
  count() %>%
  filter(n > 1)

 # Eisenach in df? 16016, 16056, 16063
df |>
  filter(ags == "16016" | ags == "16056" | ags == "16063")

# Vote shares to votes ----------------------------------------------------
names(df)
df <- df |>
  mutate(
    across(cdu:far_left_w_linke, ~ .x * number_voters)
  )

# Naive merge with unharmonized election data -----------------------------------

df_naive_merge <- df |>
  left_join_check_obs(cw, by = c("ags" = "county_code", "year")) |>
  arrange(ags, year)
# obs. increased, but this is wanted: means that we have changing counties

# is there any ags that did not get merged to ags_21?
not_merged_naive <- df_naive_merge %>%
  filter(election_year < 2021) %>%
  filter(is.na(county_code_21)) %>%
  select(ags, election_year) %>%
  distinct() %>%
  mutate(id = paste0(ags, "_", election_year))
not_merged_naive
# If we do not follow the steps below, there are 50 cases.
# We found these by the below code.



# Dealing with unsuccessful mergers ---------------------------------------

# apply the rules
df <- df |>
  mutate(
    id = paste0(ags, "_", election_year),
    year_cw = case_when(
      # 1. if in 1990, try 1991 as merge year
      id %in% not_merged_naive[not_merged_naive$election_year == 1990, ]$id ~ 1991,
      # 2. if not in 1990, try year - 1
      id %in% not_merged_naive[not_merged_naive$election_year > 1990, ]$id ~ election_year - 1,
      TRUE ~ election_year
    )
  )

# 3. The remaining ags that cannot be merged are districts in Berlin.
# We change their ags to the overall Berlin ags.
df <- df |>
  mutate(
    ags = case_when(
      # when ags starts with "11"
      str_sub(ags, 1, 2) == "11" ~ "11000",
      TRUE ~ ags
    )
  )

# Verify that there are no duplicates in the election data
df |>
  group_by(ags, election_year) %>%
  count() %>%
  filter(n > 1)

# Merge crosswalks with election data -------------------------------------

# Merge crosswalks
df_cw <- df |>
  left_join_check_obs(cw, by = c("ags" = "county_code", "year_cw" = "year"))
# number of obs increases: but this is wanted, as we want to harmonize the data

glimpse(df_cw)

# is there any ags that did not get merged to ags_21?
not_merged <- df_cw %>%
  filter(election_year < 2021) %>%
  filter(is.na(county_code_21)) %>%
  select(ags, election_year) %>%
  distinct()
not_merged
# now, there is no unsuccessful merge.

gerda_audit_mapping(
  df |> filter(election_year < 2021), df_cw |> filter(election_year < 2021),
  "id", "county_code_21", "federal_county_21", target_codes = cw$county_code_21,
  target_width = 5L)
gerda_audit_mapping(
  df |> filter(election_year >= 2021),
  df |> filter(election_year >= 2021) |> mutate(county_code_21 = ags),
  "id", "county_code_21", "federal_county_21_identity", weight = NULL,
  target_codes = cw$county_code_21, target_width = 5L)

# Flag the cases where we had to change the ags
df_cw <- df_cw |>
  mutate(
    flag_unsuccessful_naive_merge = ifelse(id %in% not_merged_naive$id, 1, 0)
  )

table(df_cw$flag_unsuccessful_naive_merge, useNA = "ifany")

glimpse(df_cw)

agg_df <- df_cw %>%
  group_by(year) %>%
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

## Distribution

ggplot(agg_df, aes(x = year, y = value, color = variable)) +
  geom_point() +
  theme_hanno() +
  labs(
    title = "Descriptives of BTW data",
    x = "Year",
    y = "Mean value"
  ) +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Set1", name = "") +
  facet_wrap(~variable, scales = "free_y")

# Harmonize ---------------------------------------------------------------

df_cw$year

glimpse(df_cw)

## Votes: weighted sum -----------------------------------------------------
names(df_cw)
votes <- df_cw |>
  filter(year < 2021) |>
  group_by(county_code_21, election_year) |>
  summarise(
    # 1 if any source row that contributes to the 2021 county needed a fallback
    # (dropped here until 2026-12, so the column was NA before 2021)
    flag_unsuccessful_naive_merge = gerda_flag_max(flag_unsuccessful_naive_merge, pop_cw),
    across(
      eligible_voters:far_left_w_linke,
      ~ sum(.x * pop_cw, na.rm = TRUE)
    )
  ) |>
  # Round
  mutate(across(
    eligible_voters:far_left_w_linke,
    ~ round(.x, digits = 0)
  )) |>
  ungroup()

## Population & area: weighted sum -----------------------------------------
area_pop <- df_cw |>
  filter(election_year < 2021) |>
  group_by(county_code_21, election_year) |>
  summarise(
    area = sum(area * area_cw, na.rm = TRUE),
    population = sum(population * pop_cw, na.rm = TRUE)
  ) |>
  # Round
  mutate(
    area = round(area, digits = 2),
    population = round(population * 1000, digits = 0)  # crosswalk has pop in thousands
  ) |>
  ungroup()

# Get population & area for 2021
ags21 <- read_excel(path = "data/crosswalks/raw/04_KreiseVorjahr.xlsx", sheet = 2) |>
  select(
    ags = `Kreisfreie Städte und Landkreise nach Fläche, Bevölkerung und Bevölkerungsdichte`,
    area = `...5`,
    population = `...6`
  ) |>
  mutate(
    election_year = 2021
  ) |>
  slice(8:476) |>
  filter(!is.na(ags)) |>
  select(ags, election_year, area, population) |>
  # keep only if ags has 5 digits
  filter(nchar(ags) == 5) |>
  # ensure numeric types
  mutate(area = as.numeric(area), population = as.numeric(population))

# Create full df ----------------------------------------------------------

# Bind back to dataframe
df_harm <- votes |>
  # Rename ags
  left_join_check_obs(area_pop, by = c("county_code_21", "election_year")) |>
  rename(county_code = county_code_21) |>
  mutate(county_code = pad_zero_conditional(county_code, 4)) |>
  # Bind 2021 + 2025 data (already in 2021 boundaries, no harmonization needed)
  bind_rows(df_cw |>
              rename(county_code = ags) |>
              filter(election_year %in% c(2021, 2025)) |>
              select(-any_of(c(
                "county_name", "area", "population",
                "county_name_21", "emp_cw", "employees",
                "area_cw", "pop_cw", "county_code_21"
              )))) |>
  # Create state variable
  mutate(
    county_code = pad_zero_conditional(county_code, 4),
    state = str_sub(county_code, end = -4)
  ) |>
  relocate(state, .after = election_year)

glimpse(df_harm)

# Also provide area/population for 2025 (same boundaries as 2021)
# 31.12.2024 from the extended county panel
ags25 <- read_rds("data/covars_county/final/cty_area_pop_emp.rds") |>
  filter(year == 2024) |>
  transmute(ags = county_code_21, election_year = 2025, area = area_cty,
            population = round(population_cty * 1000, digits = 0))
ags_area_pop <- bind_rows(ags21, ags25)

# Continue transformation
df_harm <- df_harm |>
  # Keep mapped counties even when turnout inputs are zero or missing.
  # Filtering on those inputs could discard independently known vote counts.
  left_join_check_obs(ags_area_pop, by = c("county_code" = "ags", "election_year")) |>
  mutate(
    area = ifelse(!is.na(area.x), area.x, area.y),
    population = ifelse(!is.na(population.x), population.x, population.y)
  ) |>
  select(-c(area.x, area.y, population.x, population.y))

# Calculate vote share & turnout ------------------------------------------

## First: row sum of votes for all parties
names(df_harm)

row_sums <- df_harm %>%
  # select(-c(far_left, far_left_wLinke, far_right, cdu_csu)) %>%
  select(cdu:zentrum) %>%
  rowSums(na.rm = TRUE)

summary(row_sums)

## Giant row sum?
## I checked and this seems to be units above the municipality level
## But we should maybe still investigate? 

## Merge to data

df_harm <- df_harm %>%
  mutate(
    total_votes = row_sums
  )

df_harm <- df_harm |>
  mutate(
    across(cdu:far_left_w_linke, ~ .x / total_votes),
    turnout = number_voters / eligible_voters
  ) |>
  # Relocate columns
  relocate(turnout, .before = cdu) |>
  relocate(cdu_csu, .after = total_votes)  |>
  relocate(far_right, .after = cdu_csu) |>
  relocate(far_left, .after = far_right) |>
  relocate(far_left_w_linke, .after = far_left) |>
  # relocate(county, .after = state) |>
  relocate(flag_unsuccessful_naive_merge, .after = population) |>
  select(-c(year, state_name, year_cw, id))

names(df_harm)

# Election date ---------------------------------------------------

df_harm <- df_harm |> mutate(election_date = case_when(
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
if (df_harm |> filter(is.na(election_date)) |> nrow() > 0) {
  message("Missing values for election_date")
} else {
  message("No missing values for election_date")
}

glimpse(df_harm)

# AfD to NA for years prior to 2013

df_harm <- df_harm %>%
  mutate(
    afd = ifelse(election_year < 2013, NA, afd)
  )

# inspect total votes vs valid votes
df_harm %>%
  select(valid_votes, total_votes)

# do they ever differ?
inspect <- df_harm %>%
  filter(valid_votes != total_votes) %>%
  select(county_code, election_year, eligible_voters, number_voters, valid_votes, total_votes)
# yes sometimes they do



# Elections after the covariates' last year take that year's values, marked as in
# state_harm_* (BBSR's last year is 31.12.2024).
df_harm <- df_harm |>
  mutate(flag_covars_carried_forward = as.integer(election_year > 2024))

# Hard stop: flag_unsuccessful_naive_merge reaches every harmonised row --------
# (1) 0/1 in every row. (2) Every source row that the rules above moved to
# another code or crosswalk year (incl. Berlin districts -> 11000) is flagged.
# (3) Recomputed from the source rows, a county is flagged iff a flagged source
# row gives it a positive weight.
stopifnot(all(df_harm$flag_unsuccessful_naive_merge %in% c(0, 1)))
flag_remapped <- df_cw |>
  filter(election_year < 2021, year_cw != election_year | ags != substr(id, 1, 5))
stopifnot(nrow(flag_remapped) > 0, all(flag_remapped$flag_unsuccessful_naive_merge == 1))
flag_expected <- df_cw |>
  filter(election_year < 2021) |>
  transmute(county_code = pad_zero_conditional(as.character(county_code_21), 4),
            election_year, pop_cw, flag_unsuccessful_naive_merge) |>
  group_by(county_code, election_year) |>
  summarise(flag_expected = as.numeric(any(flag_unsuccessful_naive_merge == 1 & pop_cw > 0, na.rm = TRUE)),
            .groups = "drop")
flag_chk <- df_harm |>
  filter(election_year < 2021) |>
  select(county_code, election_year, flag_unsuccessful_naive_merge) |>
  full_join(flag_expected, by = c("county_code", "election_year")) |>
  filter(is.na(flag_unsuccessful_naive_merge) | is.na(flag_expected) |
           flag_unsuccessful_naive_merge != flag_expected)
if (nrow(flag_chk) > 0) print(as.data.frame(flag_chk), max = 200)
stopifnot(nrow(flag_chk) == 0)
print(table(df_harm$election_year, df_harm$flag_unsuccessful_naive_merge))
cat("[OK] flag_unsuccessful_naive_merge is 0/1 in every row and matches its source rows\n")

## Save this now:

# Write .csv file
fwrite(df_harm, file = "data/federal_elections/county_level/final/federal_cty_harm.csv")
write_rds(df_harm, file = "data/federal_elections/county_level/final/federal_cty_harm.rds", compress = "gz")



# Inspect -----------------------------------------------------------------

df_harm <- read_rds("data/federal_elections/county_level/final/federal_cty_harm.rds")
names(df_harm)

glimpse(df_harm)

# Eisenach in df_harm? 16016, 16056, 16063
df_harm |>
  filter(county_code == "16016" | county_code == "16056" | county_code == "16063")



insp_harm <- df_harm |>
  filter(county_code == "03101" & election_year == 1994) |>
  mutate(across(cdu:zentrum, ~ .x * total_votes)) |>
  pivot_longer(
    cols = cdu:zentrum,
    names_to = "var",
    values_to = "value"
  ) |>
  filter(value != 0) |>
  select(var, value) |>
  filter(!(var %in% c("far_right", "far_left", "far_left_wLinke", "cdu_csu")))


inspect_unharm <- gerda_read_election_source("data/federal_elections/county_level/final/federal_cty_unharm.rds", keys = c("ags", "year"))

# inspect
names(inspect_unharm)
insp <- inspect_unharm |>
  filter(ags == "03101" & year == 1994) |>
  pivot_longer(
    cols = cdu:zentrum,
    names_to = "var",
    values_to = "value"
  ) |>
  filter(value != 0) |>
  select(var, value)

# duplicates
df_harm |>
  count(county_code, election_year) |>
  filter(n > 1)
# none

### END