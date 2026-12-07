### Clean and combine BTW electoral results at municipality level 1980-2021
# Vincent Heddesheimer, Hanno Hilbig
# Oct, 01, 2024

rm(list=ls())

# Disallow scientific notation: leads to errors when loading data
options(scipen = 999)
pacman::p_load(
  "tidyverse",
  "data.table",
  "haschaR"
)

# conflict filter dplyr, take dplyr::filter!
conflict_prefer("filter", "dplyr")

# Joint mail-in allocation: GERDA_MAILIN_METHOD = "raked" (default) or
# "proportional" (writes federal_muni_unharm_proportional). See
# code/shared/mailin_raking.R.
source("code/shared/mailin_raking.R")
# Joint mail-in districts booked above the county (1994-1998) or across
# Verbandsgemeinden (2002); see code/shared/federal_mailin_pools.R
source("code/shared/federal_mailin_pools.R")
mailin_suffix <- gerda_mailin_suffix()
# municipalities whose postal votes the source counts in another municipality's
# district and that no joint mail-in district could be linked to, per year
# (flag_no_mailin_district; mailin_unlinked() in federal_mailin_pools.R)
unlinked <- list()
# Totals per state of each year's source file, taken right after reading it.
# The end of the script checks the output against them ("Counts kept").
src_totals <- list()
federal_source_totals <- function(d, year) {
  nm <- names(d)
  col <- function(cands) {
    j <- which(nm %in% cands)
    if (length(j) != 1) stop(year, ": expected one source column out of ", paste(cands, collapse = " / "))
    as.numeric(d[[j]])
  }
  tibble(
    state = substr(d$ags, 1, 2),
    A = col(c("A", "Wahlberechtigte (A)")),
    B = col(c("B", "Wähler (B)", "Wählende (B)")),
    inv = col(c("ungültige", "ungültig", "Ungültige", "Ungültig")),
    val = col(c("gültige", "gültig", "Gültige", "Gültig"))
  ) |>
    group_by(state) |>
    summarise(across(c(A, B, inv, val), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
    mutate(election_year = year)
}
# Member rows of joint mail-in districts per state (one per municipality and
# district, before Berlin and Hamburg are aggregated): the valid votes of each
# are rounded once in apply_mailin_raking(), so a state's valid votes may differ
# from the source by at most half a vote per member row.
mailin_members <- list()
mailin_member_rows <- function(long, year) {
  long |>
    dplyr::ungroup() |>
    dplyr::filter(unique_mailin == 0, !is.na(mailin_value), tolower(var) %in% c("gültig", "gültige")) |>
    dplyr::count(state = substr(ags, 1, 2), name = "member_rows") |>
    dplyr::mutate(election_year = year)
}

# Create dataframe to store mail-in descriptives --------------------------

# Create df with election year column number of join mail-in districts
mailin_df <- data.frame(
  election_year = c(1980, 1983, 1987, 1990, 1994, 1998, 2002, 2005, 2009, 2013, 2017, 2021, 2025),
  mailin_join = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
  share = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0,0,0, 0)
)


# 1980 --------------------------------------------------------------------

df80_raw <- fread("data/federal_elections/municipality_level/raw/BTW80/BTW80_Zweitstimmen_Gemeinden.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable BA (Bezirksart) 
  # 0 = Urnenwahlbezirk, 5 = Briefwahlberzirk, 6 = Sonderwahlbezirk, 8 = Bezirke für Wahlberechtigte ohne nähere Angaben
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde),
    eligible_voters_orig = A,
    number_voters_orig = ifelse(BA == 5, 0, B)
  )
src_totals[["1980"]] <- federal_source_totals(df80_raw, 1980)
# 1980 has no joint mail-in districts: a municipality without a mail-in row
# (BA 5) of its own has its postal votes counted elsewhere
unlinked[["1980"]] <- setdiff(unique(df80_raw$ags), df80_raw$ags[df80_raw$BA == 5])
df80 <- df80_raw |>
  # Briefwahl districts (BA 5) keep their reported A (no electorate); until
  # December 2026 A was set to B, counting postal voters twice in eligible_voters.
  relocate(eligible_voters_orig, .before = A) |>
  relocate(number_voters_orig, .before = A) |>
  group_by(ags) |>
  summarise_at(vars(eligible_voters_orig:Sonstige), sum, na.rm = TRUE) |>
  mutate(
    election_year = 1980,
    county = substr(ags, 1 , 5)) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0)))

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin80 <- df80 |> filter(str_ends(ags, "999"))
# no combined mail-in districts
# store in mailin_df
mailin_df[1,2] <- nrow(mailin80)

# Check duplicates
dupl <- df80 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0 duplicates

# 1983 --------------------------------------------------------------------

df83 <- fread("data/federal_elections/municipality_level/raw/BTW83/BTW83_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable WBZ (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    GEM = pad_zero_conditional(GEM, 1, "00"),
    GEM = pad_zero_conditional(GEM, 2, "0"),
    ags = paste0(Land, RB, Kreis, GEM)
  ) 
src_totals[["1983"]] <- federal_source_totals(df83, 1983)


# Summarize all variables by ags & Bezirksart
df83_bezirksarten <- df83 |>
  group_by(ags, BZA) |>
  summarise_at(vars(A:Übrige), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BZA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin83 <- df83_bezirksarten |>
  filter(BZA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df83 <- df83_bezirksarten |>
  group_by(ags) |>
  summarise_at(vars(A:Übrige), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 1983) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin83, 1, 0))


## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin83 <- df83 |> filter(str_ends(ags, "999"))
# 81 combined mail-in districts
# store in mailin_df
mailin_df[2,2] <- nrow(mailin83)

# Load population data
pop83 <- read_excel("data/covars_municipality/raw/municipality_sizes/31121983_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...2`,
    RB = `...3`,
    Kreis = `...4`,
    Gemeinde = `...5`,
    area = `...10`,
    pop = `...11`
  ) |>
  slice(8:8972) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df83 <- df83 |>
  left_join(pop83, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county population & area for ags with unique mailin
  group_by(county, unique_mailin) |>
  mutate(county_pop = sum(pop, na.rm = T),
         county_area = sum(area, na.rm = T),
         county_voters = sum(A, na.rm = T),
         county_blocked = sum(A2, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_pop,
         area_weight = area / county_area,
         voters_weight = A / county_voters,
         eligible_voters_orig = A,
         blocked_weight = A2 / county_blocked,
         blocked_voters_orig = A2
  ) 

# mail-in counties in long format
mailin83_long <- df83 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:UST, county)) |>
  # pivot longer
  pivot_longer(
    cols = A:UST,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df83_long <- df83 |>
  # pivot longer
  pivot_longer(
    cols = A:UST,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin83_long, by = c("county", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df83_long <- apply_mailin_raking(df83_long, pool = c("county"))
unlinked[["1983"]] <- mailin_unlinked(df83_long)
mailin_members[["1983"]] <- mailin_member_rows(df83_long, 1983)
# works!

# Bring back to wide format
df83 <- df83_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999"))

# Check duplicates
dupl <- df83 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0

# 1987 --------------------------------------------------------------------

df87 <- fread("data/federal_elections/municipality_level/raw/BTW87/BTW87_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  )
src_totals[["1987"]] <- federal_source_totals(df87, 1987)

# Verwaltungsgemeinschaften whose postal votes the source counts in the mail-in
# district of one member are pooled like a joint mail-in district, where the
# polling-card test confirms it (federal_vg_pools())
df87$pool <- substr(df87$ags, 1, 5)
vg87 <- federal_vg_pools(df87, vg = "VG", ba = "BA", cards = df87$A2 + df87$A3, voters = "B")
df87 <- vg87$raw |> select(-pool)

# Summarize all variables by ags & Bezirksart
df87_bezirksarten <- df87 |>
  group_by(ags, BA) |>
  summarise_at(vars(A:Patrioten), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin87 <- df87_bezirksarten |>
  filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df87 <- df87_bezirksarten |>
  group_by(ags) |>
  summarise_at(vars(A:Patrioten), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 1987) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin87, 1, 0))


## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin87 <- df87 |> filter(str_ends(ags, "999"))
# 86 combined mail-in districts
# store in mailin_df (the source's codes, without the VG pools)
mailin_df[3,2] <- sum(!grepl("V", mailin87$ags))

# Load population data
pop87 <- read_excel("data/covars_municipality/raw/municipality_sizes/31121987_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...2`,
    RB = `...3`,
    Kreis = `...4`,
    Gemeinde = `...5`,
    area = `...10`,
    pop = `...11`
  ) |>
  slice(8:8964) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df87 <- df87 |>
  left_join(pop87, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # mail-in pool: the county, or the Verwaltungsgemeinschaft (federal_vg_pools())
  left_join(vg87$map, by = "ags") |>
  mutate(pool = coalesce(pool, county)) |>
  # calculate pool population & area for ags with unique mailin
  group_by(pool, unique_mailin) |>
  mutate(county_pop = sum(pop, na.rm = T),
         county_area = sum(area, na.rm = T),
         county_voters = sum(A, na.rm = T),
         county_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_pop,
         area_weight = area / county_area,
         voters_weight = A / county_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_blocked,
         blocked_voters_orig = A2 + A3
  )

# mail-in counties in long format
mailin87_long <- df87 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:Patrioten, pool)) |>
  # pivot longer
  pivot_longer(
    cols = A:Patrioten,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df87_long <- df87 |>
  # pivot longer
  pivot_longer(
    cols = A:Patrioten,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin87_long, by = c("pool", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df87_long <- apply_mailin_raking(df87_long, pool = c("pool"))
unlinked[["1987"]] <- mailin_unlinked(df87_long)
mailin_members[["1987"]] <- mailin_member_rows(df87_long, 1987)
# works!

# Bring back to wide format
df87 <- df87_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999"))

# Check duplicates
dupl <- df87 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0


# 1990 --------------------------------------------------------------------

df90 <- fread("data/federal_elections/municipality_level/raw/BTW90/BTW90_Zweitstimmen_Wahlbezirke.csv") |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    # Verbandsgemeinde & Gemeinde in same column: separate and only take Gemeinde for ags
    VG = ifelse(nchar(`Verbandsgemeinde und Gemeinde`) > 3, str_sub(`Verbandsgemeinde und Gemeinde`, end = -4), 0),
    Gem = ifelse(nchar(`Verbandsgemeinde und Gemeinde`) <= 3, `Verbandsgemeinde und Gemeinde`, str_sub(`Verbandsgemeinde und Gemeinde`, start = -3)),
    Gem = pad_zero_conditional(Gem, 1, "00"),
    Gem = pad_zero_conditional(Gem, 2, "0"),
    ags = paste0(Land, Regierungsbezirk, Kreis, Gem)
  )
src_totals[["1990"]] <- federal_source_totals(df90, 1990)

# Verwaltungsgemeinschaften whose postal votes the source counts in the mail-in
# district of one member are pooled like a joint mail-in district, where the
# polling-card test confirms it (federal_vg_pools())
df90$pool <- substr(df90$ags, 1, 5)
vg90 <- federal_vg_pools(df90, vg = "VG", ba = "Bezirksart",
                         cards = df90$`Wahlberechtigte mit Sperrvermerk (A2)` + df90$`Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`,
                         voters = "Wähler (B)")
df90 <- vg90$raw |> select(-pool)

# Summarize all variables by ags & Bezirksart
df90_bezirksarten <- df90 |>
  group_by(ags, Bezirksart) |>
  summarise_at(vars(`Wahlberechtigte (A)`:VAA), sum, na.rm = TRUE)  |>
  mutate(number_voters_orig = ifelse(Bezirksart == 5, 0, `Wähler (B)`)) |>
  relocate(number_voters_orig, .before = `Wähler (B)`)

# Get ags that have their own mailin data
ags_w_mailin90 <- df90_bezirksarten |>
  filter(Bezirksart == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df90 <- df90_bezirksarten |>
  group_by(ags) |>
  summarise_at(vars(`Wahlberechtigte (A)`:VAA), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 1990) |>
  # one ags does not have any values
  filter(ags != "01000000") |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin90, 1, 0))

# read in leitband
leitband90 <- fread("data/federal_elections/municipality_level/raw/BTW90/BTW90_Leitband.csv") |>
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    # Verbandsgemeinde & Gemeinde in same column: separate and only take Gemeinde for ags
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, Regierungsbezirk, Kreis, Gemeinde)
  )

## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin90 <- df90 |> filter(str_ends(ags, "999"))
# 257 combined mail-in districts
# store in mailin_df
mailin_df[4,2] <- sum(!grepl("V", mailin90$ags))


# Load population data
pop90 <- read_excel("data/covars_municipality/raw/municipality_sizes/31121990_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...2`,
    RB = `...3`,
    Kreis = `...4`,
    Gemeinde = `...5`,
    area = `...10`,
    pop = `...11`
  ) |>
  slice(8:16796) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df90 <- df90 |>
  left_join(pop90, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # mail-in pool: the county, or the Verwaltungsgemeinschaft (federal_vg_pools())
  left_join(vg90$map, by = "ags") |>
  mutate(pool = coalesce(pool, county)) |>
  # calculate pool population & area for ags with unique mailin
  group_by(pool, unique_mailin) |>
  mutate(county_pop = sum(pop, na.rm = T),
         county_area = sum(area, na.rm = T),
         county_voters = sum(`Wahlberechtigte (A)`, na.rm = T),
         county_blocked = sum(`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_pop,
         area_weight = area / county_area,
         voters_weight = `Wahlberechtigte (A)` / county_voters,
         eligible_voters_orig = `Wahlberechtigte (A)`,
         blocked_weight = (`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`) / county_blocked,
         blocked_voters_orig = `Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`
  )

# mail-in counties in long format
mailin90_long <- df90 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(`Wahlberechtigte (A)`:VAA,pool)) |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:VAA,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df90_long <- df90 |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:VAA,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin90_long, by = c("pool", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df90_long <- apply_mailin_raking(df90_long, pool = c("pool"))
unlinked[["1990"]] <- mailin_unlinked(df90_long)
mailin_members[["1990"]] <- mailin_member_rows(df90_long, 1990)
# works!

# Bring back to wide format
df90 <- df90_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999"))

# Check duplicates
dupl <- df90 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0


# inspect
names(df90)
df90_insp <- df90 |>
  filter(ags == "12004000") |>
  pivot_longer(
    cols = `CDU/CSU`:VAA,
    names_to = "var",
    values_to = "value"
  ) |>
  filter(value != 0) |>
  select(var, value)


# 1994 --------------------------------------------------------------------

df94 <- fread("data/federal_elections/municipality_level/raw/BTW94/BTW94_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) 
src_totals[["1994"]] <- federal_source_totals(df94, 1994)

# State-level joint mail-in districts: pooled per Wahlkreis (issue #12)
# Corrections from the polling-card test (PR #15): the two boards of Wahlkreis
# 295 booked on 15352 (1,974 voters, 41 polling cards there) are those of 15260
# (0.59 alone, 0.96 together). In Wahlkreis 283, 15370 (0.77) and 15363 (1.06)
# are pooled (0.94). In Wahlkreis 312 most postal votes of 14083 and 14089 are
# counted in other municipalities' own mail-in districts (14083120: 3,829 mail-in
# voters, 1,331 polling cards), so the state-level boards go to 14075 (0.97).
# (federal_wk_pool_fixes in federal_mailin_pools.R; 02_federal_cty_harm.R uses
# the same pools)
pools94 <- federal_wk_pools(df94, wk = "Wahlkreis", ba = "Bezirksart", fix = federal_wk_pool_fixes[["1994"]])
df94 <- pools94$raw

# Verwaltungsgemeinschaften whose postal votes the source counts in the mail-in
# district of one member are pooled like a joint mail-in district, where the
# polling-card test confirms it (federal_vg_pools())
df94$pool <- coalesce(pools94$map$pool[match(df94$ags, pools94$map$ags)], substr(df94$ags, 1, 5))
vg94 <- federal_vg_pools(df94, vg = "VG", ba = "Bezirksart", cards = df94$A2 + df94$A3, voters = "B")
df94 <- vg94$raw |> select(-pool)

# also read leitband
leitband94 <- read_delim("data/federal_elections/municipality_level/raw/BTW94/BTW94_Leitband.txt",
                         delim = ";", 
                         locale = locale(encoding = "Latin1"), 
                         col_names = TRUE) |>
  mutate(
    ags = paste0(Land, RB, Kreis, Gemeinde)
  )

# Summarize all variables by ags & Bezirksart
df94_bezirksarten <- df94 |>
  group_by(ags, Bezirksart) |>
  summarise_at(vars(A:`STATT Partei`), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(Bezirksart == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin94 <- df94_bezirksarten |>
  filter(Bezirksart == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df94 <- df94_bezirksarten |>
  group_by(ags) |>
  summarise_at(vars(A:`STATT Partei`), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 1994) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin94, 1, 0))



## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin94 <- df94 |> filter(str_ends(ags, "999"))
# 115 combined mail-in districts
# store in mailin_df
# count each state-level code once, as before the Wahlkreis split (federal_wk_pools())
mailin_df[5,2] <- pools94$n_codes


# Load population data
pop94 <- read_excel("data/covars_municipality/raw/municipality_sizes/31121994_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(8:16691) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df94 <- df94 |>
  left_join(pop94, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # mail-in pool: the county, or the state and Wahlkreis (federal_wk_pools())
  left_join(bind_rows(pools94$map, vg94$map), by = "ags") |>
  mutate(pool = coalesce(pool, county)) |>
  # calculate pool population & area for ags with unique mailin
  group_by(pool, unique_mailin) |>
  mutate(county_pop = sum(pop, na.rm = T),
         county_area = sum(area, na.rm = T),
         county_voters = sum(A, na.rm = T),
         county_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_pop,
         area_weight = area / county_area,
         voters_weight = A / county_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_blocked,
         blocked_voters_orig = A2 + A3
  )

# mail-in counties in long format
mailin94_long <- df94 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:`STATT Partei`,pool)) |>
  # pivot longer
  pivot_longer(
    cols = A:`STATT Partei`,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df94_long <- df94 |>
  # pivot longer
  pivot_longer(
    cols = A:`STATT Partei`,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin94_long, by = c("pool", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df94_long <- apply_mailin_raking(df94_long, pool = c("pool"))
unlinked[["1994"]] <- mailin_unlinked(df94_long)
mailin_members[["1994"]] <- mailin_member_rows(df94_long, 1994)
# works!

# Bring back to wide format
df94 <- df94_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999")) |>
  select(-pool)

# Check duplicates
dupl <- df94 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0

# 1998 --------------------------------------------------------------------

df98 <- fread("data/federal_elections/municipality_level/raw/BTW98/BTW98_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  )
src_totals[["1998"]] <- federal_source_totals(df98, 1998)

# State-level joint mail-in districts: pooled per Wahlkreis (issue #12)
pools98 <- federal_wk_pools(df98, wk = "Wahlkreis", ba = "Bezirksart")
df98 <- pools98$raw

# Verwaltungsgemeinschaften whose postal votes the source counts in the mail-in
# district of one member are pooled like a joint mail-in district, where the
# polling-card test confirms it (federal_vg_pools())
df98$pool <- coalesce(pools98$map$pool[match(df98$ags, pools98$map$ags)], substr(df98$ags, 1, 5))
vg98 <- federal_vg_pools(df98, vg = "VG", ba = "Bezirksart", cards = df98$A2 + df98$A3, voters = "B")
df98 <- vg98$raw |> select(-pool)

# also read leitband
leitband98 <- read_delim("data/federal_elections/municipality_level/raw/BTW98/BTW98_Leitband.txt",
                         delim = ";", 
                         locale = locale(encoding = "Latin1"), 
                         col_names = TRUE) |>
  mutate(
    ags = paste0(Land, RB, Kreis, Gemeinde)
  )


# Summarize all variables by ags & Bezirksart
df98_bezirksarten <- df98 |>
  group_by(ags, Bezirksart) |>
  summarise_at(vars(A:PSG), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(Bezirksart == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin98 <- df98_bezirksarten |>
  filter(Bezirksart == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df98 <- df98_bezirksarten |>
  group_by(ags) |>
  summarise_at(vars(A:PSG), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 1998) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin98, 1, 0))



## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin98 <- df98 |> filter(str_ends(ags, "999"))
# 115 combined mail-in districts
# store in mailin_df
# count each state-level code once, as before the Wahlkreis split (federal_wk_pools())
mailin_df[6,2] <- n_distinct(paste0(substr(mailin98$ags[!grepl("V", mailin98$ags)], 1, 5), "999"))

# Load population data
pop98 <- read_excel("data/covars_municipality/raw/municipality_sizes/31121998_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(8:16470) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df98 <- df98 |>
  left_join(pop98, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # mail-in pool: the county, or the state and Wahlkreis (federal_wk_pools())
  left_join(bind_rows(pools98$map, vg98$map), by = "ags") |>
  mutate(pool = coalesce(pool, county)) |>
  # calculate pool population & area for ags with unique mailin
  group_by(pool, unique_mailin) |>
  mutate(county_pop = sum(pop, na.rm = T),
         county_area = sum(area, na.rm = T),
         county_voters = sum(A, na.rm = T),
         county_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_pop,
         area_weight = area / county_area,
         voters_weight = A / county_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_blocked,
         blocked_voters_orig = A2 + A3
  )

# mail-in counties in long format
mailin98_long <- df98 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:PSG,pool)) |>
  # pivot longer
  pivot_longer(
    cols = A:PSG,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df98_long <- df98 |>
  # pivot longer
  pivot_longer(
    cols = A:PSG,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin98_long, by = c("pool", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df98_long <- apply_mailin_raking(df98_long, pool = c("pool"))
unlinked[["1998"]] <- mailin_unlinked(df98_long)
mailin_members[["1998"]] <- mailin_member_rows(df98_long, 1998)
# works!

# Bring back to wide format
df98 <- df98_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999")) |>
  select(-pool)

# Check duplicates
dupl <- df98 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0


# inspect
df98_insp <- df98 |>
  filter(ags == "05111000") |>
  pivot_longer(
    cols = SPD:PSG,
    names_to = "var",
    values_to = "value"
  ) |>
  filter(value != 0) |>
  select(var, value)



# 2002 --------------------------------------------------------------------

df02 <- fread("data/federal_elections/municipality_level/raw/BTW02/BTW02_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(L, 1),
    Kreis = pad_zero_conditional(KR, 1),
    GEM = pad_zero_conditional(GEM, 1, "00"),
    GEM = pad_zero_conditional(GEM, 2, "0"),
    ags = paste0(Land, RB, Kreis, GEM)
  ) 
src_totals[["2002"]] <- federal_source_totals(df02, 2002)

# inspect <- df02 |> select(ags, VG, BZA)

# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere Gemeinden dar.
# Diese sind an der Gemeindekennziffer „999“ zu erkennen. 
# Das Feld „Verbandsgemeinde“ enthält in diesen Fällen folgende Schlüsselnummern:
#   - Wenn alle Gemeinden dem gleichen Verband angehören den amtlichen Verbands-gemeindeschlüssel.
#   - Wenn die Gemeinden nicht dem gleichen Verband angehören, wurden die ersten beiden Stellen 
#     durch eine Ziffernkombination ersetzt, die für alle Gemeinden, die einen gemeinsamen
#     Briefwahlvorstand gebildet haben, identisch ist und die letzten beiden Stellen des V
#     erbandsgemeindeschlüssels beibehalten.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. These can be identified by the municipality code 
# number "999". In these cases, the field "Verbandsgemeinde" contains 
# the following key numbers:
# - If all municipalities belong to the same association, the official
#   association municipality key.
# - If the municipalities do not belong to the same association, the 
#   first two digits have been replaced by a combination of digits 
#   that is identical for all municipalities that have formed a joint 
#   postal voting committee and the last two digits of the association
#   municipality key have been retained.

# Summarize all variables by ags & Bezirksart
df02_vg_bezirksarten <- df02 |>
  group_by(ags, VG, BZA) |>
  summarise_at(vars(A:Schill), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BZA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin02 <- df02_vg_bezirksarten |>
  filter(BZA == 5) |>
  # remove ags == 16073077: has both unique mail in and shared mail in
  filter(ags != "16073077") |>
  pull(ags)
  
  

# Summarize variables for all ags and create variable for whether ags had unique mailin
df02 <- df02_vg_bezirksarten |>
  group_by(ags, VG) |>
  summarise_at(vars(A:Schill), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2002) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin02, 1, 0))

# Joint boards across Verbandsgemeinden (VG "xx99"): members get the board's VG
# code (issue #12)
df02 <- federal_vg_cross_pools(df02)



## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin02 <- df02 |> 
  select(ags) |>
  distinct() |>
  filter(str_ends(ags, "999"))
# 184 combined mail-in districts
# store in mailin_df
mailin_df[7,2] <- nrow(mailin02)

# Load population data
pop02 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122002_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(8:15411) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df02 <- df02 |>
  left_join(pop02, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area for ags with unique mailin
  group_by(county, VG, unique_mailin) |>
  mutate(county_vg_pop = sum(pop, na.rm = T),
         county_vg_area = sum(area, na.rm = T),
         county_vg_voters = sum(A, na.rm = T),
         county_vg_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_vg_pop,
         area_weight = area / county_vg_area,
         voters_weight = A / county_vg_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_vg_blocked,
         blocked_voters_orig = A2 + A3
  )

# # Inspect
inspect <- df02 |>
  filter(county == "16073") |>
  select(ags, VG, unique_mailin, A2, A3, county_vg_blocked, blocked_weight, blocked_voters_orig)
# works!

# mail-in counties in long format
mailin02_long <- df02 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:Schill,county, VG)) |>
  # pivot longer
  pivot_longer(
    cols = A:Schill,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df02_long <- df02 |>
  # pivot longer
  pivot_longer(
    cols = A:Schill,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin02_long, by = c("county", "VG", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df02_long <- apply_mailin_raking(df02_long, pool = c("county", "VG"))
unlinked[["2002"]] <- mailin_unlinked(df02_long)
mailin_members[["2002"]] <- mailin_member_rows(df02_long, 2002)
# # Inspect
# inspect <- df02_long |> filter(county == "01053")
# # works!

# Bring back to wide format
df02 <- df02_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999")) |>
  select(-VG)

# Check duplicates
dupl <- df02 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0

# 2005 --------------------------------------------------------------------

df05 <- fread("data/federal_elections/municipality_level/raw/BTW05/BTW05_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Ld, 1),
    Kreis = pad_zero_conditional(Kr, 1),
    Gem = pad_zero_conditional(Gem, 1, "00"),
    Gem = pad_zero_conditional(Gem, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gem)
  ) 
src_totals[["2005"]] <- federal_source_totals(df05, 2005)

# inspect <- df05 |> select(ags, BWBez, BA)

# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere 
# Gemeinden dar. Alle Gemeinden eines Kreises, die einen gemeinsamen 
# Briefwahlvorstand bilden, erhalten im zusätzlichen Feld EF7 
# „Briefwahlzugehörigkeit“ die gleiche 2-stellige Ziffer. Der 
# Briefwahl-bezirk selbst ist an der Gemeindekennziffer „999“ zu 
# erkennen. Der 4-stellige Verbands-gemeindeschlüssel dieses Bezirks 
# entspricht, wenn alle Gemeinden dem gleichen Verband angehören, 
# deren Verbandsgemeindeschlüssel. Andernfalls wurde als Schlüssel 
# „0000“ eingesetzt.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. All municipalities in a district that form a joint 
# postal voting district are given the same 2-digit number in the 
# additional field EF7 "Postal voting affiliation". The postal voting 
# district itself can be identified by the municipality code number 
# "999". The 4-digit association municipality key of this district 
# corresponds, if all municipalities belong to the same association, 
# to their association municipality key. Otherwise, "0000" was used 
# as the key.


# Summarize all variables by ags & BWBez & Bezirksart
df05_bezirksarten <- df05 |>
  group_by(ags, BWBez, BA) |>
  summarise_at(vars(A:`Pro DM`), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)

# Get ags that have their own mailin data
ags_w_mailin05 <- df05_bezirksarten |>
  filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df05 <- df05_bezirksarten |>
  group_by(ags, BWBez) |>
  summarise_at(vars(A:`Pro DM`), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2005) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin05, 1, 0))


# Check duplicates
dupl <- df05 |>
  count(ags, election_year) |>
  filter(n>1)

## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin05 <- df05 |> 
  select(ags) |>
  distinct() |>
  filter(str_ends(ags, "999"))
# 186 combined mail-in districts
# store in mailin_df
mailin_df[8,2] <- nrow(mailin05)

# Load population data
pop05 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122005_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(8:14427) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df05 <- df05 |>
  left_join(pop05, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(A, na.rm = T),
         county_bwbez_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = A / county_bwbez_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_bwbez_blocked,
         blocked_voters_orig = A2 + A3
  )

# # Inspect
# inspect <- df05 |>
#   filter(county == "01053") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!

# mail-in counties in long format
mailin05_long <- df05 |> 
  filter(str_ends(ags, "999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:`Pro DM`,county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = A:`Pro DM`,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df05_long <- df05 |>
  # pivot longer
  pivot_longer(
    cols = A:`Pro DM`,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin05_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df05_long <- apply_mailin_raking(df05_long, pool = c("county", "BWBez"))
unlinked[["2005"]] <- mailin_unlinked(df05_long)
mailin_members[["2005"]] <- mailin_member_rows(df05_long, 2005)
# # Inspect
# inspect <- df05_long |> filter(county == "01053")
# # works!

# Bring back to wide format
df05 <- df05_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "999")) |>
  select(-BWBez)

# Check duplicates
dupl <- df05 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 0


# 2009 --------------------------------------------------------------------

df09 <- fread("data/federal_elections/municipality_level/raw/BTW09/BTW09_Zweitstimmen Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  rename(BWBez = `BW-Bez`) |>
  mutate(across(A:RENTNER, ~ as.numeric(.x)))
src_totals[["2009"]] <- federal_source_totals(df09, 2009)

inspect <- df09 |> select(ags, BWBez, BA)

### 
# When running the code as for the previous years, there are 
# three ags for which there is a multi mail-in district but also a 
# unique mail-in district.
# This creates duplicates if this is not accounted for.
# 12064044, 15089310, 16071003
# Therefore, the code that follows is different from the code before.


# Create ags_bw_bez indicator
#df09 <- df09 |> mutate(ags_bwbez = paste0(ags, "_", BWBez))

# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere
# Gemeinden dar. Alle Gemeinden eines Kreises, die einen gemeinsamen 
# Briefwahlvorstand bilden, erhalten im zusätzlichen Feld EF7 
# „Briefwahlzugehörigkeit“ die gleiche 2-stellige Ziffer. Der 
# Briefwahlbezirk selbst ist an der Gemeindekennziffer „999“ (in 
# einigen Fällen auch „996“, „997“ oder „998“) zu erkennen. Der 
# 4-stellige Verbandsgemeindeschlüssel dieses Bezirks entspricht,
# wenn alle Gemeinden dem gleichen Verband angehören, deren 
# Verbandsgemeindeschlüssel. Andernfalls setzt er sich zusammen aus
# den Ziffern „11“ und dem Eingabefeld EF7.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. All municipalities of a district that form a 
# joint absentee ballot committee are given the same additional field 
# EF7 "Absentee ballot affiliation" the same 2-digit number. The 
# postal voting district itself can be identified by the municipality 
# code "999" (in some cases also "996", "997" or "998"). The 4-digit 
# association municipality code of this district corresponds, if all 
# municipalities belong to the same association, their association 
# municipality key. Otherwise it is composed of the digits "11" and 
# the input field EF7.

# Summarize all variables by ags & BWBez & Bezirksart
df09_bezirksarten <- df09 |>
  group_by(ags, BWBez, BA) |>
  summarize_at(vars(A:RENTNER), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)
# |>
#   select(-c(Wkr:Gemeinde, Wbz))

# Get ags that have their own mailin data
ags_w_mailin09 <- df09_bezirksarten |>
  #mutate(ags_bwbez = paste0(ags, "_", BWBez)) |>
  filter(BA == 5) |>
  #pull(ags_bwbez) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df09 <- df09_bezirksarten |>
  group_by(ags, BWBez) |>
  summarize_at(vars(A:RENTNER), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2009) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(
    unique_mailin = ifelse(ags %in% ags_w_mailin09, 1, 0)
  )

# Check duplicates
dupl <- df09 |>
  count(ags, election_year) |>
  filter(n>1)

## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin09 <- df09 |> 
  select(ags) |>
  distinct() |>
  # Mail-in districts end in 996/..7/8/9
  filter(str_ends(ags, "996|997|998|999"))
# 160 combined mail-in districts
# store in mailin_df
mailin_df[9,2] <- nrow(mailin09)

# Load population data
pop09 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122009_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(9:17173) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df09 <- df09 |>
  left_join(pop09, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(A, na.rm = T),
         county_bwbez_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = A / county_bwbez_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_bwbez_blocked,
         blocked_voters_orig = A2 + A3
  )

# # Inspect
# inspect <- df09 |>
#   filter(county == "01093") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!

# mail-in counties in long format
mailin09_long <- df09 |> 
  filter(str_ends(ags, "996|997|998|999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:RENTNER, county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = A:RENTNER,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df09_long <- df09 |>
  # pivot longer
  pivot_longer(
    cols = A:RENTNER,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin09_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df09_long <- apply_mailin_raking(df09_long, pool = c("county", "BWBez"))
unlinked[["2009"]] <- mailin_unlinked(df09_long)
mailin_members[["2009"]] <- mailin_member_rows(df09_long, 2009)
# Inspect
inspect <- df09_long |> filter(county == "01053")
# works!

# Bring back to wide format
df09 <- df09_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "996|997|998|999")) |>
  select(-BWBez)

# Check duplicates
dupl <- df09 |>
  count(ags, election_year) |>
  filter(n>1) |>
  pull(ags)
length(dupl)

# Sum up
df09 <- df09 |>
  group_by(ags) |>
  arrange(unique_mailin) |>
  summarise(
    election_year = first(election_year),
    county = first(county),
    unique_mailin = max(unique_mailin),
    area = first(area),
    pop = first(pop),
    county_bwbez_pop = first(county_bwbez_pop),
    county_bwbez_area = first(county_bwbez_area),
    county_bwbez_voters = first(county_bwbez_voters),
    county_bwbez_blocked = first(county_bwbez_blocked),
    area_weight = first(area_weight),
    pop_weight = first(pop_weight),
    voters_weight = first(voters_weight),
    blocked_weight = first(blocked_weight),
    across(eligible_voters_orig:RENTNER, ~ sum(.x, na.rm = TRUE))
  ) |>
  mutate(unique_multi_mailin = ifelse(ags %in% dupl, 1, 0))
# Check duplicate ags
df09 |> count(ags) |> filter(n>1)
# Works


# 2013 --------------------------------------------------------------------

df13 <- fread("data/federal_elections/municipality_level/raw/BTW13/BTW13_Zweitstimmen_Wahlbezirke.txt", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  rename(BWBez = `BW-Bez`)
src_totals[["2013"]] <- federal_source_totals(df13, 2013)

inspect <- df13 |> select(ags, BWBez, BA)

### 
# When running the code as for the previous years, there is 
# one ags for which there is a multi mail-in district but also a 
# unique mail-in district.
# This creates duplicates if this is not accounted for.
# 16064074
# Therefore, the code that follows is different from the code before.

# Create ags_bw_bez indicator
# df13 <- df13 |> mutate(ags_bwbez = paste0(ags, "_", BWBez))

# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere
# Gemeinden dar. Alle Gemeinden eines Kreises, die einen gemeinsamen 
# Briefwahlvorstand bilden, erhalten im zusätzlichen Feld EF7 
# „Briefwahlzugehörigkeit“ die gleiche 2-stellige Ziffer. Der 
# Briefwahlbezirk selbst ist an der Gemeindekennziffer „999“ (in 
# einigen Fällen auch „996“, „997“ oder „998“) zu erkennen. Der 
# 4-stellige Verbandsgemeindeschlüssel dieses Bezirks entspricht,
# wenn alle Gemeinden dem gleichen Verband angehören, deren 
# Verbandsgemeindeschlüssel. Andernfalls setzt er sich zusammen aus
# den Ziffern „11“ und dem Eingabefeld EF7.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. All municipalities of a district that form a 
# joint absentee ballot committee are given the same additional field 
# EF7 "Absentee ballot affiliation" the same 2-digit number. The 
# postal voting district itself can be identified by the municipality 
# code "999" (in some cases also "996", "997" or "998"). The 4-digit 
# association municipality code of this district corresponds, if all 
# municipalities belong to the same association, their association 
# municipality key. Otherwise it is composed of the digits "11" and 
# the input field EF7.

# Summarize all variables by ags & BWBez & Bezirksart
df13_bezirksarten <- df13 |>
  group_by(ags, BWBez, BA) |>
  summarize_at(vars(A:`Die PARTEI`), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, B)) |>
  relocate(number_voters_orig, .before = B)
# |>
#   select(-c(Wkr:Gemeinde, Wbz))

# Get ags that have their own mailin data
ags_w_mailin13 <- df13_bezirksarten |>
  filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df13 <- df13_bezirksarten |>
  group_by(ags, BWBez) |>
  summarize_at(vars(A:`Die PARTEI`), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2013) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(
    #ags_bwbez = paste0(ags, "_", BWBez),
    unique_mailin = ifelse(ags %in% ags_w_mailin13, 1, 0)
  )


## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin13 <- df13 |> 
  select(ags) |>
  distinct() |>
  # Mail-in districts end in 996/..7/8/9
  filter(str_ends(ags, "996|997|998|999"))
# 144 combined mail-in districts
# store in mailin_df
mailin_df[10,2] <- nrow(mailin13)

# Load population data
pop13 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122013_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(9:16272) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df13 <- df13 |>
  left_join(pop13, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(A, na.rm = T),
         county_bwbez_blocked = sum(A2 + A3, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = A / county_bwbez_voters,
         eligible_voters_orig = A,
         blocked_weight = (A2 + A3) / county_bwbez_blocked,
         blocked_voters_orig = A2 + A3
  )

# # Inspect
# inspect <- df13 |>
#   filter(county == "01133") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!

# mail-in counties in long format
mailin13_long <- df13 |> 
  filter(str_ends(ags, "996|997|998|999")) |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(A:`Die PARTEI`, county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = A:`Die PARTEI`,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df13_long <- df13 |>
  # pivot longer
  pivot_longer(
    cols = A:`Die PARTEI`,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin13_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df13_long <- apply_mailin_raking(df13_long, pool = c("county", "BWBez"))
unlinked[["2013"]] <- mailin_unlinked(df13_long)
mailin_members[["2013"]] <- mailin_member_rows(df13_long, 2013)
# # Inspect
# inspect <- df13_long |> filter(county == "01053")
# # works!

# Bring back to wide format
df13 <- df13_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(!str_ends(ags, "996|997|998|999")) |>
  select(-BWBez)

# Check duplicates
dupl <- df13 |>
  count(ags, election_year) |>
  filter(n>1) |>
  pull(ags)
length(dupl) # 1

# Sum up
df13 <- df13 |>
  group_by(ags) |>
  arrange(unique_mailin) |>
  summarise(
    election_year = first(election_year),
    county = first(county),
    unique_mailin = max(unique_mailin),
    area = first(area),
    pop = first(pop),
    county_bwbez_pop = first(county_bwbez_pop),
    county_bwbez_area = first(county_bwbez_area),
    county_bwbez_voters = first(county_bwbez_voters),
    county_bwbez_blocked = first(county_bwbez_blocked),
    area_weight = first(area_weight),
    pop_weight = first(pop_weight),
    voters_weight = first(voters_weight),
    blocked_weight = first(blocked_weight),
    across(eligible_voters_orig:`Die PARTEI`, ~ sum(.x, na.rm = TRUE))
  ) |>
  mutate(unique_multi_mailin = ifelse(ags %in% dupl, 1, 0))
# Check duplicate ags
df13 |>
  count(ags) |>
  filter(n>1) # 0
# Works


# 2017 --------------------------------------------------------------------

df17 <- fread("data/federal_elections/municipality_level/raw/BTW17/btw17_wbz_zweitstimmen.csv", encoding = 'Latin-1') |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, Regierungsbezirk, Kreis, Gemeinde)
  ) |>
  rename(BWBez = `Kennziffer Briefwahlzugehörigkeit`,
         BA = Bezirksart)
src_totals[["2017"]] <- federal_source_totals(df17, 2017)

inspect <- df17 |> select(ags, BWBez, BA)

names(df17)

inspect <- df17 |>
  filter(str_starts(ags, "07133") & BWBez == "08") |>
  select(ags, BWBez, BA, `Wahlberechtigte (A)`,
         `Wahlberechtigte mit Sperrvermerk (A2)`,
         `Wähler (B)`)


# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere
# Gemeinden dar. Alle Gemeinden eines Kreises, die einen gemeinsamen 
# Briefwahlvorstand bilden, erhalten im zusätz-lichen Feld EF7 
# „Briefwahlzugehörigkeit“ die gleiche 2-stellige Ziffer. Die 
# Gemeindekennziffer der gemeinsamen Briefwahlbezirke setzt sich 
# zusammen aus der Ziffer „9“ und dieser 2-stelligen Ziffer. Der 
# 4-stellige Verbandsgemeindeschlüssel dieses Bezirks entspricht, 
# wenn alle Gemeinden dem gleichen Verband angehören, deren 
# Verbandsgemeindeschlüssel. Andernfalls setzt er sich zusammen aus
# den Ziffern „11“ und der 2-stelligen Briefwahlzugehörigkeits-Ziffer.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. All municipalities of a district that form a 
# joint postal voting district receive the same 2-digit number in the 
# additional field EF7 "Postal voting affiliation". The municipality 
# code number of the joint postal voting districts is composed of the 
# digit "9" and this 2-digit number. The 4-digit association 
# municipality code of this district corresponds, if all 
# municipalities belong to the same association, to their association 
# municipality code. Otherwise, it is composed of the digits "11" and 
# the 2-digit absentee ballot affiliation code.

# Summarize all variables by ags & BWBez & Bezirksart
df17_bezirksarten <- df17 |>
  group_by(ags, BWBez, BA) |>
  summarise_at(vars(`Wahlberechtigte (A)`:`V-Partei³`), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, `Wähler (B)`)) |>
  relocate(number_voters_orig, .before = `Wähler (B)`) 

# Get ags that have their own mailin data
ags_w_mailin17 <- df17_bezirksarten |>
  filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df17 <- df17_bezirksarten |>
  group_by(ags, BWBez) |>
  summarise_at(vars(`Wahlberechtigte (A)`:`V-Partei³`), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2017) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin17, 1, 0))


## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin17 <- df17 |> 
  # Mail-in districts have 9 as third to last place
  filter(str_sub(ags, -3, -3) == "9")
# 707 combined mail-in districts
# store in mailin_df
mailin_df[11,2] <- nrow(mailin17)

# Load population data
pop17 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122017_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(9:16132) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# duplicates
df17 |>
  count(ags) |>
  filter(n>1)
# Berlin has duplicates

# Merge with BTW data
df17 <- df17 |>
  left_join(pop17, by = "ags") |>
  # calculate county population & area
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(`Wahlberechtigte (A)`, na.rm = T),
         county_bwbez_blocked = sum(`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = `Wahlberechtigte (A)` / county_bwbez_voters,
         eligible_voters_orig = `Wahlberechtigte (A)`,
         blocked_weight = (`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`) / county_bwbez_blocked,
         blocked_voters_orig = `Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`
  )



# # Inspect
# inspect <- df17 |>
#   filter(county == "01173") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!

# mail-in counties in long format
mailin17_long <- df17 |> 
  filter(str_sub(ags, -3, -3) == "9") |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(`Wahlberechtigte (A)`:`V-Partei³`, county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:`V-Partei³`,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df17_long <- df17 |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:`V-Partei³`,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin17_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df17_long <- apply_mailin_raking(df17_long, pool = c("county", "BWBez"))
unlinked[["2017"]] <- mailin_unlinked(df17_long)
mailin_members[["2017"]] <- mailin_member_rows(df17_long, 2017)
# # Inspect
# inspect <- df17_long |> filter(county == "01053")
# # works!

# Bring back to wide format
df17 <- df17_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(str_sub(ags, -3, -3) != "9") |>
  select(-BWBez)

# Check duplicates
dupl <- df17 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl) # 14
duplicates <- df17 |>
  filter(ags %in% dupl$ags)

### 
# Berlin ags have multiple multi mail-in districts causing duplicates.
# Therefore, the code that follows is different from the code before.

# Sum up
df17 <- df17 |>
  group_by(ags) |>
  mutate_at(vars(eligible_voters_orig:`V-Partei³`, county_bwbez_voters, county_bwbez_blocked), sum, na.rm = TRUE) |>
  ungroup() |>
  distinct()



# 2021 --------------------------------------------------------------------

df21 <- fread("data/federal_elections/municipality_level/raw/BTW21/btw21_wbz_ergebnisse.csv", encoding = 'UTF-8') |>
  # csv file includes erst- and zweitstimme; select only variables for zweitstimme
  select(c(1:17, 65:106)) |>
  slice(-1) |>
  # Multiple entries for each municipality: variable Wbz (Wahlbezirk) 
  ###
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, Regierungsbezirk, Kreis, Gemeinde),
    across(`Wahlberechtigte (A)`:Volt, as.numeric)
  ) |>
  rename(BWBez = `Kennziffer Briefwahlzugehörigkeit`,
         BA = Bezirksart)
src_totals[["2021"]] <- federal_source_totals(df21, 2021)

(inspect <- df21 |> select(ags, BWBez, BA))

# Eine Besonderheit stellen gemeinsame Briefwahlbezirke für mehrere
# Gemeinden dar. Alle Gemeinden eines Kreises, die einen gemeinsamen 
# Briefwahlvorstand bilden, erhalten im zusätz-lichen Feld EF7 
# „Briefwahlzugehörigkeit“ die gleiche 2-stellige Ziffer. Die 
# Gemeindekennziffer der gemeinsamen Briefwahlbezirke setzt sich 
# zusammen aus der Ziffer „9“ und dieser 2-stelligen Ziffer. Der 
# 4-stellige Verbandsgemeindeschlüssel dieses Bezirks entspricht, 
# wenn alle Gemeinden dem gleichen Verband angehören, deren 
# Verbandsgemeindeschlüssel. Andernfalls setzt er sich zusammen aus
# den Ziffern „11“ und der 2-stelligen Briefwahlzugehörigkeits-Ziffer.
###
# Joint postal voting districts for several municipalities represent 
# a special feature. All municipalities of a district that form a 
# joint postal voting district receive the same 2-digit number in the 
# additional field EF7 "Postal voting affiliation". The municipality 
# code number of the joint postal voting districts is composed of the 
# digit "9" and this 2-digit number. The 4-digit association 
# municipality code of this district corresponds, if all 
# municipalities belong to the same association, to their association 
# municipality code. Otherwise, it is composed of the digits "11" and 
# the 2-digit absentee ballot affiliation code.

# Summarize all variables by ags & BWBez & Bezirksart
df21_bezirksarten <- df21 |>
  group_by(ags, BWBez, BA) |>
  summarise_at(vars(`Wahlberechtigte (A)`:Volt), sum, na.rm = TRUE) |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, `Wählende (B)`)) |>
  relocate(number_voters_orig, .before = `Wählende (B)`) 

# Get ags that have their own mailin data
ags_w_mailin21 <- df21_bezirksarten |>
  dplyr::filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df21 <- df21_bezirksarten |>
  group_by(ags, BWBez) |>
  summarise_at(vars(`Wahlberechtigte (A)`:Volt), sum, na.rm = TRUE) |>
  ungroup() |>
  mutate(election_year = 2021) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin21, 1, 0))



## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin21 <- df21 |> 
  # Mail-in districts have 9 as third to last place
  filter(str_sub(ags, -3, -3) == "9")
# 621 combined mail-in districts
# store in mailin_df
mailin_df[12,2] <- nrow(mailin21)

# Load population data
pop21 <- read_excel("data/covars_municipality/raw/municipality_sizes/31122021_Auszug_GV.xlsx", sheet = 2, col_types = "numeric") |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop = `...10`
  ) |>
  slice(9:16065) |>
  # delete NAs
  filter(!is.na(Gemeinde)) |>
  # Create ags
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

# Merge with BTW data
df21 <- df21 |>
  left_join(pop21, by = "ags") |>
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area & eligible voters
  # for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(`Wahlberechtigte (A)`, na.rm = T),
         county_bwbez_blocked = sum(`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = `Wahlberechtigte (A)` / county_bwbez_voters,
         eligible_voters_orig = `Wahlberechtigte (A)`,
         blocked_weight = (`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`) / county_bwbez_blocked,
         blocked_voters_orig = `Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`
  )

# # Inspect
# inspect <- df21 |>
#   filter(county == "01213") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!
glimpse(df21)

# Check how many municipalities per shared mail-in district
muni_per_mailin_21 <- df21 |>
  left_join_check_obs(
    mailin21 |>
      mutate(county = substr(ags, 1, 5),
      mailin_id = paste0(county,"_",BWBez)
      ) |>
      select(county, BWBez, mailin_id),
    by = c("county", "BWBez")
  ) |>
  group_by(mailin_id) |>
  summarise(
    n_muni = n_distinct(ags),
    n_muni_a2_a3 = sum(`Wahlberechtigte mit Sperrvermerk (A2)`, `Wahlberechtigte nach § 25 Abs. 2 BWO (A3)`, na.rm = TRUE)
    ) |>
  arrange(desc(n_muni)) |>
  filter(!is.na(mailin_id))

# Averages
muni_per_mailin_21 |>
  summarise(
    n_muni_avg = mean(n_muni, na.rm = TRUE),
    n_muni_a2_a3_avg = mean(n_muni_a2_a3, na.rm = TRUE)
  )

# mail-in counties in long format
mailin21_long <- df21 |> 
  filter(str_sub(ags, -3, -3) == "9") |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(`Wahlberechtigte (A)`:Volt, county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:Volt,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df21_long <- df21 |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:Volt,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin21_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df21_long <- apply_mailin_raking(df21_long, pool = c("county", "BWBez"))
unlinked[["2021"]] <- mailin_unlinked(df21_long)
mailin_members[["2021"]] <- mailin_member_rows(df21_long, 2021)
# Inspect
inspect_dupls <- df21_long |> filter(ags == "01053010")
# works!

# Bring back to wide format
df21 <- df21_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(str_sub(ags, -3, -3) != "9") |>
  select(-BWBez)

# Check duplicates
dupl <- df21 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl)
### 
# Berlin ags have multiple multi mail-in districts causing duplicates.
# Therefore, the code that follows is different from the code before.

# Sum up
df21 <- df21 |>
  group_by(ags) |>
  mutate_at(vars(eligible_voters_orig:Volt, county_bwbez_voters, county_bwbez_blocked), sum, na.rm = TRUE) |>
  ungroup() |>
  distinct()


# 2025 --------------------------------------------------------------------

#  1. Load raw 2025 file 
df25_raw <- fread(
  "data/federal_elections/municipality_level/raw/BTW25/btw25_wbz_ergebnisse.csv",
  encoding = "UTF-8"
)

# First 4 rows contain meta headings; row 5 holds the *real* header.
df25 <- df25_raw |>
  slice(-(1:4)) |>                     # drop meta rows
  setnames(as.character(df25_raw[5])) |>   # promote row‑5 to names
  slice(-1) |>
  # keep Zweitstimme cols only (1:17 meta + 48:80 parties)
  select(c(1:17, 48:80)) |>
  rename_with(~ str_remove(.x, " - Zweitstimmen$"))

# 2. Harmonise identifiers
df25 <- df25 |>
  mutate(
    Land      = pad_zero_conditional(Land, 1),
    Kreis     = pad_zero_conditional(Kreis, 1),
    Gemeinde  = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde  = pad_zero_conditional(Gemeinde, 2, "0"),
    ags       = paste0(Land, Regierungsbezirk, Kreis, Gemeinde),
    across(`Wahlberechtigte (A)`:WerteUnion, as.numeric)
  ) |>
  rename(
    BWBez = `Kennziffer Briefwahlzugehörigkeit`,   # EF8 in 2025 file
    BA    = Bezirksart                 # 0 = Urne, 5 = Briefwahl, 6/8 = Sonder
  )
src_totals[["2025"]] <- federal_source_totals(df25, 2025)

# Summarize all variables by ags & BWBez & Bezirksart
df25_bezirksarten <- df25 |>
  group_by(ags, BWBez, BA) |>
  summarise(across(`Wahlberechtigte (A)`:WerteUnion, sum, na.rm = TRUE),
            .groups = "drop") |>
  mutate(number_voters_orig = ifelse(BA == 5, 0, `Wählende (B)`)) |>
  relocate(number_voters_orig, .before = `Wählende (B)`) 

# Get ags that have their own mailin data
ags_w_mailin25 <- df25_bezirksarten |>
  dplyr::filter(BA == 5) |>
  pull(ags)

# Summarize variables for all ags and create variable for whether ags had unique mailin
df25 <- df25_bezirksarten |>
  group_by(ags, BWBez) |>
  summarise(across(`Wahlberechtigte (A)`:WerteUnion, sum, na.rm = TRUE),
            .groups = "drop") |>
  mutate(election_year = 2025) |>
  # Remove parties that got no votes
  select(where(~ any(. != 0))) |>
  # variable for whether ags had unique mailin
  mutate(unique_mailin = ifelse(ags %in% ags_w_mailin25, 1, 0))

glimpse(df25)


## Mail-in voting ---------------------------------------------------------

# Mail-in voting districts for several municipalities can be identified by the municipality code "999".
mailin25 <- df25 |> 
  # Mail-in districts have 9 as third to last place
  filter(str_sub(ags, -3, -3) == "9")
# 621 combined mail-in districts
# store in mailin_df
mailin_df[13,2] <- nrow(mailin25)

# Load population data
pop25 <- read_excel(
  "data/covars_municipality/raw/municipality_sizes/AuszugGV4QAktuell_2024.xlsx",
  sheet = 2,
  col_types = "numeric"
) |>
  select(
    Land = `...3`,
    RB   = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    pop  = `...10`
  ) |>
  slice(9:16018) |>
  filter(!is.na(Gemeinde)) |>
  mutate(
    Land     = pad_zero_conditional(Land, 1),
    Kreis    = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags      = paste0(Land, RB, Kreis, Gemeinde)
  ) |>
  select(ags, area, pop)

names(df25)

# Merge with BTW data
df25 <- df25 |>
  left_join(pop25, by = "ags") |>
  mutate(county = substr(ags, 1 , 5)) |>
  # calculate county-VG population & area & eligible voters
  # for ags with unique mailin
  group_by(county, BWBez, unique_mailin) |>
  mutate(county_bwbez_pop = sum(pop, na.rm = T),
         county_bwbez_area = sum(area, na.rm = T),
         county_bwbez_voters = sum(`Wahlberechtigte (A)`, na.rm = T),
         county_bwbez_blocked = sum(`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs 2 BWO (A3)`, na.rm = T)
  ) |>
  ungroup() |>
  # calculate weights (i.e. shares)
  mutate(pop_weight = pop / county_bwbez_pop,
         area_weight = area / county_bwbez_area,
         voters_weight = `Wahlberechtigte (A)` / county_bwbez_voters,
         eligible_voters_orig = `Wahlberechtigte (A)`,
         blocked_weight = (`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs 2 BWO (A3)`) / county_bwbez_blocked,
         blocked_voters_orig = `Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte nach § 25 Abs 2 BWO (A3)`
  )

# # Inspect
# inspect <- df25 |>
#   filter(county == "01213") |>
#   select(ags, BWBez, unique_mailin, pop, county_bwbez_pop)
# # works!
glimpse(df25)

# Check how many municipalities per shared mail-in district
muni_per_mailin_25 <- df25 |>
  left_join_check_obs(
    mailin25 |>
      mutate(county = substr(ags, 1, 5),
      mailin_id = paste0(county,"_",BWBez)
      ) |>
      select(county, BWBez, mailin_id),
    by = c("county", "BWBez")
  ) |>
  group_by(mailin_id) |>
  summarise(
    n_muni = n_distinct(ags),
    n_muni_a2_a3 = sum(`Wahlberechtigte mit Sperrvermerk (A2)`, `Wahlberechtigte nach § 25 Abs 2 BWO (A3)`, na.rm = TRUE)
    ) |>
  arrange(desc(n_muni)) |>
  filter(!is.na(mailin_id))

# Averages
muni_per_mailin_25 |>
  summarise(
    n_muni_avg = mean(n_muni, na.rm = TRUE),
    n_muni_a2_a3_avg = mean(n_muni_a2_a3, na.rm = TRUE)
  )

# mail-in counties in long format
mailin25_long <- df25 |> 
  filter(str_sub(ags, -3, -3) == "9") |>
  # Mail-in districts have no electorate of their own, so A stays as reported.
  # (Until December 2026 A was set to the number of voters here, which counted
  # postal voters a second time in eligible_voters.)
  select(c(`Wahlberechtigte (A)`:WerteUnion, county, BWBez)) |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:WerteUnion,
    names_to = "var",
    values_to = "mailin_value"
  )


# Distribute multi mail-in votes across ags by population weight 
df25_long <- df25 |>
  # pivot longer
  pivot_longer(
    cols = `Wahlberechtigte (A)`:WerteUnion,
    names_to = "var",
    values_to = "ags_value"
  ) |>
  left_join(mailin25_long, by = c("county", "BWBez", "var")) |>
  rowwise() |>
  mutate(
    # weight multi mail-in values by eligible voters share
    # but only for the ones that have shared mail-in
    weighted_value = round((mailin_value * blocked_weight), digits = 0),
    # add to original ags value
    ags_value_v2 = ifelse(
      unique_mailin == 0,
      sum(ags_value, weighted_value, na.rm = T),
      ags_value
    )
  )
df25_long <- apply_mailin_raking(df25_long, pool = c("county", "BWBez"))
unlinked[["2025"]] <- mailin_unlinked(df25_long)
mailin_members[["2025"]] <- mailin_member_rows(df25_long, 2025)
# Inspect
inspect_dupls <- df25_long |> filter(ags == "01053010")
# works!

# Bring back to wide format
df25 <- df25_long |>
  select(-ags_value) |>
  rename(ags_value = ags_value_v2) |>
  select(-c(mailin_value, weighted_value)) |>
  # pivot back to wide format
  pivot_wider(
    names_from = var,
    values_from = ags_value
  ) |>
  # remove multi mail-in ags
  filter(str_sub(ags, -3, -3) != "9") |>
  select(-BWBez)

# Check duplicates
dupl <- df25 |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl)
### 
# Berlin ags have multiple multi mail-in districts causing duplicates.
# Therefore, the code that follows is different from the code in 2021

# Sum up
df25 <- df25 |>
  group_by(ags) |>
  mutate_at(vars(eligible_voters_orig:WerteUnion, county_bwbez_voters, county_bwbez_blocked), sum, na.rm = TRUE) |>
  ungroup() |>
  distinct()


# Recoding ----------------------------------------------------------------

# List all data frames in the environment that start with "df" and end with a number
df_list <- ls(pattern = "^df.*\\d$")

# Filter the data frames from the environment
df_objects <- Filter(is.data.frame, mget(df_list))


## NAs in ags --------------------------------------------------------------
sapply(df_objects, function(x)
  x |>
    filter(is.na(ags)) |>
    nrow())
# None are empty


## Harmonize variable names ------------------------------------------------

# "FRAUEN" is the FRAUENPARTEI in 1987 and 1990 (`frauen`). In the 2002 source the
# same label is the Feministische Partei DIE FRAUEN, labelled "DIE FRAUEN" in 1998,
# 2005 and 2013 (`die_frauen`; party glossary in the Bundeswahlleiterin's
# "Ergebnisse früherer Bundestagswahlen"). The constituency and first-vote files use
# the same two columns.
stopifnot("FRAUEN" %in% names(df_objects$df02), !"DIE FRAUEN" %in% names(df_objects$df02))
df_objects$df02 <- df_objects$df02 |> rename(`DIE FRAUEN` = FRAUEN)

renames <- c(
  "eligible_voters" = "a",
  "eligible_voters" = "wahlberechtigte (a)",
  "number_voters" = "b",
  "number_voters" = "wähler (b)",
  "number_voters" = "wählende (b)",
  "valid_votes" = "gültig",
  "valid_votes" = "gültige",
  "invalid_votes" = "ungültig",
  "invalid_votes" = "ungültige",
  "voters_wo_blockingnotice" = "a1",
  "voters_wo_blockingnotice" = "wahlberechtigte ohne sperrvermerk (a1)",
  "voters_blockingnotice" = "a2",
  "voters_blockingnotice" = "wahlberechtigte mit sperrvermerk (a2)",
  "voters_par25_2" = "a3",
  "voters_par25_2" = "wahlberechtigte nach § 25 abs. 2 bwo (a3)",
  "voters_par25_2" = "wahlberechtigte nach § 25 abs 2 bwo (a3)",
  "voters_w_ballot" = "b1",
  "voters_w_ballot" = "wähler mit wahlschein (b1)",
  "voters_w_ballot" = "wählende mit wahlschein (b1)",
  "linke_pds" = "die linke",
  "linke_pds" = "pds",
  "sgp" = "psg",
  "tierschutz" = "die tierschutzpartei",
  "tierschutz" = "tierschutzpartei", 
  "violetten" = "die violetten",
  "nichtwähler" = "partei der nichtwähler",
  "graue" = "die grauen",
  "bündnis21" = "bündnis 21/rrp",
  "mündige" = "mündige bürger",
  "cdu_csu" = "cdu/csu"
)

df_objects_t <- df_objects |>
  map( ~ .x |>
         rename_with(str_to_lower) |>
         rename(any_of(renames)))

names(df_objects_t$df25)



# Create one dataframe ----------------------------------------------------

## Sort col names alphabetically
# sort(colnames(df_objects_t |> reduce(bind_rows)))

df <- df_objects_t |>
  reduce(bind_rows)

# flag_no_mailin_district (federal_vg_pools(), mailin_unlinked())
unlinked_df <- bind_rows(lapply(names(unlinked), function(y) tibble(election_year = as.numeric(y), ags = unlinked[[y]])))
stopifnot(!anyDuplicated(unlinked_df), all(paste(unlinked_df$election_year, unlinked_df$ags) %in% paste(df$election_year, df$ags)))
df <- df |>
  mutate(flag_no_mailin_district = as.integer(paste(election_year, ags) %in% paste(unlinked_df$election_year, unlinked_df$ags)))
print(count(unlinked_df, election_year, name = "municipalities_without_mailin_district"))
# Check variable names

# Check duplicates
dupl <- df |>
  count(ags, election_year) |>
  filter(n>1)
nrow(dupl)

names(df)

# which names in df but not in df2?
# setdiff(names(df), names(df2))


df <- df |>
  # Get Bundesland / state from ags
  mutate(state = str_sub(ags, end = -7)) |>
  # Organize
  select(
    # Background
    ags, county, election_year, state, eligible_voters_orig, eligible_voters, number_voters_orig, number_voters, valid_votes, invalid_votes,
    voters_wo_blockingnotice, voters_blockingnotice, voters_par25_2, blocked_voters_orig, voters_w_ballot,
    # Mail-in voting
    unique_mailin, unique_multi_mailin, flag_no_mailin_district, pop, area, pop_weight, area_weight, voters_weight, blocked_weight,
    # Main
    cdu, csu, cdu_csu, spd, grüne, fdp, linke_pds, `b90/gr`,
    # Right-wing
    afd, npd, rep, `die rechte`, dvu, `iii. weg`, fap, ddd, dsu,
    # Left-wing
    dkp, kpd, mlpd, sgp, kbw, v, spad, bsa,
    # Others
    `50plus`, `ab 2000`, `ad-demokraten`, adm, agfg, apd, appd, asd, aufbruch, `b*`, bfb, bge, big, bp, bündnis21, `bündnis c`, `bündnis deutschland`, bürgerbewegung, bürgerpartei, büso, bsw, bwk, `chance 2000`, cbv, cm, deutschland, dib, diebasis, `die partei`, `die humanisten`, dm, dpd, `du.`, eap, familie, forum, `die frauen`, frauen, `freie wähler`,fwd, gartenpartei, gesundheitsforschung, graue, hp, lfk, liebe, liga, lkr,  mg, `menschliche welt`, mera25, mündige, naturgesetz, nichtwähler, ödp, `offensive d`, `öko-union`, `partei der vernunft`, pass, patrioten, pbc, pdf, pdh, pdv, piraten, prg, `pro deutschland`,`pro dm`, rentner, rrp, schill, ssw, `statt partei`, tierschutz, `team todenhöfer`, tierschutzallianz, unabhängige, ust, vaa, verjüngungsforschung, violetten, volksabstimmung, volt, `v-partei³`, werteunion, zentrum 
  ) %>%
  # Calculate extremist votes
  mutate(
    far_right = rowSums(select(., afd:dsu), na.rm = TRUE),
    far_left = rowSums(select(., dkp:bsa), na.rm = TRUE)
  ) %>%
  # Left wing with votes for Linke/PDS
  mutate(
    far_left_wLinke = rowSums(select(., linke_pds, far_left), na.rm = TRUE)
  )
### Extremist parties
## Right wing
# npd, fap (freiheitliche deutsche arbeiterpartei), rep (die republikaner),
# dvu, ddd (bund der deutschen demokraten),
# die rechte, iii. weg, dsu (deutsche soziale union)
## Left wing
# dkp, kpd, v, kbw (kommunistischer bund westdeutschland),
# spad (spartakist-arbeiterparte deutschlands), 
# bsa (bund sozialistischer arbeiter),
# sgp  (= psg; sozialistische gleichheitspartei)
# (Linke/PDS) not entirely left-wing but parts of it (solid - youth organization) are investigted by Verfassungsschutz


# Some transformations
df <- df %>%
  # Harmonize Grüne: Grüne + B90/Gr ran in 1990 elections
  mutate(
    grüne = rowSums(select(., `b90/gr`, grüne), na.rm = TRUE),
    # Calculate CDU/CSU
    cdu_csu = ifelse(!is.na(cdu_csu), cdu_csu,
                     ifelse(csu > 0, csu, cdu)),
    # Get CDU & CSU votes for (non-)Bavarian municipalities if cdu is NA
    cdu = ifelse(is.na(cdu) & state != "09" & !is.na(cdu_csu), cdu_csu, cdu),
    csu = ifelse(is.na(csu) & state == "09" & !is.na(cdu_csu), cdu_csu, csu)
  ) |>
  select(-`b90/gr`) %>%
  # Get state name
  mutate(
    state_name = state_id_to_names(state)
  )

# Cases with 0 eligible voters --------------------------------------------

(zero_elig <- df |> filter(eligible_voters == 0))

# any columns from cdu to zentrum that are not 0?
zero_elig |>
  select(cdu:zentrum) |>
  filter_all(any_vars(. != 0)) |>
  print(n=300)

# 179 ags (all in 2021) for which there are zero eligible voters registered
# But no cases where votes are not 0


# Deal with Berlin and Hamburg --------------------------------------------

# Berlin: 1990 one district, 1994-2021 several districts
# Hamburg:  1990-2017 one district, 2021 several districts
# Solution: aggregate all districts to one

berlin_hamburg <- df |>
  filter(state %in% c("11", "02")) |>
  group_by(election_year, state) |>
  mutate(
    across(
      eligible_voters_orig:voters_w_ballot, sum, na.rm = TRUE
    ),
    across(
      unique_mailin:flag_no_mailin_district, max, na.rm = TRUE
    ),
    across(
      pop:area, sum, na.rm = TRUE
    ),
    across(
      pop_weight:blocked_weight, max, na.rm = TRUE
    ),
    across(
      cdu:far_left_wLinke, sum, na.rm = TRUE
    ),
    ags = case_when(
      state == "11" ~ "11000000",
      state == "02" ~ "02000000"
    ),
    county = case_when(
      state == "11" ~ "Berlin",
      state == "02" ~ "Hamburg"
    ),
    state_name = state_id_to_names(state)# ,
    # unique_mailin = ifelse(unique_mailin > 0, 1, 0)
  )  |>
  distinct() |>
  # if values is -Inf, NA across all columns
  mutate(
    across(
      unique_mailin:blocked_weight, ~ ifelse(. == -Inf, NA, .)
    )
  )

df <- df |>
  filter(!(state %in% c("11", "02"))) |>
  bind_rows(berlin_hamburg)


# Calculate turnout -------------------------------------------------------

glimpse(df)

inspect <- df |>
  mutate(turnout = number_voters / eligible_voters_orig) |>
  select(ags, election_year, number_voters, eligible_voters_orig, turnout)
# View(inspect)


df <- df |>
  mutate(
    across(cdu:far_left_wLinke, ~ .x / number_voters),
    turnout = number_voters / eligible_voters_orig
  ) |>
  relocate(turnout, .before = cdu)

# check whether there are any ags with turnout > 1
inspect <- df |>
  filter(turnout > 1)
nrow(inspect)
# yes, 92

# number of states
n_distinct(inspect$state)
# 9 states

# number of years
inspect |>
  distinct(election_year) |> arrange(desc(election_year))

# if turnout > 1, calculate turnout as number_voters_orig / eligible_voters_orig
df <- df |>
  mutate(
    flag_naive_turnout_above_1 = ifelse(turnout > 1, 1, 0),
    turnout = ifelse(turnout > 1, number_voters_orig / eligible_voters_orig, turnout),
    turnout = ifelse(turnout > 1, 1, turnout), # one case where eligible = 14 and number = 15
    turnout_wo_mailin = number_voters_orig / eligible_voters_orig,
    turnout_wo_mailin = ifelse(turnout_wo_mailin > 1, 1, turnout_wo_mailin)
  ) |>
  relocate(turnout_wo_mailin, .after = turnout)

# Last transformations ----------------------------------------------------

# clean names
df <- df |>
  rename(gruene = grüne) |>
  janitor::clean_names() |>
  select(-state_name) |>
  relocate(cdu_csu, .after = zentrum)

names(df)


# Party votes to NA if no votes in year -----------------------------------

# Identify parties that did not receive any votes in a given election year
no_votes_parties <- df %>%
  group_by(election_year) %>%
  summarise(across(cdu:zentrum, ~ all(. == 0), .names = "all_zero_{col}")) %>%
  pivot_longer(cols = starts_with("all_zero_"), names_to = "party", values_to = "all_zero") %>%
  mutate(party = sub("all_zero_", "", party)) %>%
  select(election_year, party, all_zero)

# Recode 0 vote shares to NA for parties that did not receive any votes in an election year
df <- df %>%
  pivot_longer(cols = cdu:zentrum, names_to = "party", values_to = "vote_share") %>%
  left_join(no_votes_parties, by = c("election_year", "party")) %>%
  mutate(vote_share = if_else(all_zero == TRUE & vote_share == 0, NA_real_, vote_share)) %>%
  select(-all_zero) %>%
  pivot_wider(names_from = "party", values_from = "vote_share")

glimpse(df)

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

# Relocate
df <- df |>
  select(ags:turnout_wo_mailin,
         cdu:zentrum,
         cdu_csu:far_left_w_linke,
         flag_naive_turnout_above_1)

# Add ags_name and state_name ---------------------------------------------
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

df <- df |>
  dplyr::left_join(ags21_name_lookup, by = "ags", relationship = "many-to-one") |>
  dplyr::mutate(state_name = haschaR::state_id_to_names(substr(ags, 1, 2))) |>
  dplyr::relocate(ags, election_year, election_date, ags_name, state_name, state)

# Gemeinden counted inside a neighbour (2021, 2025) ------------------------

# In 2021 and 2025 the Wahlbezirksstatistik counts some small Gemeinden inside
# a neighbour. The Leitband marks the donor "X (in Y enthalten)" and the
# receiver "Y (einschl. X, ...)"; a donor either has a result row of zeros or no
# row at all (then it is named only in its receiver's "einschl." list). In 2021
# all of VG Altenahr was counted in Altenahr, "zusammengelegt wegen
# Flutkatastrophe". Until 2026-09 the zero rows were published as a result of 0
# and the row-less donors were missing. Now every donor is a row with NA counts
# and shares, and donors and receivers carry flag_pooled = 1, as in the state
# and European data.
btw_leitband_gemeinden <- function(year) {
  f <- sprintf("data/federal_elections/municipality_level/raw/BTW%02d/btw%02d_wbz_leitband.csv",
               year %% 100, year %% 100)
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (year == 2025) l <- iconv(l, "latin1", "UTF-8")  # the 2025 file is Latin-1
  l <- gsub('"', "", sub("^﻿", "", l))
  l <- l[startsWith(l, "60;")]
  x <- data.table::tstrsplit(l, ";")
  tibble(ags = paste0(x[[3]], x[[4]], x[[5]], x[[7]]), name = trimws(x[[9]]))
}
# The 11 other Gemeinden of VG Altenahr (2021), and two donors that 2021's
# Rodershausen row lists only in abbreviated form ("Ü.eisenb., Waldh.-Falk.").
btw_pooled_pinned <- tibble(
  year = 2021,
  ags  = c("07131002", "07131011", "07131017", "07131027", "07131029", "07131036",
           "07131039", "07131040", "07131047", "07131049", "07131068",
           "07232127", "07232130"),
  name = c("Ahrbrück", "Berg", "Dernau", "Heckenbach", "Hönningen", "Kalenborn",
           "Kesseling", "Kirchsahr", "Lind", "Mayschoß", "Rech",
           "Übereisenbach", "Waldhof-Falkenstein")
)
# Gemeinden of each election's own territorial status, to find donors that have
# no row: 2021 from the 31.12.2021 Gemeindeverzeichnis, 2025 from the 2025 codes.
btw_universe <- list(
  "2021" = read_rds("data/covars_municipality/final/ags_area_pop_emp.rds") |>
    filter(year == 2021, population_ags > 0) |>
    transmute(ags = ags_21, name = ags_name_21),
  "2025" = read_rds("data/crosswalks/final/crosswalk_ags_2024_to_2025.rds") |>
    filter(population > 0) |>
    distinct(ags = ags_25, name = ags_name_25)
)

pooled_all <- list()
for (yr in c(2021, 2025)) {
  lb <- btw_leitband_gemeinden(yr)
  present <- df$ags[df$election_year == yr]
  receivers <- lb |> filter(grepl("einschl", name))
  listed <- lb |> filter(grepl("enthalten", name))
  # Every listed donor is a row of zeros; nothing else is.
  zero_rows <- df$ags[df$election_year == yr & df$eligible_voters == 0]
  stopifnot(setequal(zero_rows, listed$ags))
  # Donors without a row: populated Gemeinden of the year that are absent. Each
  # must be pinned above or named in an "einschl." list of its own Kreis.
  unlisted <- btw_universe[[as.character(yr)]] |> filter(!ags %in% present)
  named <- mapply(function(a, n) {
    stub <- substr(sub(",.*$", "", n), 1, 6)
    any(startsWith(receivers$ags, substr(a, 1, 5)) & grepl(stub, receivers$name, fixed = TRUE))
  }, unlisted$ags, unlisted$name)
  pinned <- btw_pooled_pinned$ags[btw_pooled_pinned$year == yr]
  if (any(!named & !unlisted$ags %in% pinned)) {
    print(unlisted[!named & !unlisted$ags %in% pinned, ])
    stop("BTW ", yr, ": Gemeinden without a result that no receiver names")
  }
  stopifnot(all(pinned %in% unlisted$ags))
  pooled_all[[as.character(yr)]] <- bind_rows(
    tibble(election_year = yr, ags = listed$ags, role = "donor_listed"),
    tibble(election_year = yr, ags = unlisted$ags, role = "donor_unlisted"),
    tibble(election_year = yr, ags = receivers$ags, role = "receiver")
  )
  cat(sprintf("BTW %d: %d donors with a zero row, %d without a row, %d receivers\n",
              yr, nrow(listed), nrow(unlisted), nrow(receivers)))
}
pooled_all <- bind_rows(pooled_all)

# Donor rows: NA instead of zeros, and added where the source has none. The
# Gemeinde's area/population and its mail-in district indicators stay;
# everything describing the vote goes NA.
count_share_cols <- setdiff(
  names(df)[vapply(df, is.numeric, logical(1))],
  c("election_year", "pop", "area", "pop_weight", "area_weight", "voters_weight",
    "blocked_weight", "unique_mailin", "unique_multi_mailin")
)
donor_key <- paste(pooled_all$election_year, pooled_all$ags)[startsWith(pooled_all$role, "donor")]
is_donor <- paste(df$election_year, df$ags) %in% donor_key
df[is_donor, count_share_cols] <- NA
missing_donors <- pooled_all |> filter(role == "donor_unlisted")
df <- bind_rows(
  df,
  missing_donors |>
    transmute(ags, election_year = as.numeric(election_year),
              election_date = lubridate::ymd(ifelse(election_year == 2021, "2021-09-26", "2025-02-23")),
              state = substr(ags, 1, 2), county = substr(ags, 1, 5)) |>
    left_join(ags21_name_lookup, by = "ags") |>
    mutate(state_name = haschaR::state_id_to_names(state))
) |>
  mutate(flag_pooled = as.integer(paste(election_year, ags) %in% paste(pooled_all$election_year, pooled_all$ags))) |>
  arrange(election_year, ags)
stopifnot(!anyDuplicated(paste(df$election_year, df$ags)))

# Counts kept ---------------------------------------------------------------

# Applies to this unharmonized file, all rows except the 2021/2025 donors,
# whose counts are NA by design (they sit in a receiver's row). Per year and
# state, eligible voters and invalid votes must equal the source file. Valid
# votes and voters may differ by the rounding of the members' mail-in votes in
# apply_mailin_raking(), at most half a vote per member row (mailin_members).
# No other row may have a missing count, and every row must have
# number_voters = valid_votes + invalid_votes and valid votes = the sum of its
# party votes, except where the source itself differs: Schiffweiler and
# St. Wendel 1980 and Marpingen 1983 (Wahlkreis 247 St. Wendel; the
# Bundeswahlleiterin's 1980 result has a footnote on it).
src_identity_exceptions <- tibble(
  election_year = c(1980, 1980, 1983),
  ags = c("10043116", "10046117", "10046112"),
  gap = c(70, 10, 1)
)
counts_chk <- bind_rows(src_totals) |>
  full_join(
    df |>
      group_by(election_year, state) |>
      summarise(A_out = sum(eligible_voters, na.rm = TRUE), B_out = sum(number_voters, na.rm = TRUE),
                inv_out = sum(invalid_votes, na.rm = TRUE), val_out = sum(valid_votes, na.rm = TRUE),
                .groups = "drop"),
    by = c("election_year", "state")
  ) |>
  left_join(bind_rows(mailin_members), by = c("election_year", "state")) |>
  mutate(member_rows = coalesce(member_rows, 0L),
         d_A = A_out - A, d_B = B_out - B, d_inv = inv_out - inv, d_val = val_out - val)
bad_totals <- counts_chk |>
  filter(is.na(d_A) | is.na(d_B) | is.na(d_inv) | is.na(d_val) | d_A != 0 | d_inv != 0 |
           abs(d_val) > member_rows / 2 | abs(d_B) > member_rows / 2)
party_cols <- names(df)[match("cdu", names(df)):match("zentrum", names(df))]
is_donor_row <- paste(df$election_year, df$ags) %in% donor_key
na_rows <- df[!is_donor_row, ] |>
  filter(if_any(c(eligible_voters, number_voters, valid_votes, invalid_votes), is.na)) |>
  transmute(election_year, ags, gap = NA_real_, party_gap = NA_real_)
row_gaps <- df[!is_donor_row, ] |>
  mutate(gap = number_voters - valid_votes - invalid_votes,
         party_gap = rowSums(across(all_of(party_cols)), na.rm = TRUE) * number_voters - valid_votes) |>
  filter(gap != 0 | abs(party_gap) > 0.5) |>
  select(election_year, ags, gap, party_gap)
bad_rows <- bind_rows(
  na_rows,
  row_gaps |> filter(abs(party_gap) > 0.5),
  row_gaps |> filter(gap != 0) |> anti_join(src_identity_exceptions, by = c("election_year", "ags", "gap")),
  src_identity_exceptions |> anti_join(row_gaps, by = c("election_year", "ags", "gap"))
) |>
  distinct()
if (nrow(bad_totals) > 0 || nrow(bad_rows) > 0) {
  print(bad_totals, n = 50, width = Inf)
  print(bad_rows, n = 50)
  stop(nrow(bad_totals), " year-states whose eligible voters or invalid votes differ from the source ",
       "(or valid votes/voters by more than rounding), ", nrow(bad_rows),
       " rows with a missing count, or where voters != valid + invalid or valid != the party votes, beyond the source's own")
}
print(counts_chk |>
        group_by(election_year) |>
        summarise(across(c(d_A, d_B, d_inv, d_val), sum)), n = Inf)

# Diagnosis ---------------------------------------------------------------

# diagnose_web_report(df)

# Write unharmonized df ---------------------------------------------------

write_rds(df, file = paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds"), compress = "gz")
fwrite(df, file = paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".csv"))
gerda_copy_legacy_raked("data/federal_elections/municipality_level/final/federal_muni_unharm")

write_rds <- mailin_df |>
  write_rds("data/federal_elections/municipality_level/additional/mailin_df.rds", compress = "gz")

# Create latex table of mailin_df -----------------------------------------

pacman::p_load(kableExtra)

mailin_df <- read_rds("data/federal_elections/municipality_level/additional/mailin_df.rds")
df <- read_rds(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds"))

# number of ags with unique_mailin == 0 in each election
n_joint <- df |>
  # donors without a source row (flag_pooled, 2021/2025) carry no mail-in data
  dplyr::filter(!(flag_pooled == 1 & is.na(unique_mailin))) |>
  group_by(election_year) |>
  summarise(
    n = n_distinct(ags),
    n_ags_joint_mailin = sum(unique_mailin == 0),
    ags_share = n_ags_joint_mailin / n * 100
  ) |>
  ungroup()

# create kableextra latex table w booktabs
mailin_tab <- mailin_df |>
  left_join_check_obs(n_joint, by = "election_year") |>
  mutate(
    # where NA in n_ags_joint_mailin & share set to 0
    n_ags_joint_mailin = ifelse(is.na(n_ags_joint_mailin), 0, n_ags_joint_mailin),
    ags_share = ifelse(is.na(ags_share), 0, ags_share)
  ) |>
  select(
    "Election" = election_year,
    "Joint mail-in districts" = mailin_join,
    "Municipalities w/ joint mail-in districts" = n_ags_joint_mailin,
    "Total municipalities (unharmonized)" = n,
    "Share of municipalities w/ joint mail-in districts (in \\%)" = ags_share
  ) |>
  kable(
    booktabs = TRUE,
    escape = FALSE,
    format = "latex",
    linesep = "",
    align = "lrrrr",
    digits = 2,
    caption = "Joint mail-in voting districts in each election \\label{tab:n_mailin}"
  ) |>
  kable_styling(full_width = FALSE, latex_options = c("hold_position")) %>%
  column_spec(1, "1cm") %>%
  column_spec(2, "3.5cm") %>%
  column_spec(3, "3.5cm") %>%
  column_spec(4, "3.5cm") %>%
  column_spec(5, "3.5cm")

1+3.5+3.5+3.5+3.5

save_kable(mailin_tab, file = "output/tables/n_mailin.tex", keep_tex = T)


# plot barplot
mailin_df %>%
  ggplot(aes(x = factor(election_year), y = mailin_join)) +
  geom_col() +
  # value of mailin_join as text above each year
  geom_text(aes(label = mailin_join), vjust = -0.5) +
  theme_hanno() +
  labs(
    x = "Election",
    y = "Joint mail-in voting districts"
  ) +
  # increase max of y-axis to make room for text
  scale_y_continuous(limits = c(0, 750))

# ggsave("output/figures/n_mailin.pdf", width = 7, height = 3.5)

# move_plots_to_overleaf("code")

# Inspect -----------------------------------------------------------------

df <- read_rds(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds"))

## number of municipalities per election-year -----------------------------------
df |>
  group_by(election_year) |>
  summarise(n = n())



# Wahlscheine -------------------------------------------------------------

glimpse(df)

# what percentage of munis have more than 0 Wahlscheine?
wahlscheine <- df |>
  mutate(
    briefwahlvoters = number_voters - number_voters_orig,
    blocking_womailin = voters_blockingnotice + voters_par25_2 - briefwahlvoters
  ) |>
  select(ags, election_year, number_voters, number_voters_orig, briefwahlvoters, voters_blockingnotice, voters_par25_2, blocked_voters_orig, blocking_womailin, voters_w_ballot, unique_mailin)

# how often is voters_w_ballot == wahlscheine_womailin?
equal <- wahlscheine |>
  filter((voters_blockingnotice + voters_par25_2 == blocking_womailin) & unique_mailin == 1)

nrow(equal) / nrow(wahlscheine) * 100


## city states ------------------------------------------------------------------

# state 11
df |>
  filter(state == 11) |>
  select(ags, state, election_year, cdu, csu, cdu_csu) |>
  distinct(ags, election_year) |>
  arrange(election_year, ags) |>
  print(n=Inf)

df |>
  filter(state == 11) |>
  select(ags, state, election_year, eligible_voters, number_voters, cdu, spd, turnout)

# how many ags from state 04? # Bremen
df |>
  filter(state == "04") |>
  select(ags, state, election_year, cdu, csu, cdu_csu) |>
  distinct(ags, election_year) |>
  arrange(ags, election_year) |>
  print(n=Inf)

# now Hamburg
df |>
  filter(state == "02") |>
  select(ags, state, election_year, cdu, csu, cdu_csu) |>
  distinct(ags, election_year) |>
  arrange(ags, election_year)


### END