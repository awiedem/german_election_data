### Harmonize municipal electoral results to 2021 borders
# Vincent Heddesheimer
# First: Aug 08, 2024
# Last: Nov 22, 2024

rm(list = ls())

conflicts_prefer(dplyr::filter)

# Disallow scientific notation: leads to errors when loading data
source("code/shared/harmonization_audit.R")

options(scipen = 999)

# Set working directory if running 01_municipal_unharm.R before this
setwd(here::here())

# Read crosswalk files ----------------------------------------------------
cw <- fread("data/crosswalks/final/ags_crosswalks.csv") |>
  mutate(
    ags = pad_zero_conditional(ags, 7),
    ags_21 = pad_zero_conditional(ags_21, 7),
    weights = pop_cw * population
    )

# Add the two post-2020 RLP codes manually. The Statistisches Landesamt
# Rheinland-Pfalz delivers its whole 1969-2019 Gemeinderatswahl series on 2025
# boundaries, so two Gemeinden carry codes the 1990-2020 crosswalk does not know:
#   07132502 Neitersen  (= Neitersen + Obernau, merged 2021) -> already a valid
#            2021 code, maps to itself with weight 1;
#   07232503 Obergeckler (= Niedergeckler + Obergeckler, merged after 2023) ->
#            still two Gemeinden in 2021, so the combined result is split back by
#            population (0.25/0.75) and area (0.18/0.82).
cw_rp_2025 <- expand.grid(
  year   = sort(unique(cw$year)),
  ags_21 = c("07132502", "07232089", "07232096"),
  stringsAsFactors = FALSE
) |>
  mutate(
    ags         = ifelse(ags_21 == "07132502", "07132502", "07232503"),
    ags_name    = ifelse(ags_21 == "07132502", "Neitersen", "Obergeckler"),
    ags_name_21 = c("07132502" = "Neitersen", "07232089" = "Niedergeckler",
                    "07232096" = "Obergeckler")[ags_21],
    pop_cw      = c("07132502" = 1, "07232089" = 0.25, "07232096" = 0.75)[ags_21],
    area_cw     = c("07132502" = 1, "07232089" = 1.39 / 7.75,
                    "07232096" = 6.36 / 7.75)[ags_21],
    # area/population/employees are the sums of the merged constituents
    # (Neitersen 5.65/0.89/0.32 + Obernau 1.49/0.21/0.03)
    area        = c("07132502" = 7.14, "07232089" = 1.39, "07232096" = 6.36)[ags_21],
    population  = c("07132502" = 1.10, "07232089" = 0.05, "07232096" = 0.15)[ags_21],
    emp_cw      = c("07132502" = 1, "07232089" = 0.5, "07232096" = 0.5)[ags_21],
    employees   = c("07132502" = 0.35, "07232089" = 0.02, "07232096" = 0.02)[ags_21],
    weights     = pop_cw * population
  )
for (col in names(cw)) {
  if (!col %in% names(cw_rp_2025)) cw_rp_2025[[col]] <- NA
  # match the crosswalk's own storage types (ags is padded character, ags_21 is
  # character) so the downstream binds do not hit a character/double clash
  cw_rp_2025[[col]] <- methods::as(cw_rp_2025[[col]], class(cw[[col]])[1])
}
cw <- rbind(cw, as.data.table(cw_rp_2025)[, names(cw), with = FALSE])
# 
# cw <- fread("../crosswalks/final/ags_crosswalks.csv") |>
#   mutate(
#     ags = pad_zero_conditional(ags, 7),
#     weights = pop_cw * population
#   )

# Post-2021 crosswalks (for mapping 2023-2025 data to 2021 boundaries) -----
cw_25_full <- read_rds("data/crosswalks/final/ags_1990_to_2025_crosswalk.rds") |>
  mutate(ags = pad_zero_conditional(ags, 7))
cw_2023_25 <- read_rds("data/crosswalks/final/crosswalk_ags_2023_to_2025.rds")
cw_21_23   <- read_rds("data/crosswalks/final/crosswalk_ags_2021_to_2023.rds")

# Population & area of the 2021 municipalities (needed both to invert the
# post-2021 crosswalks below and to fill area/population at the very end)
ags21 <- read_excel(path = "data/crosswalks/raw/31122021_Auszug_GV.xlsx", sheet = 2) |>
  select(
    Land = `...3`,
    RB = `...4`,
    Kreis = `...5`,
    Gemeinde = `...7`,
    area = `...9`,
    population = `...10`
  ) |>
  mutate(
    Land = pad_zero_conditional(Land, 1),
    Kreis = pad_zero_conditional(Kreis, 1),
    Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
    Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
    ags = as.numeric(paste0(Land, RB, Kreis, Gemeinde)),
    year = 2021,
    population = as.numeric(population) / 1000,
    area = as.numeric(area)
  ) |>
  slice(6:16065) |>
  filter(!is.na(Gemeinde)) |>
  select(ags, year, area, population)

# Build 2025 → 2021 crosswalk chain ----------------------------------------
# crosswalk_ags_2021_to_2023 and crosswalk_ags_2023_to_2025 are FORWARD maps:
# their weights are the share of the SOURCE unit that ends up in each target.
# They cannot be turned into backward weights by relabelling the columns — which
# is what this script did until 2026-07, handing every 2021 constituent a
# FULL-VALUE copy of its 2025 unit's result (TH 2024 +284,271 votes = +11.1%,
# BB 2024 +153,130 = +3.7%, Allendorf (Eder) duplicated onto Bromskirchen, and
# 27 ags_25 codes with chain weights up to 4.0).
# Correct inversion: chain the two forward maps into 2021 → 2025, weight each
# 2021 unit by its 2021 population, and normalise WITHIN the 2025 unit, i.e.
#   backward weight = pop_21_constituent / pop_25_unit
# (the same construction the manual cw_rp_2025 patch above uses by hand).

# Step 1: forward chain 2021 → 2023 → 2025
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
    filter(!ags %in% cw_21_23$ags_2023) |>
    transmute(ags_21 = ags, ags_25, pop_w_21_25 = pop_cw, area_w_21_25 = area_cw)
)

stopifnot(all(abs(
  (cw_21_to_25 |> group_by(ags_21) |> summarise(w = sum(pop_w_21_25)) |> pull(w)) - 1
) < 0.01))

# Step 2: invert by 2021 population mass
pop_21 <- ags21 |>
  transmute(
    ags_21        = pad_zero_conditional(ags, 7),
    population_21 = population,
    area_21       = area
  )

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
  # add an all-zero, turnout-NaN row for every post-2021 election (the eight
  # 09xxxxxx junk rows that used to sit in Bayern 2026)
  filter(pop_w_25_21 > 0) |>
  transmute(
    ags_25, ags_21, pop_w_25_21, area_w_25_21,
    population = tot_pop, area = tot_area
  )

# Hard stop: every 2025 unit must hand out exactly 100% of its result.
chain_chk <- cw_25_to_21 |>
  group_by(ags_25) |>
  summarise(pop_sum = sum(pop_w_25_21), .groups = "drop") |>
  filter(abs(pop_sum - 1) > 0.01)
if (nrow(chain_chk) > 0) print(as.data.frame(chain_chk), n = 50)
stopifnot(nrow(chain_chk) == 0)
# (area weights may fall slightly short of 1 where an unpopulated sliver was
#  dropped above; that is intended and affects no vote count.)

# Merge with unharmonized election data -----------------------------------

df <- gerda_read_election_source("data/municipal_elections/final/municipal_unharm.rds") |>
  # filter years before 1990: no crosswalks available
  filter(election_year >= 1990) |>
  mutate(election_year = as.numeric(election_year))

# Sachsen-Anhalt 2009: territory that elected its council twice in 2009 is
# counted once (see code/municipality_elections/st_2009_same_territory.R).
source("code/municipality_elections/st_2009_same_territory.R")
df <- drop_st_2009_same_territory(df)

# joint lists credited to a party in the harmonised files only (Potsdam 2014
# CDU/ANW, Frankfurt (Oder) 2014 Greens); see
# code/municipality_elections/harm_joint_list_credits.R
source("code/municipality_elections/harm_joint_list_credits.R")
df <- apply_joint_list_credits(df)

# flag_majority_vote is 1/0 in Thüringen and Rheinland-Pfalz and NA elsewhere
# (source does not say); a target is 1 if any predecessor voted by Mehrheitswahl.
# max(na.rm = TRUE) would turn an all-NA group into -Inf.
max_or_na <- function(x) if (all(is.na(x))) NA_integer_ else as.integer(max(x, na.rm = TRUE))

# look at how many observations for each state and year
df |>
  group_by(state, election_year) |>
  summarise(n = n()) |>
  arrange(state, election_year) |>
  print(n = Inf)

# how many obs per year?
df |>
  group_by(election_year) |>
  summarise(n = n()) |>
  print(n = Inf)

df |>
filter(state == "Schleswig-Holstein" & election_year == 1994) |>
select(ags, ags_name, election_year)


glimpse(df)
glimpse(cw)
table(df$election_year, useNA = "ifany")
table(is.na(df$ags_name))

# inspect -----------------------------------------------------------------

state_id_to_names

# is there more than one election in one ags in one year?
dupl <-df |>
  group_by(ags, ags_name, election_year) |>
  summarize(n = n()) |>
  filter(n > 1) |>
  print(n=Inf) |>
  mutate(id = paste0(ags,"_",election_year))
# no: none

# # Create .rds file of duplicates
# inspect <- df |>
#   mutate(id = paste0(ags,"_",election_year)) |>
#   filter(id %in% dupl$id) |>
#   arrange(ags, election_year)
# 
# saveRDS(inspect, "/Users/vincentheddesheimer/Downloads/duplicates.rds")

# Merge w/ cw -------------------------------------------------------------

# bind with crosswalks
df_naive_merge <- df |>
  left_join_check_obs(cw |> select(-ags_name), by = c("ags", "election_year" = "year")) |>
  arrange(ags, election_year)
# number of obs increases: but this is wanted, as we want to harmonize the data

# is there any ags that did not get merged to ags_21?
not_merged_naive <- df_naive_merge %>%
  filter(election_year < 2021) %>%
  filter(is.na(ags_21)) %>%
  select(ags, election_year) %>%
  distinct() %>%
  mutate(id = paste0(ags, "_", election_year))
not_merged_naive
# If we do not follow the steps below, there are 1,056 cases of unsuccessful merges.


# Dealing with unsuccessful mergers ---------------------------------------


# # 1. in 2011 for MeckPomm 
# 
# # define cases where we want to use year - 1
# ags_year_cw <- not_merged_naive %>%
#   filter(
#     grepl("^14", id)            # id starts with 14
#   ) %>%
#   pull(id)

# apply the rules
#
# Eight of these corrections (Thüringen 1994 x7 and MV 2004 Prebberede) are
# identical in code/county_elections/02_county_elec_harm_21.R, which now sources
# them from code/shared/ags_remaps.R. They are NOT sourced here, deliberately:
# `id` is built in this same mutate from the PRE-correction ags, and the year_cw
# block further down keys on that original id (Prebberede's
# `id == "13053108_2004" ~ 2004`). Rewriting ags before id is built would leave
# that override matching nothing. The shared file documents the divergence and
# is the place to look when adding a new correction to both pipelines.
df <- df |>
  mutate(
    id = paste0(ags, "_", election_year),
    # X. wrong AGS: checked with election results Leitband 
    # and manually matched ags names btw. election results & crosswalk files
    ags = case_when(
      id == "01051141_2008" ~ "01051111", # Süderheistedt 
      id == "01059186_2008" ~ "01059165", # Steinbergkirche 
      id == "01059187_2008" ~ "01059011", # Boren
      # 03361013_2001 is NOT remapped: see the year_cw override below.
      id == "05313000_2009" ~ "05334002", # Aachen
      # Aachen 2014/2020/2025 carry 05334002 in municipal_unharm since October 2026
      # Rheinland-Pfalz: the StaLA Sonderauswertung reports the whole 1969-2019
      # series on 2025 boundaries, so these five Gemeinden appear under codes
      # that only enter the crosswalk part-way through its span (07140502/03/04
      # from 2014, 07232502 from 2018, 07235207 from 2012). EVERY earlier
      # election has to be looked up under the code of the day. Keying this on
      # the id (= ags + year) covered only 1994/1999 (1994-2009 for Trittenheim),
      # so 2004/2009/2014 matched nothing and were dropped without a trace
      # (harm21 RP: -662 in 2004, -613 in 2009, -57 in 2014).
      ags == "07140502" & election_year >= 1990 & election_year < 2014 ~ "07135050", # Lahr
      ags == "07140503" & election_year >= 1990 & election_year < 2014 ~ "07135063", # Mörsdorf
      ags == "07140504" & election_year >= 1990 & election_year < 2014 ~ "07135094", # Zilshausen
      ags == "07232502" & election_year >= 1990 & election_year < 2018 ~ "07232021", # Brimingen
      ags == "07235207" & election_year >= 1990 & election_year < 2012 ~ "07231207", # Trittenheim
      id == "13053108_2004" ~ "13053109", # Prebberede
      # SA 1994
      id == "15159029_1994" ~ "15126310", # Merzien
      # SA 2005
      id == "15087275_2005" ~ "15260039", # Mansfeld
      id == "15086055_2005" ~ "15358017", # Gommern
      # SA 2006
      id == "15088195_2006" ~ "15265026", # Landsberg
      id == "15088235_2006" ~ "15261039", # Müseln
      
      # SA 2007
      id == "15086270_2007" ~ "15151066", # Zeppernick
      id == "15089040_2007" ~ "15367003", # Biere
      id == "15089080_2007" ~ "15367007", # Eggersdorf
      # 15362031 is the OTHER Eickendorf -- the one in the Ohrekreis, which
      # resolves to Oebisfelde-Weferlingen (15083411). This row is the Schönebeck
      # Eickendorf, whose code is 15367008 and which resolves to Bördeland
      # (15089042) alongside its siblings Biere 15367003 and Welsleben 15367027.
      # Currently unreachable -- municipal_unharm holds no Sachsen-Anhalt 2007 --
      # but it would have filed the election under the wrong municipality the day
      # that data is ingested.
      id == "15089085_2007" ~ "15367008", # Eickendorf (Schönebeck, not Ohrekreis)
      id == "15089160_2007" ~ "15367013", # Großmühlingen
      id == "15089190_2007" ~ "15367015", # Kleinmühlingen
      id == "15089335_2007" ~ "15367027", # Welsleben
      id == "15089370_2007" ~ "15367029", # Zens,
      
      # Saxony 
      id == "14017410_1994" ~ "14077300", # Neuhausen/ Erzgeb.
      id == "14018410_1994" ~ "14091200", # Lichtenau
      id == "14019510_1994" ~ "14074250", # Neukyhna
      id == "14020610_1994" ~ "14079210", # Frauendorf
      id == "14022610_1994" ~ "14094220", # Schönfeld-Weißig
      id == "14022620_1994" ~ "14094160", # Promnitztal
      id == "14025410_1994" ~ "14077020", # Bobritzsch
      id == "14027410_1994" ~ "14079190", # Eulatal
      id == "14027420_1994" ~ "14082230", # Langensteinbach
      id == "14029510_1994" ~ "14084430", # Vierkirchen
      id == "14029520_1994" ~ "14084370", # Schöpstal
      id == "14030710_1994" ~ "14083250", # Parthenstein
      id == "14030720_1994" ~ "14083020", # Bad Lausick
      id == "14030730_1994" ~ "14083320", # Thümmlitzwalde
      id == "14032510_1994" ~ "14082210", # Kriebstein
      id == "14032520_1994" ~ "14082410", # Striegistal
      # Tiefenbach b. Döbeln. Was mapped onto 07140150 (Tiefenbach in
      # Rheinland-Pfalz!) until 2026-07, which moved 6,219 Saxon votes into RP.
      id == "14032530_1994" ~ "14082450", # Tiefenbach -> ags_21 14522540 Striegistal
      id == "14033310_1994" ~ "14073040", # Chursbachtal
      id == "14035810_1994" ~ "14092480", # Schönteichen
      id == "14037710_1994" ~ "14079070", # Bienitz
      id == "14038610_1994" ~ "14086370", # Rosenbach
      id == "14039410_1994" ~ "14081190", # Hirtstein
      id == "14040710_1994" ~ "14080150", # Käbschütztal
      id == "14040720_1994" ~ "14080160", # Ketzerbachtal
      id == "14040730_1994" ~ "14080400", # Triebischtal
      id == "14041510_1994" ~ "14084300", # Quitzdorf am See
      id == "14041520_1994" ~ "14084440", # Waldhufen
      id == "14043610_1994" ~ "14089170", # Liebschützberg
      id == "14044810_1994" ~ "14087040", # Bahretal
      id == "14044820_1994" ~ "14087260", # Müglitztal
      id == "14047610_1994" ~ "14085270", # Röderaue
      id == "14047620_1994" ~ "14085110", # Hirschstein
      id == "14050410_1994" ~ "14087170", # Hohwald
      id == "14050420_1994" ~ "14087180", # Kirnitzschtal
      id == "14052510_1994" ~ "14089110", # Dreiheide
      id == "14052520_1994" ~ "14089250", # Pflückuff
      id == "14052530_1994" ~ "14089020", # Audenhain
      id == "14057310_1994" ~ "14081010", # Amtsberg
      id == "14058510_1994" ~ "14093030", # Crinitzberg
      # Thuriniga
      id == "16063047_1994" ~ "16016410", # Kupfersuhl
      id == "16063056_1994" ~ "16015420", # Möhra
      id == "16063057_1994" ~ "16063094", # Moorgrund
      id == "16068054_1994" ~ "16018580", # Töttelstädt
      id == "16069022_1994" ~ "16023360", # Heßberg
      id == "16073098_1994" ~ "16033700", # Weißen
      id == "16074023_1994" ~ "16041070", # Gernewitz
      TRUE ~ ags
    ),
    # 1. if ags is in ags_year_cw, use year - 1
    year_cw = case_when(
      # X. change year manually
      # NS
      id == "03355049_1991" ~ 1993, # Amt Neuhaus
      # Thedinghausen 03361013 enters the crosswalk in 2006, so its 2001
      # election cannot join at year_cw = 2001. It used to be remapped onto
      # neighbouring Riede 03361010, which added Thedinghausen's 5,773 electors
      # and 9,595 valid votes to Riede's own 2,079 / 3,262 and left
      # Thedinghausen with no 2001 observation. Only the NAME is wrong in the
      # 2001 source row ("Riede"); the code is right, and the electorate is
      # continuous with Thedinghausen's 6,058 in 2006. Join at the nearest
      # crosswalk vintage instead of moving the votes.
      id == "03361013_2001" ~ 2006,
      # # MV
      # id == "13053024_1999" ~ 1998, # Groß Nieköhr
      # id == "13053079_1999" ~ 1998, # Sabel
      # id == "13053084_1999" ~ 1998, # Striesdorf
      # id == "13055068_2009" ~ 2008, # Teschendorf
      # id == "13057045_1999" ~ 1998, # Kenz
      # id == "13057052_1999" ~ 1998, # Küstrow
      # id == "13062015_1999" ~ 1998, # Glashütte
      id == "13053108_2004" ~ 2004, # Prebberede
      # SA
      # id == "15159029_1994" ~ 1993, # Merzien
      # id == "15086270_2007" ~ 2006, # Zeppernick
      # id == "15089040_2007" ~ 2006, # Biere
      # id == "15089080_2007" ~ 2006, # Eggersdorf
      # id == "15089085_2007" ~ 2006, # Eickendorf
      # id == "15089160_2007" ~ 2006, # Großmühlingen
      # id == "15089190_2007" ~ 2006, # Kleinmühlingen
      # id == "15089335_2007" ~ 2006, # Welsleben
      # id == "15089370_2007" ~ 2006, # Zens
      id == "15087101_2008" ~ 2009, # Brücken-Hackpfüffel
      id == "15090635_2009" ~ 2010, # Zehrental
      id == "15090008_2009" ~ 2010, # Altmärkische Wische
      id == "15084442_2009" ~ 2010, # Schnaudertal
      id == "15083361_2009" ~ 2010, # Loitsche-Heinrichsberg
      # id == "15083362_2009" ~ 2010, # Niedere Börde
      id == "15084013_2009" ~ 2010, # Anhalt Süd
      id == "15084341_2009" ~ 2010, # Molauer Land
      # id == "15084014_2009" ~ 2010, # Molauer Land
      id == "15090003_2009" ~ 2010, # Aland
      id == "15090631_2009" ~ 2010, # Wust-Fischbeck
      id == "15083323_2009" ~ 2010, # Ingersleben
      id == "15085287_2009" ~ 2010, # Selke-Aue
      id == "15083557_2009" ~ 2010, # Westheide
      id == "15089041_2009" ~ 2010, # Bördeaue
      id == "15084207_2009" ~ 2010, # Gutenborn
      id == "15090007_2009" ~ 2010, # Altmärkische Höhe
      id == "15089043_2009" ~ 2010, # Börde-Hakel
      id == "15087031_2009" ~ 2010, # Arnstein
      id == "15087412_2009" ~ 2010, # Südharz
      id == "15089026_2009" ~ 2010, # Barby
      id == "15082256_2009" ~ 2010, # Osternienburger Land
      id == "15087386_2009" ~ 2010, # Seegebiet Mansfelder Land
      id == "15082301_2009" ~ 2010, # Raguhn-Jeßnitz
      id == "15082377_2009" ~ 2010, # Südliches Anhalt
      id == "15082241_2009" ~ 2010, # Muldestausee
      id == "15085228_2009" ~ 2010, # Oberharz am Brocken
      id == "15083411_2009" ~ 2010, # Oebisfelde-Weferlingen
      id == "15083298_2009" ~ 2010, # Hohe Börde
      
      # Saxony 1994 (the ones where we changed the ags)
      id == "14017410_1994" ~ 1994, # Neuhausen/ Erzgeb.
      id == "14018410_1994" ~ 1994, # Lichtenau
      id == "14019510_1994" ~ 1994, # Neukyhna
      id == "14020610_1994" ~ 1994, # Frauendorf
      id == "14022610_1994" ~ 1994, # Schönfeld-Weißig
      id == "14022620_1994" ~ 1994, # Promnitztal
      id == "14025410_1994" ~ 1994, # Bobritzsch
      id == "14027410_1994" ~ 1994, # Eulatal
      id == "14027420_1994" ~ 1994, # Langensteinbach
      id == "14029510_1994" ~ 1994, # Vierkirchen
      id == "14029520_1994" ~ 1994, # Schöpstal
      id == "14030710_1994" ~ 1994, # Parthenstein
      id == "14030720_1994" ~ 1994, # Bad Lausick
      id == "14030730_1994" ~ 1994, # Thümmlitzwalde
      id == "14032510_1994" ~ 1994, # Kriebstein
      id == "14032520_1994" ~ 1994, # Striegistal
      id == "14032530_1994" ~ 1994, # Tiefenbach
      id == "14033310_1994" ~ 1994, # Chursbachtal
      id == "14035810_1994" ~ 1994, # Schönteichen
      id == "14037710_1994" ~ 1994, # Bienitz
      id == "14038610_1994" ~ 1994, # Rosenbach
      id == "14039410_1994" ~ 1994, # Hirtstein
      id == "14040710_1994" ~ 1994, # Käbschütztal
      id == "14040720_1994" ~ 1994, # Ketzerbachtal
      id == "14040730_1994" ~ 1994, # Triebischtal
      id == "14041510_1994" ~ 1994, # Quitzdorf am See
      id == "14041520_1994" ~ 1994, # Waldhufen
      id == "14043610_1994" ~ 1994, # Liebschützberg
      id == "14044810_1994" ~ 1994, # Bahretal
      id == "14044820_1994" ~ 1994, # Müglitztal
      id == "14047610_1994" ~ 1994, # Röderaue
      id == "14047620_1994" ~ 1994, # Hirschstein
      id == "14050410_1994" ~ 1994, # Hohwald
      id == "14050420_1994" ~ 1994, # Kirnitzschtal
      id == "14052510_1994" ~ 1994, # Dreiheide
      id == "14052520_1994" ~ 1994, # Pflückuff
      id == "14052530_1994" ~ 1994, # Audenhain
      id == "14057310_1994" ~ 1994, # Amtsberg
      id == "14058510_1994" ~ 1994, # Crinitzberg
      id == "16063057_1994" ~ 1994, # Moorgrund
      # X. use 1998 for merging for ags in MeckPomm in 1999
      # id %in% not_merged_naive[not_merged_naive$election_year == 1999 & grepl("^13", not_merged_naive$id), ]$id ~ election_year - 1,
      id %in% not_merged_naive[not_merged_naive$election_year %in% c(2004, 2009) & grepl("^15", not_merged_naive$id), ]$id ~ election_year - 1,
      id %in% not_merged_naive[not_merged_naive$election_year %in% c(2009) & grepl("^15", not_merged_naive$id), ]$id ~ election_year + 1,
      id %in% not_merged_naive[not_merged_naive$election_year %in% c(2010) & grepl("^15", not_merged_naive$id), ]$id ~ election_year + 1,
      # X. use election_year - 1 for merging for ags in Saxony
      id %in% not_merged_naive[grepl("^12", not_merged_naive$id), ]$id ~ election_year - 1,
      id %in% not_merged_naive[grepl("^13", not_merged_naive$id), ]$id ~ election_year - 1,
      id %in% not_merged_naive[grepl("^14", not_merged_naive$id), ]$id ~ election_year - 1,
      id %in% not_merged_naive[grepl("^16", not_merged_naive$id), ]$id ~ election_year - 1,
      TRUE ~ election_year
    )
  )

# Guard the manual AGS remaps ---------------------------------------------
# Every hand-written remap above must (a) stay inside its own Bundesland and
# (b) point at a code the crosswalk actually knows for the year it is looked up
# in. This is what would have caught the one cross-state slip in the list:
# Saxon Tiefenbach 14032530 was rewritten to 07140150 — Tiefenbach in
# Rheinland-Pfalz — which parked 6,219 Saxon votes in RP in both harm files.
cw_keys <- cw |> distinct(ags, year)
remapped <- df |>
  mutate(ags_orig = str_sub(id, 1, 8)) |>
  filter(ags != ags_orig) |>
  distinct(ags_orig, ags, election_year, year_cw)
bad_remap <- bind_rows(
  remapped |>
    filter(str_sub(ags, 1, 2) != str_sub(ags_orig, 1, 2)) |>
    mutate(problem = "remap crosses state border"),
  remapped |>
    # only pre-2021 rows are looked up in `cw`; 2021 is kept unharmonised and
    # later years go through the 2025 -> 2021 chain further down
    filter(election_year < 2021) |>
    anti_join(cw_keys, by = c("ags", "year_cw" = "year")) |>
    mutate(problem = "remap target absent from crosswalk at year_cw")
)
if (nrow(bad_remap) > 0) {
  print(as.data.frame(bad_remap %>% arrange(ags_orig)))
  stop(nrow(bad_remap), " invalid manual AGS remap(s) — see table above")
}
cat("[OK] all", nrow(remapped), "manual AGS remaps stay in-state and resolve in the crosswalk\n")

# Merge crosswalks with election data -------------------------------------

# Merge crosswalks
df_cw <- df |>
  left_join_check_obs(cw, by = c("ags", "year_cw" = "year"))
# number of obs increases: but this is wanted, as we want to harmonize the data

glimpse(df_cw)

# is there any ags that did not get merged to ags_21?
# HARD STOP: an AGS the crosswalk cannot place is silently deleted from the
# output together with all of its votes (this is how the four Rheinland-Palatine
# StaLA codes lost 2004/2009/2014). Nothing may be dropped without being listed
# here on purpose.
gerda_audit_mapping(
  df |> filter(election_year < 2021), df_cw |> filter(election_year < 2021),
  "id", "ags_21", "municipal_21_historical", target_codes = cw$ags_21)
gerda_audit_mapping(
  df |> filter(election_year == 2021),
  df |> filter(election_year == 2021) |> mutate(ags_21 = ags),
  "id", "ags_21", "municipal_21_identity", weight = NULL, target_codes = cw$ags_21)

allowed_unmatched <- character(0) # (ags, election_year) ids allowed to fail
not_merged <- df_cw %>%
  filter(election_year < 2021) %>%
  filter(is.na(ags_21)) %>%
  select(ags, ags_name.x, election_year, id, year_cw, valid_votes) %>%
  distinct()
if (nrow(not_merged) > 0) {
  print(as.data.frame(not_merged %>% arrange(ags, election_year)), max = 2000)
  cat("unmatched rows:", nrow(not_merged),
      "| valid votes at stake:", sum(not_merged$valid_votes, na.rm = TRUE), "\n")
}
stopifnot(all(not_merged$id %in% allowed_unmatched))

# Flag the cases where we had to change the ags
df_cw <- df_cw |>
  mutate(
    flag_unsuccessful_naive_merge = ifelse(id %in% not_merged_naive$id, 1, 0)
  )

table(df_cw$flag_unsuccessful_naive_merge, useNA = "ifany")

glimpse(df_cw)



# Harmonize ---------------------------------------------------------------

# Weighted sums
sums <- df_cw |>
  filter(election_year < 2021) |>  # Only harmonize years before 2021
  mutate(.vw = is.na(number_voters) & !is.na(valid_votes)) |>
  group_by(ags_21, ags_name_21, election_year) |>
  summarise(
    # 1+2+3: Weighted sum
    across(eligible_voters:valid_votes, ~ sum(.x * pop_cw, na.rm = TRUE)),
    # a predecessor with votes but a withheld voter count (NA in municipal_unharm,
    # see voter_count_corrections.csv) makes the target's count unknown, not 0
    .withheld = any(.vw & pop_cw > 0),
    .groups = "drop"
  ) |>
  mutate(number_voters = if_else(.withheld, NA_real_, number_voters)) |>
  select(-.withheld) |>
  rename(
    ags = ags_21, year = election_year, ags_name = ags_name_21
  ) |>
  mutate(
    turnout = number_voters / eligible_voters
  )

# Party shares: pooled over the predecessors' voters, pop_cw * number_voters
# (see pool_party_shares.R). Until December 2026 this was
# weighted.mean(share, w = pop_cw), which gave every whole municipality that
# merged the same weight whatever its size.
source("code/municipality_elections/pool_party_shares.R")
share_cols <- names(df)[which(names(df) == "cdu_csu"):which(names(df) == "other")]
means <- df_cw |>
  filter(election_year < 2021) |>  # Only harmonize years before 2021
  pool_party_shares("ags_21", "pop_cw", share_cols) |>
  select(-share_weight_base) |>
  rename(ags = ags_21, year = election_year)

# flags
flags <- df_cw |>
  filter(election_year < 2021) |>  # Only harmonize years before 2021
  group_by(ags_21, election_year) |>
  summarise(
    # for all that start with replaced_ take maximum
    across(c(starts_with("replaced_"), flag_unsuccessful_naive_merge), ~ gerda_flag_max(.x, pop_cw)),
    flag_majority_vote = as.integer(gerda_flag_max(flag_majority_vote, pop_cw)),
    .groups = "drop"
  ) |>
  rename(
    ags = ags_21, year = election_year
  )

## Election date and type ---------------------------------------------------

# Neither is a count, so neither can be summed: take them from the predecessor
# that contributes most of the target's electorate. Until 2026-09 the sums /
# means / flags above were the only aggregates, so election_date and
# election_type came out NA for every harmonised row (100 % in 12 of 16 states)
# although municipal_unharm has both for every row.
# flag_mixed_election_date = 1 where the predecessors voted on different days
# (e.g. a by-election in one of them), so the date describes only the largest.
harm_meta <- function(d, target, weight) {
  d |>
    mutate(.w = coalesce(eligible_voters * .data[[weight]], 0)) |>
    group_by(.data[[target]], election_year) |>
    summarise(
      # before election_date is overwritten: summarise() evaluates in order, so
      # computed after it the flag saw one date and was 0 in every row until
      # December 2026
      flag_mixed_election_date = as.integer(n_distinct(election_date, na.rm = TRUE) > 1),
      election_date = election_date[which.max(.w)],
      election_type = election_type[which.max(.w)],
      .groups = "drop"
    ) |>
    relocate(flag_mixed_election_date, .after = election_type) |>
    rename(ags = all_of(target), year = election_year)
}
meta <- harm_meta(df_cw |> filter(election_year < 2021), "ags_21", "pop_cw")

## Population & area: weighted sums ----------------------------------------

area_pop <- df_cw |>
  filter(election_year < 2021) |>
  group_by(ags_21, election_year) |>
  summarise(
    area = sum(area * area_cw, na.rm = TRUE),
    population = sum(population * pop_cw, na.rm = TRUE)
  ) |>
  # Round
  mutate(
    area = round(area, digits = 2),
    population = round(population, digits = 1)
  ) |>
  ungroup() |>
  rename(ags = ags_21, year = election_year)

# Post-2021 harmonization (mapping to 2021 boundaries) --------------------

# Column names of the flags (share_cols is defined above, with the means)
flag_cols  <- names(df)[grepl("^replaced_", names(df))]

# --- Map 2023/2024 data to ags_25 via ags_1990_to_2025_crosswalk ---
df_post21_pre25 <- df |>
  filter(election_year > 2021 & election_year < 2025) |>
  left_join(
    cw_25_full |> select(ags, year, ags_25, pop_cw, area_cw, population, area),
    by = c("ags", "election_year" = "year")
  ) |>
  # Chain to ags_21
  left_join(
    cw_25_to_21 |> select(ags_25, ags_21, pop_w_25_21, area_w_25_21),
    by = "ags_25"
  ) |>
  mutate(
    final_pop_cw  = pop_cw * pop_w_25_21,
    final_area_cw = area_cw * area_w_25_21
  )

# --- Map 2025+ data directly via cw_25_to_21 (incl. the 2026 HE Kommunalwahl,
#     whose AGS are on 2025 boundaries) ---
# The 2025+ rows take BBSR's 31.12.2024 on 2025 boundaries instead of the 2021 mass
# in cw_25_to_21.
cov_24_on_25 <- read_rds("data/crosswalks/final/crosswalk_ags_2024_to_2025.rds") |>
  group_by(ags_25) |>
  summarise(
    area = sum(area * area_cw, na.rm = TRUE),
    population = sum(population * pop_cw, na.rm = TRUE),
    .groups = "drop"
  ) |>
  transmute(ags_25, cov_area = area, cov_pop = population)
df_post21_25 <- df |>
  filter(election_year >= 2025) |>
  mutate(ags_25 = ags) |>
  left_join(
    cw_25_to_21,
    by = "ags_25"
  ) |>
  left_join(cov_24_on_25, by = "ags_25") |>
  mutate(
    final_pop_cw  = pop_w_25_21,
    final_area_cw = area_w_25_21,
    area = cov_area,
    population = cov_pop
  ) |>
  select(-cov_area, -cov_pop)

# --- Combine all post-2021 data ---
df_post21_cw <- bind_rows(df_post21_pre25, df_post21_25)

# Check for unsuccessful merges in post-2021 data
# HARD STOP, as above: an unplaced AGS disappears from the output with all of
# its votes. (This is what swallowed the three Niedersachsen Samtgemeinde
# aggregates in 2021 without a word.)
gerda_audit_mapping(
  df |> filter(election_year > 2021), df_post21_cw,
  "id", "ags_21", "municipal_21_backward", weight = "final_pop_cw",
  target_codes = cw$ags_21)

allowed_unmatched_post21 <- character(0)
not_merged_post21 <- df_post21_cw |>
  filter(is.na(ags_21)) |>
  select(ags, ags_name, ags_25, election_year, valid_votes) |>
  distinct() |>
  mutate(id = paste0(ags, "_", election_year))
cat("Post-2021 unsuccessful merges:", nrow(not_merged_post21), "\n")
if (nrow(not_merged_post21) > 0) {
  print(as.data.frame(not_merged_post21 %>% arrange(ags, election_year)), max = 2000)
  cat("valid votes at stake:", sum(not_merged_post21$valid_votes, na.rm = TRUE), "\n")
}
stopifnot(all(not_merged_post21$id %in% allowed_unmatched_post21))

# Every source row must hand out exactly 100% of itself across its 2021 targets.
# Grouped on `id` (the ORIGINAL ags + year), not on the possibly remapped ags:
# several source rows may legitimately be routed through one crosswalk entry.
w_chk <- df_post21_cw |>
  filter(!is.na(ags_21)) |>
  group_by(id) |>
  summarise(w = sum(final_pop_cw, na.rm = TRUE), .groups = "drop") |>
  filter(abs(w - 1) > 0.01)
if (nrow(w_chk) > 0) print(as.data.frame(w_chk), max = 2000)
stopifnot(nrow(w_chk) == 0)

# Weighted sums for voter counts
sums_post21 <- df_post21_cw |>
  filter(!is.na(ags_21)) |>
  mutate(ags_21 = as.character(ags_21)) |>
  mutate(.vw = is.na(number_voters) & !is.na(valid_votes)) |>
  group_by(ags_21, election_year) |>
  summarise(
    # an unknown count of a predecessor with weight (Rheinland-Pfalz 2024: the
    # Mehrheitswahl Gemeinden, which have no counts, and withheld electorates)
    # makes the target's count unknown; sum(na.rm = TRUE) published it as 0
    across(eligible_voters:valid_votes,
           ~ if (any(is.na(.x) & !is.na(final_pop_cw) & final_pop_cw > 0)) NA_real_
             else sum(.x * final_pop_cw, na.rm = TRUE)),
    # a predecessor with votes but a withheld voter count (NA in municipal_unharm,
    # see voter_count_corrections.csv) makes the target's count unknown, not 0
    .withheld = any(.vw & final_pop_cw > 0),
    .groups = "drop"
  ) |>
  mutate(number_voters = if_else(.withheld, NA_real_, number_voters)) |>
  select(-.withheld) |>
  mutate(turnout = number_voters / eligible_voters)

# Get ags_name_21 from existing crosswalk
ags_names_21 <- cw |>
  mutate(ags_21 = as.character(ags_21)) |>
  distinct(ags_21, ags_name_21)

sums_post21 <- sums_post21 |>
  mutate(ags_21 = as.character(ags_21)) |>
  left_join(ags_names_21, by = "ags_21") |>
  rename(ags = ags_21, year = election_year, ags_name = ags_name_21)

# Party shares, pooled over the voters as above
means_post21 <- df_post21_cw |>
  filter(!is.na(ags_21)) |>
  mutate(ags_21 = as.character(ags_21)) |>
  pool_party_shares("ags_21", "final_pop_cw", share_cols) |>
  select(-share_weight_base) |>
  rename(ags = ags_21, year = election_year)

# Flags
flags_post21 <- df_post21_cw |>
  filter(!is.na(ags_21)) |>
  mutate(
    ags_21 = as.character(ags_21),
    flag_unsuccessful_naive_merge = 0
  ) |>
  group_by(ags_21, election_year) |>
  summarise(
    across(c(all_of(flag_cols), flag_unsuccessful_naive_merge), ~ gerda_flag_max(.x, final_pop_cw)),
    flag_majority_vote = as.integer(gerda_flag_max(flag_majority_vote, final_pop_cw)),
    .groups = "drop"
  ) |>
  rename(ags = ags_21, year = election_year)

# Area/population
area_pop_post21 <- df_post21_cw |>
  filter(!is.na(ags_21)) |>
  mutate(ags_21 = as.character(ags_21)) |>
  group_by(ags_21, election_year) |>
  summarise(
    area = sum(area * final_area_cw, na.rm = TRUE),
    population = sum(population * final_pop_cw, na.rm = TRUE)
  ) |>
  mutate(
    area = round(area, digits = 2),
    population = round(population, digits = 1)
  ) |>
  ungroup() |>
  rename(ags = ags_21, year = election_year)

# Election date and type (see harm_meta())
meta_post21 <- harm_meta(
  df_post21_cw |> filter(!is.na(ags_21)) |> mutate(ags_21 = as.character(ags_21)),
  "ags_21", "final_pop_cw")

# Assemble post-2021 harmonized data
df_harm_post21 <- sums_post21 |>
  left_join_check_obs(means_post21, by = c("ags", "year")) |>
  left_join_check_obs(flags_post21, by = c("ags", "year")) |>
  left_join_check_obs(meta_post21, by = c("ags", "year")) |>
  left_join_check_obs(area_pop_post21, by = c("ags", "year")) |>
  mutate(ags = pad_zero_conditional(ags, 7))


# Create full df ----------------------------------------------------------


glimpse(sums)
glimpse(means)
glimpse(flags)
glimpse(area_pop)
glimpse(ags21)


ags21 <- ags21 |> mutate(ags = pad_zero_conditional(ags, 7))

# Merge harmonized data
df_harm <- sums |>
  left_join_check_obs(means, by = c("ags", "year")) |>
  left_join_check_obs(flags, by = c("ags", "year")) |>
  left_join_check_obs(meta, by = c("ags", "year")) |>
  left_join_check_obs(area_pop, by = c("ags", "year")) |>
  # Bind 2021 data (that was unharmonized)
  bind_rows(df_cw |>
    filter(election_year == 2021) |>
    mutate(ags_name = ags_name.x) |>
    select(-c(ags_name.x, ags_name.y, ags_name_21, emp_cw, employees, year_cw, id)) |>
    rename(year = election_year) |>
    mutate(ags = pad_zero_conditional(ags, 7))) |>
  # Bind post-2021 harmonized data (2023, 2024, 2025 mapped to 2021 boundaries)
  bind_rows(df_harm_post21) |>
  # Create state variable
  mutate(
    ags = pad_zero_conditional(ags, 7),
    state = str_sub(ags, end = -7),
    county = substr(ags, 1, 5)
  ) |>
  relocate(state, .after = year) |>
  relocate(county, .after = state) |>
  mutate(ags = pad_zero_conditional(ags, 7)) |>
  # Merge with 2021 area and population data
  left_join_check_obs(ags21, by = c("ags", "year")) |>
  mutate(
    area = ifelse(!is.na(area.x), area.x, area.y),
    population = ifelse(!is.na(population.x), population.x, population.y)
  ) |>
  select(-c(area.x, area.y, population.x, population.y)) |>
  rename(election_year = year) |>
  arrange(ags, election_year) |>
  mutate(ags = pad_zero_conditional(ags, 7))

glimpse(df_harm)

# remove ags == NA
df_harm <- df_harm |>
  filter(!is.na(ags))

# Crosswalk columns carried in by the bound 2021 rows are empty in every row of
# the output; drop them rather than publish them.
leftover_cols <- intersect(c("ags_21", "ags_25", "pop_cw", "area_cw", "weights"), names(df_harm))
stopifnot(all(vapply(df_harm[leftover_cols], function(x) all(is.na(x)), logical(1))))
df_harm <- df_harm |> select(-all_of(leftover_cols))

# Every row now carries its election type and its date (the four
# Sachsen-Anhalt rows of 2005/2006 without a date have their source dates since
# December 2026).
stopifnot(!anyNA(df_harm$election_type), !anyNA(df_harm$election_date))
df_harm <- df_harm |>
  mutate(flag_mixed_election_date = coalesce(flag_mixed_election_date, 0L))

glimpse(df_harm)

# View(df_harm %>%
#   filter(election_year == 2021))

# View(df_harm %>%
#   filter(ags == "06411000"))

## Add state_name and relocate metadata to the front
df_harm <- df_harm |>
  mutate(state_name = haschaR::state_id_to_names(substr(as.character(ags), 1, 2))) |>
  dplyr::relocate(dplyr::any_of(c(
    "ags", "election_year", "election_date",
    "ags_name", "state_name", "state"
  )))

# Elections after the covariates' last year take that year's values, marked as in
# state_harm_* (BBSR's last year is 31.12.2024).
df_harm <- df_harm |>
  mutate(flag_covars_carried_forward = as.integer(election_year > 2024))

## save
fwrite(df_harm, "data/municipal_elections/final/municipal_harm.csv")
write_rds(df_harm, "data/municipal_elections/final/municipal_harm.rds", compress = "gz")


# Create plot -------------------------------------------------------------

# Load municipality level data
muni <- read_rds("data/covars_municipality/final/ags_area_pop_emp.rds") |>
  rename(ags = ags_21) |>
  mutate(ags = pad_zero_conditional(ags, 7))

df_harm <- read_rds("data/municipal_elections/final/municipal_harm.rds")

# look at how many obs per year
df_harm |>
  group_by(election_year) |>
  summarise(n = n()) |>
  print(n = Inf)

# look at how many observations for each state and year
df_harm |>
  group_by(state, election_year) |>
  summarise(n = n()) |>
  arrange(state, election_year) |>
  print(n = Inf)

muni_21 <- df_harm |>
  filter(election_year == 2021) |>
  dplyr::select(ags, cdu_csu, gruene, spd)

# count number of municipalities
df_harm |>
  distinct(ags) |>
  nrow()

# count number of election years
df_harm |>
  distinct(election_year) |>
  nrow()

# Merge
df_final <- muni |>
  left_join_check_obs(df_harm, by = c("ags", "year" = "election_year"))

# Create variable indicating whether there was election in given year
df_final <- df_final |>
  mutate(
    election_bin = ifelse(!is.na(turnout), 1, 0)
  )

glimpse(df_final)

# state variable
df_final <- df_final |>
  mutate(
    state = substr(ags, 1, 2),
    state_name = state_id_to_names(state)
  )

table(df_harm$election_year)

# create plot_df
plot_df <- df_final |>
  group_by(state_name, year) |>
  summarise(election_bin = max(election_bin, na.rm = TRUE)) |>
  ungroup() |>
  # Add special handling for Saxony-Anhalt 2006-2009 and 2011
  mutate(
    election_bin = case_when(
      state_name == "Saxony-Anhalt" & year %in% c(2005:2008, 2010) ~ 2, # Use 2 for irregular elections
      TRUE ~ election_bin
    )
  )

plot_df |>
  ggplot(aes(x = as.numeric(year), 
             y = factor(state_name, 
                        levels = rev(levels(factor(state_name)))), 
             fill = as.factor(election_bin))
  ) +
  geom_tile(color = "white") + # Add borders to the squares
  scale_fill_manual(
    values = c("1" = "grey20", "0" = "white", "2" = "grey70"), # grey70 for irregular elections
    name = "Election",
    labels = c("1" = "Election Held", "0" = "Data Unavailable", "2" = "Irregular Election")
  ) +
  labs(x = "Year", y = "State") +
  theme_hanno() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    legend.position = "none"
  ) +
  scale_x_continuous(breaks = seq(1990, 2025, 5))

ggsave("output/figures/muni_elections.pdf", width = 7, height = 4)

# Plot to show when AfD enters 

# Step 1: Identify AfD presence and classify state-year pairs
afd_plot_data <- df_final |>
  group_by(state_name, year) |>
  summarise(
    afd_present = any(afd != 0 | !is.na(afd), na.rm = TRUE),
    election_held = any(!is.na(election_bin) & election_bin == 1, na.rm = TRUE)
  ) |>
  mutate(
    category = case_when(
      !election_held ~ "No Election",                  # No election
      election_held & !afd_present ~ "Election No AfD", # Election but no AfD
      election_held & afd_present ~ "Election With AfD" # Election with AfD
    )
  ) |>
  ungroup()

# Step 2: Plot the data
afd_plot_data |>
  ggplot(aes(x = as.numeric(year), 
             y = factor(state_name, 
                        levels = rev(levels(factor(state_name)))), 
             fill = category)
  ) +
  geom_tile(color = "white") + # Add borders to the squares
  scale_fill_manual(
    values = c(
      "No Election" = "white", 
      "Election No AfD" = "grey", 
      "Election With AfD" = "#009EE0" # AfD blue
    ), 
    name = "Category",
    labels = c(
      "No Election" = "No Election", 
      "Election No AfD" = "Election but No AfD", 
      "Election With AfD" = "Election with AfD"
    )
  ) +
  labs(
    x = "Year", 
    y = "State"
  ) +
  theme_hanno() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    legend.position = "none"
  ) +
  scale_x_continuous(breaks = seq(1990, 2025, 5))

ggsave("output/figures/muni_elections_afd.pdf", width = 7, height = 4)

# view(df_final %>%
#        filter(state_name == "Mecklenburg-Vorpommern", year == 2014, !is.na(afd)))


# move_plots_to_overleaf("code")


# check number of munis in schleswig holstein per year

df_harm %>%
  filter(state == "01") %>%
  group_by(election_year) %>%
  summarise(n = n_distinct(ags)) %>%
  print(n = Inf)

### END