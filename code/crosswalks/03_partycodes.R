# Party crosswalk: GERDA federal party columns -> ParlGov attributes and PolPaL IDs
# Vincent Heddesheimer
# 2024-12-10: first version, ParlGov matched by party name.
# 2026-12-04: ParlGov pinned to the 2024 release and matched by ParlGov party_id;
#   PolPaL IDs added (polpal_id, polpal_id_earlier, polpal_id_since); dkp no longer
#   mapped to the KPD; ParlGov links added for rep, dvu, bp, familie, bfb and graue;
#   b90_gr mapped to the 1990 East list (ParlGov 255); the 2025 party columns added.
#
# Output: data/crosswalks/party_crosswalk.rds, one row per party column of the
# federal municipality files. The gerda R package ships the same table as
# `lookup_table` and looks rows up with match(), so party_gerda must stay unique.
#
# Inputs (pinned copies, see the README in each folder):
#   data/crosswalks/raw/parlgov_2024/view_party_germany.csv
#   data/crosswalks/raw/polpal_2026-12-04/PolPaL_entities_DEU.csv
#   data/crosswalks/raw/polpal_2026-12-04/PolPaL_entries_parlgov-2024_DEU.csv
#
# Six columns hold one party up to an election year and its successor (or, for
# graue/die_grauen, an unrelated later party) from then on. For them, polpal_id is
# the party of the column's latest election, polpal_id_earlier the party before
# polpal_id_since (the first federal election year of polpal_id). Per-year ID:
#   if_else(!is.na(polpal_id_since) & election_year < polpal_id_since,
#           polpal_id_earlier, polpal_id)

pacman::p_load(tidyverse, here)
here::i_am("code/crosswalks/03_partycodes.R")


# 1. GERDA federal party columns and the elections they have votes in ----------

fed_dir <- here("data", "federal_elections", "municipality_level", "final")
fed_files <- c(
  "federal_muni_raw.rds",     # counts, source party names (119 columns)
  "federal_muni_unharm.rds",  # shares; merges some source names (gruene, linke_pds, graue, ...)
  "federal_muni_harm_21.rds",
  "federal_muni_harm_25.rds"
)

party_columns <- function(d) {
  n <- names(d)
  n[which(n == "cdu"):which(n == "zentrum")]
}

fed <- map(fed_files, ~ read_rds(file.path(fed_dir, .x)))

# Column order: first appearance across the files (raw first)
parties <- unique(unlist(map(fed, party_columns)))

# Election years in which a column has any votes, in any of the files
party_years <- map_dfr(fed, function(d) {
  cols <- party_columns(d)
  d %>%
    group_by(election_year) %>%
    summarise(across(all_of(cols), ~ any(.x > 0, na.rm = TRUE)), .groups = "drop") %>%
    pivot_longer(-election_year, names_to = "party_gerda", values_to = "has_votes")
}) %>%
  filter(has_votes) %>%
  distinct(party_gerda, election_year)

election_dates <- fed[[1]] %>%
  distinct(election_year, election_date) %>%
  mutate(election_date = as.Date(election_date))
stopifnot(!anyDuplicated(election_dates$election_year))

# Votes per column and election (raw file, counts), for the coverage summary
raw_votes <- fed[[1]] %>%
  group_by(election_year) %>%
  summarise(valid_votes = sum(valid_votes, na.rm = TRUE),
            across(all_of(party_columns(fed[[1]])), ~ sum(.x, na.rm = TRUE)),
            .groups = "drop")
rm(fed)


# 2. ParlGov 2024 release (Germany) ---------------------------------------------

parlgov_ger <- read_csv(
  here("data", "crosswalks", "raw", "parlgov_2024", "view_party_germany.csv"),
  col_types = cols(
    .default = col_double(),
    country_name_short = col_character(), country_name = col_character(),
    party_name_short = col_character(), party_name_english = col_character(),
    party_name = col_character(), party_name_ascii = col_character(),
    family_name_short = col_character(), family_name = col_character()
  )
) %>%
  select(-c(country_name_short, country_name))
stopifnot(!anyDuplicated(parlgov_ger$party_id))


# 3. PolPaL snapshot of 2026-12-04 (German entities, ParlGov links) ------------

polpal_dir <- here("data", "crosswalks", "raw", "polpal_2026-12-04")
polpal_de <- read_csv(file.path(polpal_dir, "PolPaL_entities_DEU.csv"),
                      col_types = cols(.default = col_character())) %>%
  mutate(polpalId = as.integer(polpalId))
polpal_parlgov <- read_csv(file.path(polpal_dir, "PolPaL_entries_parlgov-2024_DEU.csv"),
                           col_types = cols(.default = col_character())) %>%
  filter(!is.na(polpalId)) %>%
  transmute(
    parlgov_id = as.numeric(entryEntityId),
    file = datasetKey,  # parlgov-parties or parlgov-elections
    # parties-file rows have no date (NA-NA-NA -> NA)
    election_date = as.Date(sprintf("%s-%s-%s", entryYear, entryMonth, entryDay),
                            format = "%Y-%m-%d"),
    polpal_id = as.integer(polpalId),
    link_start = as.integer(linkStartYear),
    link_end = as.integer(linkEndYear)
  )


# 4. Hand-coded IDs --------------------------------------------------------------
# parlgov_id: ParlGov party_id. polpal_id etc.: PolPaL IDs (= Party Facts IDs where
# one exists). Columns not listed get no ID. Every ID was checked by hand against
# the party's name on the Bundeswahlleiter's files, the years and states it ran in,
# and the PolPaL entity names (2026-12-04).

ids <- tribble(
  ~party_gerda,           ~parlgov_id, ~polpal_id, ~polpal_id_earlier, ~polpal_id_since,
  # Through ParlGov: PolPaL's own links of the ParlGov party give the PolPaL ID
  "cdu",                   808,  1375L, NA,   NA,
  "csu",                  1180,  1731L, NA,   NA,
  "spd",                   558,   383L, NA,   NA,
  "fdp",                   543,   573L, NA,   NA,
  "afd",                  2253,  1976L, NA,   NA,
  "npd",                  1537,  1723L, NA,   NA,   # PolPaL 1723: NPD, since 2023 "Die Heimat"
  "rep",                   524,   720L, NA,   NA,
  "dvu",                  1506,   695L, NA,   NA,
  "bp",                   1131,    61L, NA,   NA,
  "zentrum",               137,  1798L, NA,   NA,
  "odp",                  2736,  7345L, NA,   NA,
  "freie_wahler",           41,  1090L, NA,   NA,
  "piraten",               865,  1287L, NA,   NA,
  "die_partei",           2649,  6126L, NA,   NA,
  "diebasis",             2821,  8993L, NA,   NA,
  "ssw",                  2850,    50L, NA,   NA,
  "tierschutz",            301,   749L, NA,   NA,
  "tierschutzpartei",      301,   749L, NA,   NA,
  "die_tierschutzpartei",  301,   749L, NA,   NA,
  # Greens: Die Gruenen (PolPaL 10) through 1990, Buendnis 90/Die Gruenen (1816) from 1994.
  # In 1990 the East German votes in `gruene` (unharm, harm) are the East list (PolPaL 865).
  "grune",                 772,  1816L, 10L, 1994L,
  "gruene",                772,  1816L, 10L, 1994L,
  "b90_gr",                255,   865L, NA,   NA,   # 1990 East list Buendnis 90/Gruene - BuergerInnenbewegung
  # PDS (PolPaL 86) through 2005 (Linkspartei.PDS), Die Linke (1545) from 2009
  "pds",                   791,    86L, NA,   NA,
  "die_linke",             791,  1545L, 86L, 2009L,
  "linke_pds",             791,  1545L, 86L, 2009L,
  # Die Grauen - Graue Panther (ParlGov 292, PolPaL 1652) 1990-2005, dissolved 2008;
  # 2017 and 2021: Die Grauen - Fuer alle Generationen (PolPaL 9630), a new party
  # founded in 2017 (Berlin list only). ParlGov 292 fits only the years before 2017.
  "graue",                 292,  9630L, 1652L, 2017L,
  "die_grauen",            292,  9630L, 1652L, 2017L,
  # ParlGov only: no PolPaL entity (BFB) or no PolPaL link of the ParlGov party (Fam)
  "bfb",                  1720,    NA,  NA,   NA,
  "familie",              1235, 10081L, NA,   NA,
  # PolPaL only, matched by name
  "dkp",                    NA,  9629L, NA,   NA,   # Deutsche Kommunistische Partei (not the KPD)
  "bsw",                    NA,  9592L, NA,   NA,
  "mlpd",                   NA, 10089L, NA,   NA,
  "buso",                   NA, 10084L, NA,   NA,
  "pbc",                    NA, 10097L, NA,   NA,
  "schill",                 NA, 10079L, NA,   NA,   # Partei Rechtsstaatlicher Offensive, short name Schill until 2004
  "offensive_d",            NA, 10079L, NA,   NA,
  "violetten",              NA, 10080L, NA,   NA,
  "die_violetten",          NA, 10080L, NA,   NA,
  "agfg",                   NA, 10092L, NA,   NA,
  "ad_demokraten",          NA, 10087L, NA,   NA,
  "bge",                    NA, 10088L, NA,   NA,
  "dib",                    NA, 10083L, NA,   NA,
  "v_partei3",              NA, 10085L, NA,   NA,
  "die_humanisten",         NA, 10082L, NA,   NA,
  "pdh",                    NA, 10082L, NA,   NA,
  "b",                      NA, 10096L, NA,   NA,   # B* (bergpartei, die ueberpartei), Berlin 2017
  "mg",                     NA, 10086L, NA,   NA,   # Magdeburger Gartenpartei (2017), renamed Gartenpartei
  "gartenpartei",           NA, 10086L, NA,   NA,
  "bundnis_c",              NA, 10090L, NA,   NA,
  "pdf",                    NA, 10095L, NA,   NA,
  "volt",                   NA,  9943L, NA,   NA,
  "team_todenhofer",        NA,  9944L, NA,   NA
) %>%
  mutate(across(c(polpal_id, polpal_id_earlier, polpal_id_since), as.integer))
# Left without an ID on purpose:
# - kpd (1983, 1990, 2002): later parties of that name (the renamed KPD/ML in 1983,
#   the KPD founded in 1990), not the KPD banned in 1956 (PolPaL 1135).
# - frauen, die_frauen: the Frauenpartei (1979) and Feministische Partei DIE FRAUEN
#   (founded 1995; the Frauenpartei joined it in 1997) share these columns, and
#   PolPaL's only match (10093 "Frauenpartei") has no Wikidata link or later name.
# - every other column: no PolPaL entity as of 2026-12-04.

# Short names each ID must carry in the pinned files (guards against typos)
expect_parlgov <- c(
  `808` = "CDU", `1180` = "CSU", `558` = "SPD", `543` = "FDP", `2253` = "AfD",
  `1537` = "NPD", `524` = "Rep", `1506` = "DVU", `1131` = "BP", `137` = "DZ",
  `2736` = "ODP", `41` = "FW", `865` = "Pi", `2649` = "PARTEI", `2821` = "dieBasis",
  `2850` = "SSW", `301` = "Tier", `772` = "B90/Gru", `255` = "B90/Gr",
  `791` = "PDS|Li", `292` = "Grau", `1720` = "BFB", `1235` = "Fam"
)
expect_polpal <- c(
  `1375` = "CDU", `1731` = "CSU", `383` = "SPD", `573` = "FDP", `1976` = "AfD",
  `1723` = "H", `720` = "REP", `695` = "DVU", `61` = "BP", `1798` = "DZP",
  `7345` = "ÖDP", `1090` = "FW", `1287` = "Piraten", `6126` = "Die PARTEI",
  `8993` = "dieBasis", `50` = "SSW", `749` = "Tier", `1816` = "B90/Gr", `10` = "Grüne",
  `865` = "B90/Gr-BB", `86` = "PDS", `1545` = "Linke", `9630` = "Die Grauen",
  `1652` = "GRAUE", `10081` = "Familienpartei", `9629` = "DKP", `9592` = "BSW",
  `10089` = "MLPD", `10084` = "BüSo", `10097` = "PBC", `10079` = "Offensive D",
  `10080` = "Die Violetten", `10092` = "AGFG", `10087` = "AD-D", `10088` = "BGE",
  `10083` = "DiB", `10085` = "V-Partei³", `10082` = "PdH", `10096` = "B*",
  `10086` = "Gartenpartei", `10090` = "Bündnis C", `10095` = "PdF", `9943` = "Volt",
  `9944` = "Todenhöfer"
)


# 5. Checks -------------------------------------------------------------------------

stopifnot(
  !anyDuplicated(ids$party_gerda),
  all(ids$party_gerda %in% parties),
  # earlier ID and switch year come together
  identical(is.na(ids$polpal_id_earlier), is.na(ids$polpal_id_since)),
  all(is.na(ids$polpal_id_earlier) | !is.na(ids$polpal_id))
)

# Every ID exists in the pinned files under the expected short name
used_parlgov <- unique(na.omit(ids$parlgov_id))
used_polpal <- unique(na.omit(c(ids$polpal_id, ids$polpal_id_earlier)))
stopifnot(
  setequal(as.character(used_parlgov), names(expect_parlgov)),
  setequal(as.character(used_polpal), names(expect_polpal))
)
pg_names <- setNames(parlgov_ger$party_name_short, parlgov_ger$party_id)
pp_names <- setNames(polpal_de$nameShort, polpal_de$polpalId)
bad_pg <- expect_parlgov[pg_names[names(expect_parlgov)] != expect_parlgov |
                           is.na(pg_names[names(expect_parlgov)])]
bad_pp <- expect_polpal[pp_names[names(expect_polpal)] != expect_polpal |
                          is.na(pp_names[names(expect_polpal)])]
if (length(bad_pg) || length(bad_pp)) {
  stop("ID/name mismatch. ParlGov: ", paste(names(bad_pg), collapse = ", "),
       "; PolPaL: ", paste(names(bad_pp), collapse = ", "))
}

# A split column must have votes both before and from its switch year
split_check <- ids %>%
  filter(!is.na(polpal_id_since)) %>%
  left_join(party_years, by = "party_gerda", relationship = "one-to-many") %>%
  group_by(party_gerda, polpal_id_since) %>%
  summarise(before = any(election_year < polpal_id_since),
            since = any(election_year >= polpal_id_since), .groups = "drop")
stopifnot(nrow(split_check) == 6, all(split_check$before), all(split_check$since))

# Where PolPaL links a ParlGov party (or its result in a ParlGov election) to a
# PolPaL ID, that ID must equal the crosswalk's ID for the election year. Both kinds
# of link are tested: the dated link of the ParlGov elections file (same election
# date) and the link of the ParlGov parties file valid in that year. PolPaL does not
# link every party-year, so the check covers only the years it links (printed below).
# ParlGov 292 (Graue Panther) does not cover graue/die_grauen from 2017 on.
parlgov_not_after <- c(graue = 2016, die_grauen = 2016)

link_base <- ids %>%
  filter(!is.na(parlgov_id)) %>%
  inner_join(party_years, by = "party_gerda", relationship = "one-to-many") %>%
  filter(is.na(parlgov_not_after[party_gerda]) |
           election_year <= parlgov_not_after[party_gerda]) %>%
  left_join(election_dates, by = "election_year") %>%
  mutate(id_year = if_else(!is.na(polpal_id_since) & election_year < polpal_id_since,
                           polpal_id_earlier, polpal_id))
stopifnot(!anyNA(link_base$election_date))

from_election <- polpal_parlgov %>%
  filter(file == "parlgov-elections") %>%
  distinct(parlgov_id, election_date, polpal_from_election = polpal_id)
stopifnot(!anyDuplicated(from_election[c("parlgov_id", "election_date")]))

# Party links valid in each year, found separately so that a year without a valid
# party link keeps its dated election link
from_party <- link_base %>%
  distinct(parlgov_id, election_year) %>%
  inner_join(polpal_parlgov %>% filter(file == "parlgov-parties") %>%
               select(parlgov_id, polpal_from_party = polpal_id, link_start, link_end),
             by = "parlgov_id", relationship = "many-to-many") %>%
  filter((is.na(link_start) | election_year >= link_start),
         (is.na(link_end) | election_year < link_end)) %>%
  distinct(parlgov_id, election_year, polpal_from_party)
stopifnot(!anyDuplicated(from_party[c("parlgov_id", "election_year")]))

link_check <- link_base %>%
  left_join(from_election, by = c("parlgov_id", "election_date")) %>%
  left_join(from_party, by = c("parlgov_id", "election_year")) %>%
  mutate(polpal_from_parlgov = coalesce(polpal_from_election, polpal_from_party))
stopifnot(nrow(link_check) == nrow(link_base),
          !anyDuplicated(link_check[c("party_gerda", "election_year")]))

link_disagree <- link_check %>%
  filter((!is.na(polpal_from_election) & polpal_from_election != id_year) |
           (!is.na(polpal_from_party) & polpal_from_party != id_year))
if (nrow(link_disagree)) {
  print(link_disagree)
  stop("PolPaL's ParlGov links disagree with the crosswalk (see above)")
}

# Years checked per column (167 of 195 party-years on 2026-12-04). Columns with no
# checked year: familie and bfb (PolPaL has not linked ParlGov 1235 and 1720) and
# die_tierschutzpartei (2005, 2009; PolPaL links ParlGov 301 only through the 2021
# election). Other unchecked years: the Tierschutzpartei columns except 2021, rep
# 2005-2013, dvu 2009, and 2025 for afd, spd, ssw, grune and gruene (ParlGov 2024
# has no 2025 election, and PolPaL links these ParlGov parties only through their
# election results).
link_cover <- link_check %>%
  group_by(party_gerda, parlgov_id) %>%
  summarise(years = n(), checked = sum(!is.na(polpal_from_parlgov)),
            unchecked_years = paste(election_year[is.na(polpal_from_parlgov)], collapse = " "),
            .groups = "drop")
print(as.data.frame(link_cover))
cat("Party-years with a ParlGov ID checked against PolPaL's links:",
    sum(link_cover$checked), "of", sum(link_cover$years), "\n")
stopifnot(setequal(link_cover$party_gerda[link_cover$checked == 0],
                   c("familie", "bfb", "die_tierschutzpartei")))


# 6. Build ---------------------------------------------------------------------------

parlgov_cols <- c(
  "party_name_ascii", "party_name_short", "party_name_english", "party_name",
  "family_name_short", "family_name", "left_right", "state_market",
  "liberty_authority", "eu_anti_pro", "cmp", "euprofiler", "ees", "castles_mair",
  "huber_inglehart", "ray", "benoit_laver", "chess", "country_id", "party_id"
)

crosswalk <- tibble(party_gerda = parties) %>%
  left_join(ids, by = "party_gerda") %>%
  left_join(parlgov_ger, by = c("parlgov_id" = "party_id"), keep = TRUE) %>%
  select(party_gerda, all_of(parlgov_cols),
         polpal_id, polpal_id_earlier, polpal_id_since, family_id) %>%
  # Doubles like the ParlGov IDs: gerda::party_crosswalk() fills unmatched names
  # with NA_real_, which would turn an integer result into a double only sometimes
  mutate(across(c(polpal_id, polpal_id_earlier, polpal_id_since), as.double))

stopifnot(
  nrow(crosswalk) == length(parties),
  !anyDuplicated(crosswalk$party_gerda),
  identical(crosswalk$party_id[!is.na(crosswalk$party_id)],
            ids$parlgov_id[match(crosswalk$party_gerda[!is.na(crosswalk$party_id)], ids$party_gerda)])
)

glimpse(crosswalk)


# 7. Coverage: share of federal valid votes whose column has an ID -------------------
# Raw file (counts; party columns sum to valid votes)

has_id <- function(col) crosswalk$party_gerda[!is.na(crosswalk[[col]])]
coverage <- raw_votes %>%
  transmute(
    election_year,
    parlgov = rowSums(across(any_of(has_id("party_id")))) / valid_votes,
    polpal = rowSums(across(any_of(has_id("polpal_id")))) / valid_votes
  )
print(coverage %>% mutate(across(-election_year, ~ round(100 * .x, 2))), n = Inf)
cat("Party columns with a ParlGov ID:", length(has_id("party_id")),
    "; with a PolPaL ID:", length(has_id("polpal_id")), "of", nrow(crosswalk), "\n")


# Hand-coded corrections (also in gerda >= 0.8.2) -------------------------------------
# ParlGov 2024 covers neither BSW nor WerteUnion, so their name columns are filled by
# hand (BSW under its official name since 1 October 2026). AfD left_right is 8.8 in
# the ParlGov values gerda 0.8.2 took on 2026-11-06 (8.7 in the 2024 release).

name_fix <- tribble(
  ~party_gerda, ~party_name_ascii, ~party_name_short, ~party_name_english, ~party_name,
  "bsw", "Buendnis Soziale Gerechtigkeit und Wirtschaftliche Vernunft", "BSW",
  "Alliance for Social Justice and Economic Reason",
  "Bündnis Soziale Gerechtigkeit und Wirtschaftliche Vernunft",
  "werteunion", "WerteUnion", "WerteUnion", "Values Union", "WerteUnion"
)
stopifnot(all(name_fix$party_gerda %in% crosswalk$party_gerda),
          all(is.na(crosswalk$party_name[crosswalk$party_gerda %in% name_fix$party_gerda])))
crosswalk <- crosswalk %>%
  rows_update(name_fix, by = "party_gerda") %>%
  mutate(left_right = if_else(party_gerda == "afd", 8.8, left_right))


# Save -------------------------------------------------------------------------------

write_rds(crosswalk, here("data", "crosswalks", "party_crosswalk.rds"), compress = "gz")

### END
