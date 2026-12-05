# Map federal municipality codes to 2021 or 2025 boundaries
#
# federal_harm_map(keys, target) returns, for each (ags, election_year) in
# `keys`, the target municipalities and their population weights, using the
# rules of 02_federal_muni_harm_21.R (target "21") and 03_federal_muni_harm_25.R
# (target "25"):
#   - years before the target year: the BBSR crosswalk of the election year,
#     with the year-1 fallback and the pinned code changes of 02/03, the 1980s
#     codes of code/shared/federal_pre1990.R and the Streitholz row;
#   - the target year: the code itself;
#   - 2025 to 2021 boundaries: the inverted 2021 -> 2023 -> 2025 chain of 02.
#
# Used by 02b_federal_muni_harm_first.R. The rules are copied from 02 and 03,
# so a change there has to be made here too. check_federal_first_votes.R
# harmonises the second-vote file with this map and stops unless it reproduces
# federal_muni_harm_21 and federal_muni_harm_25 exactly.
#
# Needs haschaR (pad_zero_conditional), dplyr, readxl and
# code/shared/federal_pre1990.R.

federal_harm_map <- function(keys, target = c("21", "25")) {
  target <- match.arg(target)
  tcol <- paste0("ags_", target)
  ty <- if (target == "21") 2021 else 2025
  keys <- dplyr::distinct(tibble::tibble(ags = as.character(keys$ags),
                                         election_year = as.numeric(keys$election_year)))
  stopifnot(all(nchar(keys$ags) == 8), !anyNA(keys$election_year))

  # Crosswalk, padded as in 02 / 03
  if (target == "21") {
    cw <- data.table::fread("data/crosswalks/final/ags_crosswalks.csv") |>
      tibble::as_tibble() |>
      dplyr::mutate(ags = pad_zero_conditional(ags, 7),
                    ags_21 = pad_zero_conditional(as.character(ags_21), 7))
  } else {
    cw <- readr::read_rds("data/crosswalks/final/ags_1990_to_2025_crosswalk.rds") |>
      tibble::as_tibble() |>
      dplyr::mutate(ags = pad_zero_conditional(ags, 7))
  }
  cw <- dplyr::bind_rows(cw, gerda_pre1990_crosswalk(cw))
  cw <- cw[, c("ags", "year", tcol, "pop_cw")]

  # Years before the target year ---------------------------------------------
  hist <- keys[keys$election_year < ty, ]
  naive <- dplyr::left_join(hist, cw, by = c("ags", "election_year" = "year"),
                            relationship = "many-to-many")
  not_merged_naive <- naive[is.na(naive[[tcol]]), c("ags", "election_year")] |>
    dplyr::distinct() |>
    dplyr::mutate(id = paste0(ags, "_", election_year))

  hist <- hist |>
    dplyr::mutate(
      id = paste0(ags, "_", election_year),
      ags_cw = dplyr::case_when(
        id == "16063057_1994" ~ "16063094", # Moorgrund
        TRUE ~ ags
      ),
      year_cw = dplyr::case_when(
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
        id %in% not_merged_naive$id[not_merged_naive$election_year == 1990] ~ 1991,
        id == "15085255_2013" ~ 2010,
        id == "14082220_1994" ~ 1993, # Krumbach
        id == "14085170_1994" ~ 1993, # Naunhof
        id == "16063047_1994" ~ 1993, # Kupfersuhl
        id == "16063056_1994" ~ 1993, # Möhra
        id == "16063057_1994" ~ 1994, # Moorgrund
        id == "16069022_1994" ~ 1993, # Heßberg
        id == "16073098_1994" ~ 1993, # Weißen
        id == "12071180_1998" ~ 1996, # Horno
        id %in% not_merged_naive$id[not_merged_naive$election_year > 1990] ~ election_year - 1,
        TRUE ~ election_year
      ),
      ags_cw = dplyr::case_when(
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
        id == "14082220_1994" ~ "14032270", # Krumbach
        id == "14085170_1994" ~ "14031310", # Naunhof
        id == "16063047_1994" ~ "16016410", # Kupfersuhl
        id == "16063056_1994" ~ "16015420", # Möhra
        id == "16069022_1994" ~ "16023360", # Heßberg
        id == "16073098_1994" ~ "16033700", # Weißen
        id == "12071180_1998" ~ "12071180", # Horno
        TRUE ~ ags_cw
      )
    )

  # Streitholz, absent from the crosswalks (Destatis, Namens- und
  # Grenzänderungen 1991)
  streitholz <- tibble::tibble(ags = "16022540", year = 1990, target = "16061049", pop_cw = 1)
  names(streitholz)[3] <- tcol
  cw <- dplyr::bind_rows(cw, streitholz)

  map_hist <- dplyr::left_join(hist, cw, by = c("ags_cw" = "ags", "year_cw" = "year"),
                               relationship = "many-to-many")
  bad <- map_hist[is.na(map_hist[[tcol]]), ]
  if (nrow(bad) > 0) {
    print(as.data.frame(bad))
    stop("federal_harm_map: codes without a crosswalk row")
  }
  map_hist <- map_hist |>
    dplyr::mutate(flag_unsuccessful_naive_merge =
                    as.integer(id %in% not_merged_naive$id | id %in% gerda_pre1990_changed_ids())) |>
    dplyr::select(ags, election_year, id, dplyr::all_of(tcol), pop_cw, flag_unsuccessful_naive_merge)

  # Target year: the code itself -------------------------------------------------
  map_same <- keys[keys$election_year == ty, ] |>
    dplyr::mutate(id = paste0(ags, "_", election_year), target = ags, pop_cw = 1,
                  flag_unsuccessful_naive_merge = 0L)
  names(map_same)[names(map_same) == "target"] <- tcol

  # 2025 on 2021 boundaries: the inverted chain of 02 -------------------------
  map_later <- NULL
  later <- keys[keys$election_year > ty, ]
  if (nrow(later) > 0) {
    stopifnot(target == "21", all(later$election_year == 2025))
    map_later <- later |>
      dplyr::mutate(id = paste0(ags, "_", election_year)) |>
      dplyr::left_join(federal_cw_25_to_21(), by = c("ags" = "ags_25"),
                       relationship = "many-to-many") |>
      dplyr::transmute(ags, election_year, id, ags_21, pop_cw = pop_w_25_21,
                       flag_unsuccessful_naive_merge = 0L)
    if (anyNA(map_later$ags_21)) {
      print(as.data.frame(map_later[is.na(map_later$ags_21), ]))
      stop("federal_harm_map: 2025 codes the 2025 -> 2021 chain cannot place")
    }
  }

  out <- dplyr::bind_rows(map_hist, map_same, map_later)
  out[[tcol]] <- as.character(out[[tcol]])
  stopifnot(all(nchar(out[[tcol]]) == 8))
  out
}

# The 2025 -> 2021 chain of 02_federal_muni_harm_21.R (see the comments there):
# chain the forward maps 2021 -> 2023 -> 2025 and invert them by 2021 population.
federal_cw_25_to_21 <- function() {
  cw_2023_25 <- readr::read_rds("data/crosswalks/final/crosswalk_ags_2023_to_2025.rds")
  cw_21_23 <- readr::read_rds("data/crosswalks/final/crosswalk_ags_2021_to_2023.rds")

  cw_21_to_25 <- cw_21_23 |>
    dplyr::transmute(ags_21 = ags_2021, ags_23 = ags_2023,
                     pop_w_21_23 = w_pop, area_w_21_23 = w_area) |>
    dplyr::left_join(
      cw_2023_25 |>
        dplyr::transmute(ags_23 = ags, ags_25, pop_w_23_25 = pop_cw, area_w_23_25 = area_cw),
      by = "ags_23", relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      ags_25 = dplyr::coalesce(ags_25, ags_23),
      pop_w_21_25 = pop_w_21_23 * dplyr::coalesce(pop_w_23_25, 1),
      area_w_21_25 = area_w_21_23 * dplyr::coalesce(area_w_23_25, 1)
    ) |>
    dplyr::group_by(ags_21, ags_25) |>
    dplyr::summarise(pop_w_21_25 = sum(pop_w_21_25, na.rm = TRUE),
                     area_w_21_25 = sum(area_w_21_25, na.rm = TRUE), .groups = "drop")
  cw_21_to_25 <- dplyr::bind_rows(
    cw_21_to_25,
    cw_2023_25 |>
      dplyr::filter(!ags %in% cw_21_23$ags_2023) |>
      dplyr::transmute(ags_21 = ags, ags_25, pop_w_21_25 = pop_cw, area_w_21_25 = area_cw)
  )
  fwd <- dplyr::summarise(dplyr::group_by(cw_21_to_25, ags_21), s = sum(pop_w_21_25))
  stopifnot(all(abs(fwd$s - 1) <= 0.01))

  pop_21 <- readxl::read_excel(path = "data/crosswalks/raw/31122021_Auszug_GV.xlsx", sheet = 2) |>
    dplyr::select(Land = `...3`, RB = `...4`, Kreis = `...5`, Gemeinde = `...7`,
                  area = `...9`, population = `...10`) |>
    dplyr::mutate(
      Land = pad_zero_conditional(Land, 1),
      Kreis = pad_zero_conditional(Kreis, 1),
      Gemeinde = pad_zero_conditional(Gemeinde, 1, "00"),
      Gemeinde = pad_zero_conditional(Gemeinde, 2, "0"),
      ags_21 = paste0(Land, RB, Kreis, Gemeinde),
      population_21 = as.numeric(population) / 1000,
      area_21 = as.numeric(area)
    ) |>
    dplyr::slice(6:16065) |>
    dplyr::filter(!is.na(Gemeinde)) |>
    dplyr::select(ags_21, population_21, area_21)

  out <- cw_21_to_25 |>
    dplyr::left_join(pop_21, by = "ags_21") |>
    dplyr::mutate(mass_pop = dplyr::coalesce(population_21, 0) * pop_w_21_25,
                  mass_area = dplyr::coalesce(area_21, 0) * area_w_21_25) |>
    dplyr::group_by(ags_25) |>
    dplyr::mutate(
      tot_pop = sum(mass_pop), tot_area = sum(mass_area), n_parts = dplyr::n(),
      pop_w_25_21 = dplyr::case_when(
        tot_pop > 0 ~ mass_pop / tot_pop,
        tot_area > 0 ~ mass_area / tot_area,
        TRUE ~ 1 / n_parts
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(pop_w_25_21 > 0) |>
    dplyr::transmute(ags_25, ags_21 = as.character(ags_21), pop_w_25_21)
  chk <- dplyr::summarise(dplyr::group_by(out, ags_25), s = sum(pop_w_25_21))
  stopifnot(all(abs(chk$s - 1) <= 0.01))
  out
}
