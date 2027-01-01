# GERDA Codebook

German Election Database — variable reference for all published datasets

**Vincent Heddesheimer** — Princeton University

**Hanno Hilbig** — University of California, Davis

**Florian Sichart** — Princeton University

**Andreas Wiedemann** — Princeton University

2027-01-01

# About this codebook

This codebook documents every variable in every dataset published by the
GERDA project. It is generated from `docs/codebook.qmd`; the PDF
(`docs/codebook.pdf`) and the Markdown version (`docs/codebook.md`) are
both rendered from that single source, so they cannot drift apart.

Datasets are downloadable from
[german-elections.com/election-data](https://www.german-elections.com/election-data/).
Known data-quality caveats per election type are collected in the [usage
notes](https://www.german-elections.com/usage-notes/); this document
describes *what each column is*, while the usage notes describe *what to
watch out for*. The full processing pipeline is documented in
`docs/data_pipeline.md`.

Two conventions keep this document readable. Columns that recur across
many datasets — identifiers, turnout components, harmonization weights,
party columns — are defined once in “Shared conventions” and are not
repeated in every table. Dataset sections then list the columns specific
to that file, and state which shared blocks apply.

# Shared conventions

## Identifiers

| Variable                        | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                                                          |
|:--------------------------------|:----------|:-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `ags`                           | character | Municipality identifier (Amtlicher Gemeindeschlüssel), 8-digit character string. Digits 1–2 are the state, 1–5 the county. Leading zeros are significant (Schleswig-Holstein `"01..."`, Hamburg `"02..."`), so the column must always be read as character — reading it as numeric silently breaks joins. In unharmonized files it is the code in force at the time of the election; in harmonized files it is the target-year code. |
| `ags_name`                      | character | Municipality name as carried by the source.                                                                                                                                                                                                                                                                                                                                                                                          |
| `ags_21`, `ags_25`              | character | Municipality identifier mapped to 2021 (or 2025) boundaries.                                                                                                                                                                                                                                                                                                                                                                         |
| `ags_name_21`, `ags_name_25`    | character | Municipality name under the target-year definition.                                                                                                                                                                                                                                                                                                                                                                                  |
| `county`                        | character | County identifier, the first 5 digits of `ags`.                                                                                                                                                                                                                                                                                                                                                                                      |
| `county_code`, `county_code_21` | character | County identifier in county-level files, optionally harmonized to 2021.                                                                                                                                                                                                                                                                                                                                                              |
| `county_name`                   | character | County name.                                                                                                                                                                                                                                                                                                                                                                                                                         |
| `state`                         | character | State identifier, the first 2 digits of `ags` (`"01"` Schleswig-Holstein … `"16"` Thüringen).                                                                                                                                                                                                                                                                                                                                        |
| `state_name`                    | character | State name. English in the federal and European files, German in most others.                                                                                                                                                                                                                                                                                                                                                        |
| `wkr_nr`, `wkr_name`            | character | Constituency (Wahlkreis) number and name.                                                                                                                                                                                                                                                                                                                                                                                            |
| `election_year`                 | numeric   | Year of the election.                                                                                                                                                                                                                                                                                                                                                                                                                |
| `election_date`                 | Date      | Date of the election.                                                                                                                                                                                                                                                                                                                                                                                                                |

## Turnout block

These columns describe participation and vote totals. Source
availability, vote units and harmonization conventions vary by dataset.

| Variable          | Type    | Description                                                                                                                                                                                                             |
|:------------------|:--------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `eligible_voters` | numeric | Number of eligible voters (Wahlberechtigte).                                                                                                                                                                            |
| `number_voters`   | numeric | Number of voters (Wähler), including those casting invalid ballots.                                                                                                                                                     |
| `valid_votes`     | numeric | Number of valid votes (gültige Stimmen), subject to the imputed-weight exception below. In multi-vote systems this counts cast *votes*, not ballots — see “Multi-vote systems” below.                                   |
| `invalid_votes`   | numeric | Number of invalid votes (ungültige Stimmen).                                                                                                                                                                            |
| `turnout`         | numeric | `number_voters / eligible_voters`. Treatment of ratios above 1 varies by pipeline; flags record those cases. State municipality files retain finite ratios up to 1.5 and replace larger or non-finite ratios with `NA`. |

Any of these may be `NA` where the source does not report them; the
dataset sections and the usage notes name the specific state-years
affected.

## Denominators and result versions

Shares are proportions, but the denominator is part of the dataset
contract:

| File family                                               | Share-to-count calculation | Vote unit                                                                                      |
|:----------------------------------------------------------|:---------------------------|:-----------------------------------------------------------------------------------------------|
| Federal county and municipality share files, unharmonized | `share * number_voters`    | Selected second-vote party count; denominator includes voters casting invalid votes            |
| Federal county and municipality share files, harmonized   | `share * valid_votes`      | Second-vote party count; denominator is the sum of party votes, about equal to `valid_votes`   |
| Federal first-vote municipality files                     | `share * valid_votes`      | First-vote (Erststimme) count                                                                  |
| Federal constituency share files                          | `share * valid_votes`      | Votes for the selected `stimme`                                                                |
| State municipality share files                            | `share * valid_votes`      | Party/list votes; Bayern uses Gesamtstimmen, Hamburg/Bremen multi-vote totals where applicable |
| State constituency share files                            | `share * valid_votes`      | Votes for the selected `stimme`                                                                |
| European municipality share files                         | `share * valid_votes`      | Party votes (one vote per voter)                                                               |

**Imputed denominators and rounding.** State harmonization fills missing
`valid_votes` with positive voter counts, then positive eligible counts,
then a unit weight. For example, Bremen 1946 uses voter counts
because the source provides party percentages without valid-vote totals.
Multiplying these shares by `valid_votes` yields weighted proxy counts,
not observed party votes. Harmonized counts are rounded to integers, so
the share round-trip can also introduce small differences. Completeness
metadata counts nonmissing stored values, including these proxies.

For known positive denominators, a share in an unharmonized federal
county or municipality file (second votes) can be converted to a
valid-vote share by `share * number_voters / valid_votes`. This changes
the denominator only; it does not align result versions. Do not apply it
to the harmonized files, whose shares are already based on valid votes;
multiplying those by `number_voters` overstates party votes by about 1%.
Do not add turnout, count columns, flags, covariates or overlapping
derived shares to individual party shares. In the unharmonized federal
county and municipality files, party shares need not sum to 1 because
the denominator includes invalid votes.

**Federal 2021 has two result versions.** In `federal_cty_unharm`,
`sum(spd * number_voters)` gives 11,955,434: the [original certified
result](https://www.bundeswahlleiterin.de/en/dam/jcr/5d304be8-7412-4442-972a-e4dfd9e55ce9/20211020_niederschrift_3bwa.pdf).
In `federal_wkr_unharm`, selecting `zweitstimme` and summing
`spd * valid_votes` gives 11,901,558: the [result incorporating the
February 2024 Berlin repeat
election](https://www.bundeswahlleiterin.de/bundestagswahlen/2021/ergebnisse/bund-99.html).
These are not interchangeable releases. Boundary harmonization does not
synchronize election-result versions; retain the file version when
comparing geographies. This update preserves both reported series.

## Party columns

Party results are stored one column per party, named in snake_case
(`cdu`, `spd`, `gruene`, `linke_pds`, `afd`, `fdp`, `freie_waehler`, …).
Party labels are normalized within pipelines. Aliases can differ across
files (e.g. `freie_wahler` and `fr_waehler`); column names alone do not
establish party identity. Do not merge distinct regional lists or
similarly named voter groups without reviewing the source. For the
federal municipality files, the party crosswalk links each column to
ParlGov and PolPaL party IDs (see “Party crosswalk”).

Values are **vote shares as proportions (0–1)**, not percentages. The
denominator differs by pipeline and is stated in each dataset section —
most use `valid_votes`; the unharmonized federal municipality- and
county-level files (second votes) use `number_voters`.

Recurring aggregate columns:

| Variable           | Type    | Description                                                                                                                                                                                                                                             |
|:-------------------|:--------|:--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `other`            | numeric | Combined share of all parties not carried as their own column. Typically computed as a residual, floored at zero.                                                                                                                                       |
| `cdu_csu`          | numeric | Derived CDU plus CSU share where both are recorded, otherwise the available component. Exclude it when summing individual party columns. The official MV 1990 source lists CSU and DSU separately; DSU is not part of this aggregate.                   |
| `far_right`        | numeric | Combined share of parties classified as far right.                                                                                                                                                                                                      |
| `far_left`         | numeric | Combined share of parties classified as far left, **excluding** Die Linke/PDS.                                                                                                                                                                          |
| `far_left_w_linke` | numeric | As `far_left`, but including Die Linke/PDS.                                                                                                                                                                                                             |
| `total_vote_share` | numeric | Pipeline-specific party-share diagnostic. In state harmonized files it excludes `other` and derived aggregates, so a residual can leave it below 1.                                                                                                     |
| `waehlergruppen`   | numeric | Combined share of local voter groups (municipal and county elections).                                                                                                                                                                                  |
| `gemeinsame_wv`    | numeric | Combined share of joint lists (gemeinsame Wahlvorschläge) put forward by two or more parties or voter groups, where the source reports them as one sum: Bayern 1984–2026 and Baden-Württemberg 1994. In Bayern this is mostly Freie Wähler (see below). |
| `einzelbewerber`   | numeric | Combined share of independent candidates (municipal and county elections).                                                                                                                                                                              |

**Zero versus missing.** How a zero is treated is *not* uniform across
GERDA, because the sources differ. Each dataset section states its rule.
The two patterns are:

- *Zero preserved.* A `0` means the source reported no votes for that
  party. It does not distinguish “stood and won nothing” from “was not
  on the ballot”.
- *Zero recoded to `NA`.* Municipal elections recode `0` to `NA` and
  record the fact in a `replaced_0_with_na_*` flag; state elections
  recode a party that polled zero across a whole state-year (in the
  harmonized files; within a state-year `state_unharm` keeps each
  source’s notation, see the state section). See the municipal section
  for the full reasoning, which applies in spirit to both.

In all datasets, `NA` means “no result recorded for this party here” and
should **not** be replaced with 0 before averaging: doing so treats a
party that was never on the ballot as one that was rejected by voters,
biasing means and trends downward.

## Harmonization block

Harmonized datasets map results onto a fixed set of administrative
boundaries (2021, 2023, or 2025) so results are comparable over time,
using population-weighted crosswalks from `data/crosswalks/`.
Municipalities that merged are combined; municipalities that split have
their votes distributed across successors by population weight.

| Variable                        | Type    | Description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     |
|:--------------------------------|:--------|:----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `pop_cw`                        | numeric | Population-based crosswalk weight: the share of the source municipality assigned to this target municipality. Sums to 1 within each source `(ags, year)`.                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `area_cw`                       | numeric | Area-based crosswalk weight, defined analogously.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `emp_cw`                        | numeric | Employment-based crosswalk weight.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| `weights`                       | numeric | The weight actually applied to this row during aggregation.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     |
| `n_predecessors`                | integer | Number of source municipalities merged into this target boundary.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `flag_unsuccessful_naive_merge` | int/num | 1 where the direct crosswalk merge failed and the row was resolved by a fallback (previous-year code, identity mapping, or a manual correction). In harmonized files it is 1 when any source row that feeds the unit was matched this way. Not an error marker — a record of how the row was matched.                                                                                                                                                                                                                                                                                                           |
| `flag_aggregated`               | integer | 1 where the row is the result of merging several predecessor municipalities.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `flag_partial_coverage`         | integer | County-council harmonized output (`_muni` and `_cty`). 1 where the source covers less than 99 % of the 2021 unit’s population, so the row’s **counts** describe only part of it — turnout and vote shares remain valid for the part that voted. `NA` means not assessed. Set on the six 2021 Saxon counties overlapping the four 1994 Kreise whose Kreistagswahl the Sächsisches Verfassungsgericht annulled, and on 25 municipality-years: 23 in Rheinland-Pfalz, whose source is already reported on 2025 boundaries, plus Leipzig 1999 and one Sachsen-Anhalt 2004 row that genuinely cover only a fragment. |
| `area`, `population`            | numeric | Area (km²) and population (in thousands) of the municipality, from official Gemeindeverzeichnis registers, carried through the crosswalk. Elections later than the file’s last covariate year take that year’s values (`flag_covars_carried_forward`). Population changes base at the Zensus 2022; see the covariates section. |

**`flag_unsuccessful_naive_merge` after 2020.** `ags_crosswalks` ends
in 2020, so the state and county-council files match recent elections
through a fallback year, and almost all of their rows carry 1: every row
of 2021–2024 in `state_harm_21` (2023–2024 in `state_harm_23`), nearly
every row of 2026 in all three state files, every row from 2021 in
`county_elec_harm_21_muni`, and part of `county_elec_harm_21_cty`. For
these elections the flag does not single out individual rows.

The method used to harmonize votes differs by pipeline and is
deliberate: federal, state, county and European results convert shares
to counts, sum the counts with weights, then recompute shares; municipal
elections sum the voter counts with weights and pool the party shares
over the predecessors’ voters (`number_voters` times `pop_cw`), because
under cumulative voting `valid_votes` is not comparable across
municipalities (see “Party shares of merged municipalities” in the
municipal section). Percentage columns are never summed directly across
municipalities.

## Multi-vote systems

Several German elections give each voter more than one vote, which
changes what `valid_votes` counts:

- **Municipal and county councils** in most states allow Kumulieren and
  Panaschieren: each voter has as many votes as there are council seats,
  and may cumulate them on one candidate or split them across lists.
  `valid_votes` therefore counts cast individual votes, and
  `valid_votes / number_voters` reflects council size and cumulation
  behaviour, not a ballot count. Party shares remain proportions of cast
  votes and sum to 1 within a municipality; they are comparable across
  municipalities within a state, but not across states with different
  rules (up-to-3 cumulation in Baden-Württemberg versus up-to-5 in
  Hessen and Rheinland-Pfalz). Nordrhein-Westfalen is the main
  exception, with a single list vote. Two further exceptions publish
  *gewichtete* Stimmen instead, so their `valid_votes` counts valid
  ballots and `valid_votes / number_voters` is a genuine validity rate:
  Rheinland-Pfalz in all years (both the municipal and the county file)
  and Bayern in 2026.
- **Hamburg and Bremen since 2011** use a 5-vote personalized list
  system, so `valid_votes ~ 5 x number_voters` in state elections.
- **Bayern** state elections count Gesamtstimmen (Erst- plus
  Zweitstimmen), as both ballots count towards seat allocation.

## Flag columns

Flags record conditions detected by the pipeline. Some accompany
cleanup, such as setting unusable participation values to `NA` or
capping turnout; consult the dataset-specific definition. Values are 1/0
or `TRUE`/`FALSE`.

| Variable                                           | Description                                                                                                                                                                                                                  |
|:---------------------------------------------------|:-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `flag_naive_turnout_above_1`                       | The finite `number_voters / eligible_voters` exceeded 1 before cleanup; this can reflect allocation effects or source problems.                                                                                              |
| `flag_harm_turnout_above_1`                        | As above, arising after harmonization.                                                                                                                                                                                       |
| `flag_turnout_above_1`                             | European-elections equivalent; turnout was capped at 1.                                                                                                                                                                      |
| `flag_no_valid_votes`                              | The row reports no valid votes.                                                                                                                                                                                              |
| `flag_briefwahl_only`                              | Legacy diagnostic for zero electorate with positive votes before cleanup. In the state pipeline this also captures missing/corrupt fields; it does not establish postal-district status. Consult the dataset-specific notes. |
| `flag_briefwahl_agg`                               | A county-level mail-in aggregate row (`ags` ending `999`, `eligible_voters == 0`), present only in 1994 and 1998. Filter these out for balanced panels.                                                                      |
| `flag_total_votes_incongruent`                     | The summed party votes do not match `valid_votes`.                                                                                                                                                                           |
| `flag_other_party_residual`                        | In state harmonized files, the sum of individual party shares excluding `other` differs from 1 by more than 0.001.                                                                                                           |
| `flag_unsuccessful_naive_merge`, `flag_aggregated` | See the harmonization block above.                                                                                                                                                                                           |
| `flag_covars_carried_forward` | In harmonized federal, state, municipal and county files, 1 where the election is later than the file’s last covariate year, so area and population describe that year. See the covariates section. |

# Federal elections

Bundestag results. Municipality level 1980–2025, county level 1953–2025,
constituency level 1949–2025; first votes per municipality 1980–2025
(without 1987). Vote shares in the unharmonized municipality- and
county-level files are proportions of **`number_voters`**, following the
original GERDA convention. The harmonized files divide by the sum of
party votes, which is about equal to `valid_votes`; the Wahlkreis files
and the first-vote municipality files use `valid_votes`.

## Municipality level

**Files:** `federal_muni_raw`, `federal_muni_unharm`,
`federal_muni_harm_21`, `federal_muni_harm_25`, and
`federal_muni_unharm_proportional`, `federal_muni_harm_21_proportional`
and `federal_muni_harm_25_proportional` (an older rule for shared
mail-in votes, below) in
`data/federal_elections/municipality_level/final/`.

`federal_muni_raw` (160,313 x 145) is the ingested source data before
standardization. `federal_muni_unharm` (152,018 x 144) is standardized
on each year’s own boundaries. `federal_muni_harm_21` (133,003 x 152)
and `federal_muni_harm_25` (132,631 x 151) are harmonized to 2021 and
2025 boundaries and start in 1980; until 1987 they cover West Germany only.

**1980–1987 (harmonized files).** BBSR’s crosswalks start in 1990, so the
three West German elections of the 1980s use the 1990 crosswalk rows of their
codes (GitHub issue #13). The few codes that changed before 1990 are pinned,
with sources, in
`data/federal_elections/municipality_level/metadata/pre1990_code_changes.csv`.
Schwienhusen (1980) and Ebenhausen (1980, 1983) are counted with the Gemeinden
that absorbed them. Eight Gemeinden were divided before 1990: seven lost
territory to a re-established Gemeinde (Bous and Ensdorf, for example, left
Schwalbach in 1982), and Wieslautern was dissolved in 1989. Their results are
split among the successors by 1990 population, so in the years before the split
the successors show the same party proportions, up to rounding. The units that take in a pinned
change have `flag_unsuccessful_naive_merge` = 1. Two Kreis rows that list eligible
voters but no voters (1980, 1983) are left out. Area and population are `NA`
before 1990. Amt Neuhaus, East German until 1990, has no row before 1990.

**Low turnout in Böllen and Neuenweg, 1980.** Böllen (08336010) and
Neuenweg (08336060), both in Landkreis Lörrach, had a turnout of 31 %
(24 of 78 eligible voters) and 22 % (63 of 287) at the 1980
Bundestagswahl, against 73 % and 64 % at the Landtagswahl of March 1980
and 73 % or more in 1983 and 1987. These are the source’s figures, and
the Statistisches Landesamt Baden-Württemberg prints the same counts
(*Statistik von Baden-Württemberg*, Band 290, Heft 2, pp. 244 and 248).
The cause is not documented. Neuenweg is now part of Kleines Wiesental,
whose harmonized 1980 turnout (69.8 %) it lowers.

Shared blocks apply: identifiers, turnout, party columns (111–125 party
columns depending on file), harmonization, flags.

**`frauen` and `die_frauen`.** `frauen` is the FRAUENPARTEI (1987,
1990); `die_frauen` is the Feministische Partei DIE FRAUEN, founded in
1995 (second votes 1998, 2002, 2005 and 2013). Until December 2026 the
second-vote municipality- and county-level files put both parties into
`frauen`. The 2002 municipality source labels DIE FRAUEN "FRAUEN". The
1987 county source does not list the FRAUENPARTEI separately.

**Mail-in vote bookkeeping.** Municipalities in shared Briefwahl
districts do not report mail-in votes separately, so the pipeline
allocates them to the member municipalities (see “Mail-in allocation”
below). These columns record the inputs and the result of that
allocation.

| Variable                                                            | Type      | Description                                                                                                            |
|:--------------------------------------------------------------------|:----------|:-----------------------------------------------------------------------------------------------------------------------|
| `voters_wo_blockingnotice`                                          | numeric   | Eligible voters without Sperrvermerk (source field A1).                                                                |
| `voters_blockingnotice`                                             | numeric   | Eligible voters with Sperrvermerk (A2) — those issued a polling card.                                                  |
| `voters_par25_2`                                                    | numeric   | Voters registered under § 25(2) BWO (A3).                                                                              |
| `voters_w_ballot`                                                   | numeric   | Voters with a Wahlschein, i.e. mail-in and out-of-district voters (B1).                                                |
| `unique_mailin`                                                     | numeric   | 1 where the municipality has its own mail-in district, 0 where it shares one with other municipalities. `NA` for a Gemeinde the source counts inside a neighbour. |
| `unique_multi_mailin`                                               | numeric   | 1 where the municipality has several mail-in districts of its own.                                                     |
| `flag_no_mailin_district` | integer | 1 for a municipality whose postal votes the source counts in another municipality's mail-in district that cannot be identified (see below), so its counts and turnout come from polling stations only. `NA` for a Gemeinde the source counts inside a neighbour. In the harmonized files 1 if any predecessor is. |
| `voters_weight`                                                     | numeric   | The municipality’s share of its county’s eligible voters, used to allocate shared mail-in votes.                       |
| `blocked_weight`                                                    | numeric   | The municipality’s share of its county’s Sperrvermerk voters, the weight actually applied to mail-in ballots.          |
| `eligible_voters_orig`, `number_voters_orig`, `blocked_voters_orig` | numeric   | The source values before mail-in allocation. Compare against the allocated columns to see what the allocation changed. `eligible_voters` equals `eligible_voters_orig`, since mail-in districts have no electorate; until December 2026 every mail-in voter was counted a second time in `eligible_voters` (0.6--2.3% too high, 11.6% in 1980), which did not affect `turnout`. |
| `turnout_wo_mailin`                                                 | numeric   | `number_voters_orig / eligible_voters_orig` — turnout computed from pre-allocation figures.                            |
| `bwbez`                                                             | character | Briefwahlbezirk identifier (in `federal_muni_raw`).                                                                    |

**Invalid votes and voters in joint mail-in districts.** Each member
municipality receives a share of its joint district's invalid votes by largest
remainder, so the district's invalid votes are kept exactly. The valid votes it
receives are its allocated party votes, and the voters it receives are the sum
of the two. In `federal_muni_unharm`, every row has `number_voters` =
`valid_votes` + `invalid_votes`, except the 2021/2025 donors, whose counts are
missing by design, and three rows where the source itself differs: Schiffweiler
and St. Wendel 1980, and Marpingen 1983 (all in Wahlkreis 247 St. Wendel).
In that file, eligible voters and invalid votes equal the source in every
state and year. Valid votes and voters differ from the source only by the rounding of the members' mail-in votes,
nationally by -16 to +314 votes a year. Releases before December 2026 rounded
invalid votes, valid votes and voters separately for each member. A district's
invalid votes, spread over many small members, mostly rounded to zero. This
rounding alone cost 119--810 invalid votes a year in 1983--2025, and 670--1,900
rows a year had `number_voters` unequal to `valid_votes` + `invalid_votes`.

**Vote-total diagnostics** (harmonized files):

| Variable                       | Type    | Description                                                                                                                             |
|:-------------------------------|:--------|:----------------------------------------------------------------------------------------------------------------------------------------|
| `total_votes`                  | numeric | Row sum of all party vote counts.                                                                                                       |
| `total_votes_incogruence`      | numeric | `total_votes - valid_votes`. Note the misspelling of “incongruence” in the column name; it is retained to avoid breaking existing code. |
| `perc_total_votes_incogruence` | numeric | The same discrepancy as a share of `valid_votes`.                                                                                       |
| `flag_total_votes_incongruent` | integer | 1 where the discrepancy is non-zero.                                                                                                    |

**Mail-in allocation: raked default and `_proportional` files.** A
member of a shared mail-in district (`unique_mailin == 0`) receives a
share of the district’s mail-in votes in proportion to its polling-card
holders. Since December 2026 the default files split those votes across
parties by iterative proportional fitting (raking): each member’s party
votes add up to its mail-in votes, and each party’s votes add up to the
district’s mail-in votes for that party. Starting values are the
member’s in-person party shares, shrunk toward the district’s in-person
shares with a weight of 300 votes. Votes are rounded so that both totals
hold up to a few votes per district. The `_proportional` files
(`federal_muni_unharm_proportional`,
`federal_muni_harm_21_proportional` and
`federal_muni_harm_25_proportional`) keep the rule of earlier releases,
which the GERDA data paper describes: every member gets the district’s
mail-in party shares, which pulls small municipalities’ vote shares
toward the district average. Both versions have the same rows and
columns and differ only in the members’ party votes and shares; eligible
voters, voters, valid and invalid votes and turnout are identical. The
`_proportional` files apply the older rule to this release’s corrected
data, so they do not reproduce the files of earlier releases. The
`_raked` files added on 1 December 2026 are now the default files. For
this release only, `federal_muni_unharm_raked`,
`federal_muni_harm_21_raked` and `federal_muni_harm_25_raked` remain as
identical copies of the default files, so that code using those names
keeps working; the next release removes them.

In a validation on municipalities with their own mail-in district,
grouped into pseudo-districts, the raked rule lowers the mean absolute
error of municipal vote shares by about 15–25% and removes most of the
pull toward the district average (GitHub issue #10). Compared with the
`_proportional` files, party shares of members change by 0.15–0.28
percentage points on average in 1983–2017 and by 0.42 (2021) and 0.34
(2025); 15–18% of municipalities change by more than 1 point in 2021 and
2025. `flag_total_votes_incongruent` is set for under 0.5% of rows in
both versions (29–38% in the default files before December 2026).
Per-year results are in
`data/federal_elections/municipality_level/additional/federal_mailin_raking_comparison.csv`
(`code/checks/checks_federal_mailin_raking.R`). The `_proportional` files
are built by running the three federal municipality scripts with the
environment variable `GERDA_MAILIN_METHOD=proportional`.

**Joint mail-in districts outside the county, 1994--2002.** Releases before
December 2026 dropped the votes of joint mail-in districts that the source books
where the county join cannot find their members (GitHub issue #12): valid votes
were 3--8% too low in Brandenburg and Mecklenburg-Vorpommern and 1--4% too low in
Sachsen, Sachsen-Anhalt and Thüringen in some of these years. In 1994 and 1998,
Brandenburg, Mecklenburg-Vorpommern, Sachsen (1994), Sachsen-Anhalt (1994) and
one Baden-Württemberg district book them on the state, one or more per
Wahlkreis. They are now pooled per Wahlkreis and allocated to the Wahlkreis's
municipalities that have no mail-in district of their own and whose county has
no joint mail-in district in that Wahlkreis. Three 1994 corrections follow from
comparing each pool's mail-in voters with its members' polling-card holders: the
boards of Wahlkreis 295 booked on county 15352 belong to 15260, counties 15363
and 15370 are pooled, and in Wahlkreis 312 counties 14083 and 14089 get nothing
because most of their postal votes are counted in other municipalities'
districts. In 2002, 186 joint boards serving several
Verbandsgemeinden carry a VG code ending in 99 whose first two digits match
their members' VG codes; they are now allocated to those members. State totals
of valid votes and of the main parties now match the ballot-district files to
within 0.05%, except for REP in two states in 2002 (0.08--0.17%, 2 to 5 votes;
`code/checks/checks_mailin_issue12.R`). From December 2026 both versions round each member's
party votes so that the pool's party totals are kept to within a few votes, in all years. Rounding each
party on its own had cost small parties up to 6.6% of a state's votes (NPD,
2021). State totals of seven main parties now match the raw files to within 0.35%
in the default files (0.22% in the `_proportional` files), for parties with more than 2,000 votes in the state. For the affected municipalities `blocked_weight` and the other weights
are shares of the Wahlkreis pool in 1994 and 1998 and of the VG board in 2002.

**Postal votes counted in another municipality's mail-in district, 1980--1998.**
Some municipalities have neither a mail-in district of their own nor a joint
one: the source counts their postal votes in a neighbour's own mail-in district
and does not say whose. Where the source puts such a municipality and one with
its own mail-in district in the same Verwaltungsgemeinschaft or
Verwaltungsverband (VG code: Bayern 1987 and 1998, Baden-Württemberg
1987--1994, Sachsen 1998), the VG's mail-in districts are now treated as a joint
district of all its members, provided its mail-in voters are 0.8--1.1 times its
members' polling-card holders (A2 + A3; about 0.96 in a municipality with a
mail-in district of its own). This links 587 municipalities in 1987, 14 in 1990,
18 in 1994 and 519 in 1998, all with `unique_mailin` = 0 and weights that are
shares of the VG. Their turnout moves toward their county's: in Bayern 1998, 88
of them were more than 10 points from the county median before and 1 is now.
The remaining municipalities carry `flag_no_mailin_district` = 1 (57 in 1980,
450 in 1983, 29 in 1987, 791 in 1990, 863 in 1994, 388 in 1998, at most 3 a
year from 2002; about 1% of voters in 1990--1998): their counts and turnout
come from polling stations only, and some neighbour's counts include their
postal votes. Before December 2026 the VG members were left this way too, with
no flag.

**Gemeinden counted inside a neighbour (2021, 2025).** In these two
elections the ballot-district statistics count some small Gemeinden
inside a neighbour: the source lists the donor as “X (in Y enthalten)”
or names it only in the receiver’s “(einschl. X, …)”, and in 2021 all
Gemeinden of Verbandsgemeinde Altenahr were counted in Altenahr
(“zusammengelegt wegen Flutkatastrophe”). These donors (327 in 2021, 124
in 2025) are rows with `NA` counts and shares; they and their receivers
carry `flag_pooled = 1` (1 in the harmonized files if any predecessor is
pooled). Before September 2026 some donors were published as a result of
zero and the others were missing, so 87 Gemeinden of
`federal_muni_harm_25` had no 2021 row.

| Variable      | Type    | Description                                                                                                                                                    |
|:--------------|:--------|:---------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `flag_pooled` | integer | 1 for a Gemeinde the source counts inside a neighbour (`NA` counts and shares) and for the neighbour whose counts include it; 0 otherwise. 2021 and 2025 only. |

`federal_muni_raw` additionally carries `gruene_comb` and
`linke_pds_comb`, which combine the separately reported predecessor
labels (`b90/gr` with `grüne`, and the PDS lineage) into single series.

## Municipality level, first votes

**Files:** `federal_muni_unharm_first` (144,047 x 142),
`federal_muni_harm_21_first` (125,428 x 143) and
`federal_muni_harm_25_first` (125,112 x 143), and
`federal_muni_unharm_first_proportional`,
`federal_muni_harm_21_first_proportional` and
`federal_muni_harm_25_first_proportional` (an older rule for shared
mail-in votes, below; same rows and columns) in
`data/federal_elections/municipality_level/final/` (GitHub issue #11).

First votes (Erststimmen) for the constituency candidates in 1980, 1983
and 1990–2025, from the Bundeswahlleiterin's first-vote files:
municipality files up to 1998, ballot-district files from 2002. There is
no first-vote file for 1987. `01b_federal_muni_unharm_first.R` builds
the unharmonized file and `02b_federal_muni_harm_first.R` the harmonized
ones.

**One row per municipality and constituency.** A row holds the first
votes cast in one municipality for one constituency (`wkr_nr`). A
municipality that lies in several constituencies (Berlin, Hamburg and
other large cities, and in 1994 and 1998 also some small municipalities;
17–57 a year) has one row per constituency and `flag_wkr_split` = 1.
Each party column of a row except `other` therefore belongs to one
candidate: `election_year`, `wkr_nr` and the party column identify that
candidate, so the files can be joined to candidate data on these keys.
Where two labels of the source share a column (GRÜNE and Bündnis
90/Grüne in 1990, Die Grauen and Graue Panther in 2021), they never
stand in the same constituency. A party is `NA` in every row of a
constituency where it had no candidate. `other` holds the votes of
Wählergruppen and independent candidates ("Übrige" in the source), so it
can pool several candidates, and party names follow the constituency
file `federal_wkr_unharm`. The 1980–1990 files report CDU and CSU in one
column, which fills `cdu` outside Bayern and `csu` in Bayern.

**Shares of valid votes.** Party shares, `cdu_csu`, `far_right`,
`far_left` and `far_left_w_linke` are proportions of `valid_votes`, as
in the constituency file. The unharmonized second-vote files divide by
`number_voters`, the harmonized ones by the sum of party votes.
`number_voters` is `valid_votes` + `invalid_votes`. The columns are
those of the shared blocks (identifiers, counts, turnout, party columns)
plus `wkr_nr` and the flags below; the mail-in bookkeeping columns of
the second-vote files are not included.

**Joint mail-in districts.** Their votes are allocated as in the
second-vote files: to the member municipalities in proportion to their
polling-card holders (A2 + A3; A2 in 1983), within the same pools (the
county; Wahlkreis pools in 1994 and 1998, Verwaltungsgemeinschaften in
1990 and 1994, VG boards in 2002, Briefwahlbezirke from 2005) and with
the same rounding, and their party votes are raked as in the default
second-vote files, starting from the member’s in-person first votes. A
joint mail-in district counts the ballots of one
constituency, so its first votes go only to members in that
constituency, and each row of a split municipality takes the Wahlkreis
pool of its own constituency. Every joint district has a member in its
constituency. A row of a member whose pool has no joint district in its
constituency carries `flag_no_mailin_district` = 1, so a split
municipality can be flagged in one constituency only: 467 rows in 1983,
812 in 1990, 732 in 1994, 687 in 1998 and at most 3 a year from 2002
(second votes: 450, 791, 863 and 388 municipalities). Part of the
difference comes from this rule. In Thüringen 1994, for example,
Wahlkreise 300, 301, 303 and 306 have no joint mail-in district, and
their municipalities without one of their own are flagged here (293 in
Thüringen, against 77 in the second-vote file, whose county pools give
them a share of districts in other constituencies).

**Where the postal votes are, 1983–1998.** The first-vote files of
1983–1994 give a municipality's postal votes a row of their own, add
them to its ballot-box row, or leave them in a joint district, and do
not say which. The second-vote ballot-district file counts the same
voters by district type, so each municipality's first-vote voters are
compared with its second-vote voters in all districts and outside its
mail-in districts. A municipality whose first-vote row holds more voters
than its ballot boxes already contains its postal votes and gets no
share of a joint district: 1,680 municipalities in 1990 and 3,133 in
1994 (Hessen, most of Baden-Württemberg and part of Niedersachsen in
both years, Saarland in 1990, Bayern in 1994). In Niedersachsen 1990 and
Bayern 1994 the first-vote file has already spread some joint or VG
mail-in districts over their members (744 and 585 municipalities), so
first- and second-vote voters differ there by design. The 1998 file has
no district types and is compared in total; where one member of a
Verwaltungsgemeinschaft holds the postal votes of the others, they stay
with it and the others are flagged. The 1994 file has no polling-card
counts for Niedersachsen; they are taken from the second-vote
ballot-district file.

**Agreement with other files.** Electorates equal those of the
second-vote files municipality by municipality, except in 1990. That
year the first-vote file counts three East German villages inside a
neighbour (`flag_pooled` = 1 for both), gives Waldorf and
Theisbergstegen (Rheinland-Pfalz) rows of their own that the second-vote
file counts in a neighbour, and splits the electorate of two pairs of
municipalities differently; each pair adds up. In 1983–1994 voters per
municipality differ from the second-vote files by at most 2.6 on average
in each state, apart from Bayern and Thüringen in 1994 (see above).
Turnout above 1 (`flag_naive_turnout_above_1`) is about as frequent as
in the second-vote files. It is new only for Grosselfingen 1983, which
is almost the only member of its county's joint mail-in district in its
constituency, and for six 1998 municipalities that hold the postal votes
of their Verwaltungsgemeinschaft. Constituency totals match the official
constituency results of 2002–2025 within 25 votes per party, and county
totals match the county files of 1990–1998. For 1980 and 1983 the
official constituency results are the check: all 248 constituencies
match exactly in 1980; in 1983 eligible voters and invalid votes match
exactly and parties within 10 votes per constituency (35 nationally). In
every year eligible voters and invalid votes equal the raw files
exactly; valid and party votes differ from them nationally by the
rounding of the mail-in allocation, by at most 278 valid votes (1990)
and 0.24% of a party's votes (Zentrum 1998, 5 of 2,076). Berlin 2021 is
the original count of September 2021; the constituency file holds the
result after the repeat election of February 2024.

**Gemeinden counted inside a neighbour.** As in the second-vote files,
the donors of 2021 and 2025 are rows with `NA` counts and shares, and
donors and receivers carry `flag_pooled` = 1. The three 1990 villages
above are treated the same way.

**Harmonized files.** `federal_muni_harm_21_first` and
`federal_muni_harm_25_first` use the population weights of
`federal_muni_harm_21` and `federal_muni_harm_25`. They move
municipalities, not constituencies: a row is a 2021 (2025) municipality,
election and constituency and adds up the parts of the municipality that
voted in that constituency. (`election_year`, `wkr_nr`, party) still
identifies one candidate, and constituency totals are unchanged up to
rounding. Counts are weighted sums, rounded; shares are weighted party
votes over weighted valid votes. A target municipality whose parts voted
in two constituencies has two rows (`flag_wkr_split`; 551
municipality-years in the 2021 version, 600 in the 2025 version). The
state and county columns follow the target municipality, so in 1990
eleven rows lie in another Land than their constituency (Amt Neuhaus,
for example). `flag_no_mailin_district`, `flag_pooled` and
`flag_unsuccessful_naive_merge` (set as in the second-vote files) are 1
if the flag is 1 for any part with a positive weight;
`flag_naive_turnout_above_1` and `flag_wkr_split` are computed anew on
the harmonized rows. The `_proportional` first-vote files give every
member of a shared mail-in district the party shares of the district's
part in its constituency, as the `_proportional` second-vote files do;
eligible voters, voters, valid and invalid votes are the same in both
versions. They are built by running `01b` and `02b` with
`GERDA_MAILIN_METHOD=proportional`.

| Variable | Type | Description |
| :------------------------------ | :-------- | :---------------------------------------------------- |
| `wkr_nr` | character | Constituency (Wahlkreis) number, three digits, on that election's constituency map. |
| `flag_wkr_split` | integer | 1 where the municipality has rows in more than one constituency in that election. |

## County level

**Files:** `federal_cty_unharm` (8,878 x 126), `federal_cty_harm` (4,000
x 129) in `data/federal_elections/county_level/final/`.

Shared blocks apply, with 111 party columns. County-level data reaches
back to 1953, further than the municipality files.

| Variable             | Type      | Description                                                                                                                       |
|:---------------------|:----------|:----------------------------------------------------------------------------------------------------------------------------------|
| `ags`                | character | In `federal_cty_unharm`, the 5-digit county code (the column name is retained for continuity).                                    |
| `county_code`        | character | County identifier in the harmonized file.                                                                                         |
| `year`               | numeric   | Election year in `federal_cty_unharm`, alongside `election_date`.                                                                 |
| `total_votes`        | numeric   | Row sum of party vote counts (harmonized file).                                                                                   |
| `flag_briefwahl_agg` | integer   | 1 for the state-level mail-in rows of 1994 and 1998 (`ags` 12999, 13999, 14999, 15999; no eligible voters), which the Kreis files do not assign to a county. Filter for balanced panels. `federal_cty_harm` distributes them over the counties (below). |
| `area`, `population` | numeric | County area (km²) and inhabitants (harmonized file). 2025 takes 31.12.2024, from `cty_area_pop_emp`, with `flag_covars_carried_forward` = 1. |

**State-level postal votes in `federal_cty_harm`, 1994 and 1998.** Until
December 2026 the harmonized county file dropped the rows with
`flag_briefwahl_agg` = 1, so valid votes were too low by 5.9% (1994) and 8.3%
(1998) in Brandenburg, 6.9% and 7.2% in Mecklenburg-Vorpommern, 2.4% in Sachsen
and 1.2% in Sachsen-Anhalt (1994), and county turnout there by up to 10 points.
These votes now go to the counties as in the municipality files: each Wahlkreis
pool of state-level mail-in districts goes to the counties of its member
municipalities by polling-card holders, party by party. State totals match
`federal_cty_unharm`.

## Constituency (Wahlkreis) level

**Files:** `federal_wkr_unharm` (11,340 x 177),
`federal_wkr_unharm_long` (244,768 x 15), `federal_wkr_2021_on_2025`
(598 x 56), `wkr_2021_to_2025_crosswalk` (299 x 11) in
`data/federal_elections/wahlkreis_level/final/`.

Vote shares are proportions of `valid_votes`; the unharmonized
second-vote files for municipalities and counties divide by
`number_voters`. Results are split by ballot.

**Coverage.** All 21 elections, 1949–2025, each on its own
constituencies: 242 in 1949 and 1953, 247 in 1957 and 1961, 248 in
1965–1987, 328 in 1990–1998 and 299 since 2002. Before 1990 there are no
Berlin constituencies, because West Berlin’s members of the Bundestag
were chosen by its Abgeordnetenhaus; the Saarland is included from 1957.
Constituencies were renumbered in 1965, 1976, 1980 and 2002 and in part
in 1987, 1990, 1994 and 1998, so a `wkr_nr` names different areas in
different elections, and boundaries changed even where numbers did not.
Only 2021 and 2025 are linked (`wkr_2021_to_2025_crosswalk`). `wkr_name`
is as published: in capitals with AE/OE/UE in 1976–1987.

| Variable                     | Type      | Description                                                                                                                                                                                                                                                                                                      |
|:-----------------------------|:----------|:-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `stimme`                     | character | Which ballot the row describes: `"erststimme"` (candidate vote) or `"zweitstimme"` (party-list vote). Every constituency-year appears twice, once per ballot, except in 1949, when each voter had one vote: one row with `"einzelstimme"`.                                                                       |
| `elected_party`              | character | Party whose candidate won the constituency (most first votes; 1949: most votes), the same on both rows of a constituency. `"independent"` for the three independents elected in 1949. Up to 2021 the winner won the direct mandate (Direktmandat); in 2025, 23 winners got no seat under the 2023 electoral law. |
| `other`                      | numeric   | Combined share of the votes without a party column: Wählergruppen, independent candidates and whatever else the source pools (“Übrige”; “Parteilose” in 1949, “Einzelbewerber” in 1994).                                                                                                                         |
| `flag_no_valid_votes`        | integer   | 1 where the row reports no valid votes.                                                                                                                                                                                                                                                                          |
| `flag_naive_turnout_above_1` | integer   | 1 where uncapped turnout exceeded 1.                                                                                                                                                                                                                                                                             |

`federal_wkr_unharm_long` holds the same results in long format — one
row per constituency, ballot and party — which is usually easier to work
with than 160 party columns:

| Variable     | Type      | Description                |
|:-------------|:----------|:---------------------------|
| `party`      | character | Normalized party name.     |
| `votes`      | numeric   | Votes cast for that party. |
| `vote_share` | numeric   | `votes / valid_votes`.     |

**Party columns before 2002.** Letter-spaced labels of 1976–1987
(`S P D`, `K P D`) join their party’s column. Bündnis 90/Grüne (1990) is
in `gruene`, as in the municipality and county files; in Berlin both
lists stood for second votes, and `gruene` adds the two. `kpd` holds
whatever stood as KPD: different organisations in 1949–1953, 1976, 1983
and 1990–1994. `deutsche_union` (Deutsche Union, 1980) is not `du` (Die
Urbane, 2017–2021). In the Saarland in 1957 the `csu` votes are those of
the Christliche Volkspartei des Saarlandes, which stood as CSU/CVP
against the CDU Saar, so `cdu_csu` adds two competing lists there.

**1949.** The source’s `Parteilose` column pools all independent
candidates of a constituency and is part of `other`. It is the largest
column in four constituencies. Three of them elected an independent (002
Flensburg, 168 Eßlingen, 180 Mannheim-Land; the three non-party seats of
1949), so `elected_party` is `"independent"` there. In 169 Göppingen it
pooled several independents, and the CDU candidate won (sources: the
Bundeswahlleiterin’s “Ergebnisse früherer Bundestagswahlen”, June 2025,
table 10, which gives the three independent seats as one in
Schleswig-Holstein and two in Baden-Württemberg; and the Bundestag’s
member data, MdB-Stammdaten). Elsewhere `elected_party` is the party
with the most first (1949: only) votes. Up to 2021 it reproduces the
Bundeswahlleiterin’s direct seats per party and Land in every election
(the same table 10).

**Source quirk.** In constituency 247 (St. Wendel) the published 1980
and 1983 Zweitstimmen voters exceed invalid plus valid votes by 80
and 1. The figures are kept as published; everywhere else
`number_voters` = `invalid_votes` + `valid_votes`.

**First-vote files.** For 1980–1990 the first-vote municipality files
name three parties differently: `du_uap` (1980; the source has one
column for the Deutsche Union and the UAP, here `deutsche_union` and
`uap`), `ust` (1983; here `usd`) and `muendige_buerger` (1990; here
`muendige`).

`federal_wkr_2021_on_2025` recomputes the 2021 result on the 2025
constituency boundaries, so that the 2021 and 2025 elections can be
compared directly. It carries the identifier, turnout and party blocks
(47 party columns) plus `boundary_change`.

`wkr_2021_to_2025_crosswalk` documents the boundary reform itself:

| Variable                               | Type      | Description                                                                                   |
|:---------------------------------------|:----------|:----------------------------------------------------------------------------------------------|
| `boundary_change`                      | character | `"unchanged"` (283 constituencies), `"redrawn"`, or `"new"`.                                  |
| `renamed`                              | logical   | Whether the constituency name changed even if its boundary did not.                           |
| `prior_2021_wkr_nr`, `prior_2021_name` | character | The 2021 predecessor constituency. `NA` where `boundary_change == "new"`.                     |
| `recomputed_2021_eligible`             | numeric   | 2021 eligible voters recomputed on 2025 boundaries.                                           |
| `actual_2021_eligible`                 | numeric   | Eligible voters as actually reported in 2021.                                                 |
| `eligible_delta`                       | numeric   | Difference between the two. Zero for unchanged constituencies — a check on the recomputation. |

# State elections

Landtagswahlen. Municipality level 1946–2026, constituency level as a
separate set of files. Vote shares are proportions of `valid_votes`.
Individual source party categories are retained in separate columns.

## Municipality level

**Files:** `state_unharm`, `state_harm_21`, `state_harm_23`, and
`state_harm_25` in `data/state_elections/final/`. The generated
`data/state_elections/metadata/election_completeness.csv` lists actual
elections, reporting geography and field completeness for each file.

Shared blocks apply. The three harmonized files target different
boundary years and reach back to 1946 (since December 2026; see “Before 1990” below). Their municipality-name column is
`ags_name_21` in `state_harm_21` and `ags_name` in
`state_harm_23`/`state_harm_25`. The source flags `flag_briefwahl_only`,
`flag_no_valid_votes` and `flag_naive_turnout_above_1` are present only
in `state_unharm`; `flag_pooled` and `flag_postal_allocated` are present
in all four files. In the harmonized files, four parties that the
sources spell two ways are merged into one column — `pdh` (Partei der
Humanisten) into `die_humanisten`, `freiewaehler` into `freie_wahler`,
`tier_schutz_partei` into `tierschutz` and `volt_hamburg` into `volt` —
while `state_unharm` keeps each source’s own label.

| Variable                                                                         | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
|:---------------------------------------------------------------------------------|:----------|:-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `flag_briefwahl_only`                                                            | int/num   | Legacy arithmetic flag: electorate was zero while valid votes were positive before electorate/voters/turnout were set to `NA`. It includes source gaps and extraction errors, so it does not prove that a row is a postal district. Values are 0/1, never party shares.                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `flag_no_valid_votes`                                                            | integer   | 1 where the row reports no valid votes.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `flag_pooled`                                                                    | integer   | 1 where the source counted the municipality together with another one: a donor without counts of its own (all counts and shares `NA`) or the receiving municipality whose counts include it. Set where the source identifies the pooling (Rheinland-Pfalz 2026: 58 donors, 40 receivers, pairs in `data/state_elections/metadata/rp_2026_pooled_municipalities.csv`; Niedersachsen 2017: Beierstedt and Gevensleben, counted in Jerxheim, the receiver inferred from the Samtgemeinde electorate, pairs in `data/state_elections/metadata/ni_pooled_municipalities.csv`; Thüringen 2024: 4 donors, receiver not named by the source); 0 otherwise. In harmonized files 1 if any contributing source row is pooled. |
| `flag_postal_allocated`                                                          | integer   | 1 where the pipeline added postal votes that the source counted outside the municipality (see below), so the row’s counts, turnout and shares are partly estimated; 0 otherwise. Set in Schleswig-Holstein 2017 and 2022, Niedersachsen 2008–2022, Hessen 1970–1978, Brandenburg 2004, 2009, 2014, 2019 and 2024, Mecklenburg-Vorpommern 1994–2026, Sachsen 1990–1999, 2019 and 2024, Sachsen-Anhalt 1990–2016 and Thüringen 1994–2024. The voters and valid votes a row received, and the pools, are in `data/state_elections/metadata/state_postal_receivers.csv` and `state_postal_pools.csv`; `postal_allocation_rules.csv` summarizes the method per election. In harmonized files 1 if any contributing source row is.         |
| `flag_naive_turnout_above_1`                                                     | integer   | 1 where uncapped turnout exceeded 1.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `flag_harm_turnout_above_1`                                                      | integer   | As above, after harmonization (harmonized files).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| `flag_other_party_residual`                                                      | integer   | In harmonized files, 1 where `total_vote_share` is below 0.999 or above 1.001. `other` is computed as a residual in every row; this flag records the discrepancy threshold.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| `total_vote_share`                                                               | numeric   | In harmonized files, sum of individual party shares excluding `other` and derived aggregates, rounded to eight decimals. A residual can leave it below 1.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| `einzelbewerber`, `einzelbewerber_1`, `einzelbewerber_2`, `einzelbewerber_innen` | numeric   | Independent candidates. The source lists them under several distinct labels which are deliberately not merged, because in some state-years they identify different individuals. Sum them if you want a single independents series.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
| `ags_name_21` (`state_harm_21`), `ags_name` (`state_harm_23`/`_25`)              | character | Name of the target-boundary municipality, from the crosswalk’s target-name column (the name belongs to the target municipality, not to the election year); filled in every row.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `area_ags`, `population_ags`, `employees_ags`, `pop_density_ags`                 | numeric   | Municipality covariates for the election year (harmonized files), from `ags_area_pop_emp` (`state_harm_21`, 1990–2024), `ags_area_pop_emp_2023` (`state_harm_23`, 1990–2023) or that panel plus BBSR’s values of 31.12.2024 (`state_harm_25`); a later election carries the panel’s last year (see `flag_covars_carried_forward`). `pop_density_ags` is inhabitants per km². `employees_ags` is `NA` before 1997 and in the panels’ last years, hence in every carried row. All four are `NA` before 1990. See the covariates section.                                                                                                                                                                                                                                                                     |
| `flag_covars_carried_forward`                                                    | integer   | Harmonized files: 1 where the election is later than the covariate panel’s last year (2024 for `state_harm_21` and `state_harm_25`, 2023 for `state_harm_23`), so the covariates describe that year rather than the election year; 0 otherwise. Where municipalities merged after the file’s boundary year (Thüringen 2024 in `state_harm_21`/`_23`), a row’s covariates can describe less territory than its votes, so ratios such as eligible voters per inhabitant can exceed 1.                                                                                                                                                                                                                                |

**Schleswig-Holstein 1983.** The 1,128 municipal records contain
in-person voters and votes only; `eligible_voters` is the full
electorate. Postal votes cannot be assigned to municipalities in the
source, so `turnout` is `NA`. Party shares use in-person `valid_votes`
and cannot reproduce the all-ballot statewide result. `llsh` denotes
Linke Liste Schleswig-Holstein, separate from `einzelbewerber` and
`linke_pds`. Wiedenborstel has no separate result; its electorate voted
in Hennstedt. The reviewed transcription and source controls are
documented in `data/state_elections/derived/sh_1983/README.md`.

**Before 1990 (harmonized files).** Since December 2026 the harmonized
files also hold 65 of the 75 West German Landtagswahlen of 1946–1988 in
`state_unharm`. BBSR’s crosswalks start in 1990, so these elections use
the 1990 crosswalk rows of their codes, as the federal files do for
1980–1987. The sources report them on later municipal boundaries: most
on those after the territorial reforms of the 1970s, so their codes are
those of about 1990, and Rheinland-Pfalz, as for its later elections, on
those of 2025. The few codes missing from the 1990 crosswalk take the
same route as after 1990: the crosswalk’s nearest year, or, for 07232503
(Niedergeckler and Obergeckler, merged after 2023), a split back onto
the two Gemeinden by population (0.25 and 0.75) in `state_harm_21` and
`_23`. The covariates are `NA` before 1990. Ten elections are left out,
and their rows are listed in
`data/data_checks/harmonization/state_harm_*_out_of_scope.csv`:
Nordrhein-Westfalen 1947–1970, whose source reports Kreise under codes
of its own rather than Gemeinden; Saarland 1970 and 1975, whose
digitized rows fail the source’s own checks (Gemeinden missing, and in
1975 three rows with more valid votes than voters); and the Hamburg
election of 6 June 1982, because the files hold one row per municipality
and year and keep the election of 19 December 1982 (`state_unharm` has
both). Three columns of `state_unharm` were left out of the harmonized
files until these years were added: `dg_bhe` (the joint list of the
Deutsche Gemeinschaft and the BHE; Baden-Württemberg 1952, now also
Bayern 1950), `uwg` (Baden-Württemberg 1952) and `llsh`
(Schleswig-Holstein 1983). Bayern lists every Wahlvorschlag per Gemeinde
before 1990 as well, in Gesamtstimmen: 1946–1982 from GENESIS-Online
Bayern (table 14311-005r), 1986 and 1990 from a file of the Landesamt.
This adds 18 columns to `state_unharm` and the harmonized files, all
Bavarian lists, among them `wav` (Wirtschaftliche Aufbau-Vereinigung,
1946 and 1950), `vu` and `deutscher_block`. `other` is 0 there, apart
from one or two votes in 9 Gemeinden of 1950, 1954 and 1970 where the
source’s lists fall short of its valid votes; in 9 others they exceed
them by as much, so the shares add up to at most 1.0013. Hessen 1978
reports the Stadt Lahn (1977–1979: Gießen, Wetzlar and the later
Heuchelheim, Lahnau and Wettenberg) as one unit; `state_unharm` keeps it
under its 1978 code 06117000, and the harmonized files split its votes
over the five by their mean share of the five’s eligible voters in 1974
and 1982, so all five carry the Stadt Lahn’s party shares in 1978 (up to
rounding to whole votes).

**Postal votes counted outside the municipality, and turnout above 1.**
Several states count postal ballots in Briefwahlbezirke that serve more
than one Gemeinde and publish them on the Kreis, Amt, Samtgemeinde,
Wahlkreis or Land, or, in Sachsen 2019 and 2024, in the row of the
Gemeinde that ran the postal vote for its neighbours (“Gemeinde führte
Briefwahl ebenfalls für … durch”). The pipeline distributes these votes
over the member Gemeinden, conserving each pool’s totals exactly, and
marks every recipient with `flag_postal_allocated`. A pool goes to the
Gemeinden of the Amt, Samtgemeinde, Kreis or Land that books it (in
Hessen 1970–1978 the Landkreis of the time, before the old Gemeinden are
added up to today’s codes); in Mecklenburg-Vorpommern 1994 and 1998 to
the Gemeinde parts of its Landtagswahlkreis (across the Kreis line where
a part’s own Kreis has no pool there: Stralsund’s part of Wahlkreis 25
votes by post in Nordvorpommern’s); in Sachsen-Anhalt to Gemeinde parts
of the pool’s Landtagswahlkreis, each weighted by its electorate there,
since some pools serve only part of a Gemeinde: in 2006, 2011 and 2016,
whose pooled districts name the Gemeinden or the Verwaltungs- or
Verbandsgemeinde they serve, to exactly those
(`data/state_elections/metadata/st_postal_pool_members.csv`; 2006
Verwaltungsgemeinschaft members from the Gemeindeverzeichnis of
31.12.2005, updated to election day, without the Gemeinden that count
their own postal votes; VG Laucha-Schwarzeiche, which no pool names, in
the Bad Lauchstädt pool, whose size implies its postal voters; 12 other
Gemeinde parts that no pool names share the pools of their Wahlkreis at
their average rate), in 1990–2002, whose pools name only the Kreis or
the Land, to the Kreis’s part of the Wahlkreis (the whole Wahlkreis
where the pool is booked on the Land or a Kreis of the Wahlkreis has no
pool of its own). The weight is the number of Wahlschein holders (A2)
where the source reports it (Brandenburg 2019, Mecklenburg-Vorpommern
1994, 1998 and 2011, Sachsen 2019 and 2024, and Thüringen 2014–2024,
where the Gemeinde’s own Wahlschein voters are subtracted), as in the
federal data, since a postal voter needs a Wahlschein; elsewhere it is
eligible voters (Thüringen 1994–2009: valid votes). In the Sachsen pools
the lead Gemeinde reports how many postal voters it counted but not how
they voted, so they are assumed to vote like its voters as a whole.
Distributed counts are integers, and wherever the pool itself adds up a
receiver keeps `number_voters` = `valid_votes` + `invalid_votes` and
`valid_votes` = the sum of its party votes; no receiver gets more postal
voters than its room (eligible voters minus the voters it already has):
the excess goes to the pool’s other members by their weights (17
receivers capped). The Thüringen Wahlkreis residual and the Sachsen
2019/2024 lead-Gemeinde pools leave fractional counts and are not
capped. Schleswig-Holstein 2017/2022 pools go to their Amt’s Gemeinde
parts in the Wahlkreis (the source names Amt and Wahlkreis) by A2;
Brandenburg 2004 weights by in-person valid votes (no Wahlschein
counts), 2009/2014/2024 by eligible voters. Until September 2026 the
Sachsen pools stayed with the lead Gemeinde (Schönfeld 2024: 131 %
turnout, now 78 %), Thüringen weighted by valid votes, which also gave
postal votes to Gemeinden that count their own, and the distributed
counts were rounded Gemeinde by Gemeinde, which did not add up
(Sachsen-Anhalt 1994 lost 245 invalid votes). Until October 2026
Mecklenburg-Vorpommern used allocation loops of its own that flagged no
row, left fractional counts (1994–2011) and lost 13 valid votes in 2016
and 11 in 2021 to rounding; its 1994/1998 pools went Kreis-wide
(Stralsund about 1,900 postal voters short), its 2011 members came from
the 2013 Gemeindeverzeichnis (30 Gemeinden merged by then got none), and
Neukalen 2002 received postal votes twice. Schleswig-Holstein 2017/2022
spread Amt postal votes over the whole Kreis, unrounded, and capped
voters; Brandenburg 2004/2014/2024 rounded Gemeinde by Gemeinde; none of
these were flagged. Sachsen-Anhalt spread its pools over the whole
Kreis, and those booked on the Land in 1990 and 1994 over the whole
state (Quedlinburg, which counts its own postal votes, received part of
Ballenstedt’s in 2011; 26 Gemeinden that count their own received 8,947
pooled voters in 2006), and dropped Brücken-Hackpfüffel’s 2011 postal
district. Rounding each column separately broke `number_voters` =
`valid_votes` + `invalid_votes` by one or two votes in 2,244 rows
(Mecklenburg-Vorpommern, Sachsen, Sachsen-Anhalt, Brandenburg 2019) and
left the party shares of 6,505 rows not adding up to 1 (Sachsen-Anhalt
1990–2006 by up to 3.7 points). Until December 2026 the Hessen Briefwahl
rows of 1970, 1974 and 1978 were dropped, which left out 2.7 %, 4.8 %
and 6.6 % of the voters. `turnout` above 1 now remains in 9 rows of
`state_harm_25`: Sachsen 1994 (3) and Baden-Württemberg 2021 (1), where
the source itself reports more voters than eligible voters, Thüringen
1994–2009 (4), whose Wahlkreis residual is not capped, and Beseritz in
Mecklenburg-Vorpommern 2026, with 100 voters for 99 eligible after
rounding; Beseritz (Mecklenburg-Vorpommern 2021), 97 voters for 95
eligible before the cap, now has 93. `flag_naive_turnout_above_1` and
`flag_harm_turnout_above_1` mark such rows; treat turnout in small
flagged municipalities as an estimate.

**`far_right` in the state files.** The harmonized files sum AfD, NPD
(Die Heimat), REP, DVU, Die Rechte, III. Weg, FAP, DDD, FDVP
(Freiheitliche Deutsche Volkspartei, a DVU split-off that stood in
Sachsen-Anhalt 2002), pro NRW / pro Deutschland (`pro_deutschland`;
rechtsextremistisch per Verfassungsschutz NRW 2011) the DLVH
(`deutsche_liga`, which also holds Rheinland-Pfalz 1991’s Deutsche
Allianz – Heimatbündnis, close to the DLVH’s forerunner) and, in
Hamburg, the HLA (Hamburger Liste für Ausländerstopp, 1982–1991) and the
NL (Nationale Liste, banned in 1995). Not counted: the Schill party
(Partei Rechtsstaatlicher Offensive), the Freiheitliche Partei
Deutschlands and the DSU (rechtskonservativ, never under
Verfassungsschutz observation; counted until October 2026, when it made
up most of East German `far_right` in 1990). The federal and county
pipelines still count the DSU. `far_right` is `NA` in a state-year whose
source names none of these parties but books votes as `other`, because a
far-right vote can hide there: Niedersachsen 1990 and 1994 (REP 3.7 % in
1994) and Bremen 2011, whose results come from a Faltblatt listing six
parties. A 0 means the source lists every party and none of these stood
(Bremen 2023). Where a source names some of these parties but lumps
others into `other`, `far_right` is a lower bound: Nordrhein-Westfalen
1990–2005 name REP but not the NPD (0.9 % in 2005), and Bremen 1995 and
2015 leave REP or NPD in `other`. Until October 2026 `far_right` was 0
in the NA cases, and also in Bayern 1994–2013, where REP and NPD sat
under the unmapped labels `die_republikaner_rep` and
`die_heimat_heimat`, and in Schleswig-Holstein 2000–2009 and Bremen
1999–2007, where only the larger parties were read, so NPD, DVU, REP and
the SSW were in `other`. `far_left` (DKP, KPD, MLPD, SGP, PSG, KBW) and
`far_left_w_linke` follow the same rule: they are `NA` where the source
names no far-left party but books votes as `other` (Schleswig-Holstein
1996, Niedersachsen 1990 and 1994, Bremen 1991, 1995 and 2011–2019,
Nordrhein-Westfalen 1990–2005, Saarland 2022, Brandenburg 1994 and
1999), and otherwise a lower bound where some far-left lists may sit in
`other`.

**`far_right` and `far_left` before 1990.** `far_right` also counts the
SRP (banned in 1952), the DRP, the `ndp_drp` list (Hessen 1950), the
Liste D (the DVU’s list in Bremen 1987), the Deutsche Gemeinschaft
(`dg`: Baden-Württemberg 1952–1964, Hessen, Nordrhein-Westfalen and
Bayern 1958 and 1962) with its Bavarian alliance of 1954, the
Bayerischer Rechtsblock, and in Bayern the Deutscher Block (1950), the
Vaterländische Union (`vu`, 1954 and 1962) and the WAV (Wirtschaftliche
Aufbau-Vereinigung, 7.4 % in 1946 and 2.8 % in 1950). The WAV is the
debatable case: the Historisches Lexikon Bayerns describes it as a
populist protest party of the Mittelstand, not a far-right one. To leave
it out, subtract `wav`, counting `NA` as 0. `far_left` also counts the
KPD/ML (Hamburg) and the BWK (Hamburg, Bayern). Neither counts the joint
lists of the DG and the BHE (`dg_bhe`), the Hessian column “DG oder DVP”
of 1958 (`dg_oder_dvp`), the AUD, the DFU or the Bavarian Wahlblock der
Kriegsgeschädigten (1950). Both are `NA` in Niedersachsen 1974–1986 and
Nordrhein-Westfalen 1975–1985, whose sources name no such party but book
votes as `other`; `far_right` is also `NA` in Bremen 1955, 1963, 1979
and 1983, and `far_left` in Bremen 1959, 1963, 1983 and 1987.

**Bremen 1967.** The source gives the NPD 6.0 % in Stadt Bremen, the
figure of the postal-vote row below it, against 7.9 % in Bremerhaven and
8.8 % in the Land. GERDA uses the official count that the Statistisches
Landesamt Bremen sent on 9 December 2026: 30,227 of 333,701 valid votes
(9.06 %). The other shares of that row are the source’s one-decimal
percentages, so `other` keeps a rounding residual of 0.04 %. On 8 and 9
December 2026 the share was `NA`; before that, `state_unharm` gave
6.0 %. Bremerhaven keeps its 7.9 %.

**Bremen 1947–1995.** The source files give the electorate, the
turnout as a printed percentage and party shares, but no counts of
voters or ballots. Since 9 December 2026 `eligible_voters`,
`number_voters`, `invalid_votes` and `valid_votes` of Stadt Bremen and
Bremerhaven are those of the Statistisches Landesamt Bremen
(Statistische Mitteilungen 123, Tabelle 4), and `turnout` is voters over
electorate. Before, `number_voters` was the electorate times the printed
turnout (Stadt Bremen 1967: 337,520 instead of 337,627) and the ballot
counts were `NA`, so the harmonized files weighted by voters. Party
shares are still the source’s percentages. The table gives Stadt
Bremen’s electorate of 1955 as 350,773, the sum of its Stadtbezirke (the
source’s total row prints 350,733), and dates the 1975 election 28
September; GERDA had 12 October. Bremen 1946 (Stadt Bremen only) is not
in the table and keeps electorate times printed turnout.

**Bremerhaven 2007.** The source file holds the count of May 2007, in
which the BIW (Bürger in Wut) missed the 5 % threshold in Bremerhaven by
one vote. After the Wahlprüfung (Staatsgerichtshof, St 1/07: two
Wahlbezirke recounted, Wahlbezirk 132/02 repeated on 6 July 2008) the
Landeswahlausschuss determined the final result on 10 July 2008. Since 9
December 2026 GERDA uses that result for Bremerhaven: 44,130 valid votes
and 5.29 % for the BIW (2,336 votes), against 44,336 and 5.00 % (2,216)
before. Stadt Bremen is unchanged.

**Zero-vote recoding in harmonized files.** A party that received zero
votes across *all* municipalities in a state-year is recoded from 0 to
`NA`, so that “did not participate” is distinguishable from “ran and got
no votes”. This is a state-year-wide rule, unlike the per-municipality
rule used for municipal elections.

**Zero and `NA` within a state-year.** Where a party got no votes in a
Gemeinde, `state_unharm` keeps the source’s notation, and the sources
differ: some print 0, others “-”, which is read as `NA`. `NA` within a
state-year in which the party has votes elsewhere: Niedersachsen,
Bremen, Nordrhein-Westfalen from 1990, Bayern 1946–2013,
Mecklenburg-Vorpommern 2016 and 2021 and Sachsen-Anhalt 2021. 0: the
other states and years, among them Bayern 2018 and 2023. Hessen 1982 and
1983, Brandenburg 2014, Thüringen 2024 and Rheinland-Pfalz 2026 mix
both. Such an `NA` means no votes, not an unknown result, except in the
rows that the source counts inside a neighbour (`flag_pooled`).

## Missingness, source quality and column selection

`NA` (empty in CSV/Excel) means unavailable; an observed zero is
distinct. `sum(x, na.rm = TRUE)` returns zero for an entirely missing
vector. For totals of known observations use the helper below and report
the number observed. A partial sum is not a statewide total, and turnout
requires voters and eligible voters for the same set of units.

``` r
sum_known <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
known <- sum(!is.na(x))
total_known <- sum_known(x)
```

- **RP 1979–2016:** valid party/list counts are available; electorate,
  voters, invalid votes and turnout are unavailable. Unknown invalid
  counts remain `NA` through aggregation and export.
- **HE 1958/1962:** voter and invalid counts are absent for most
  municipalities; the known cities cannot supply statewide turnout. The
  source has state totals, but they do not fill missing municipality
  values.
- **BY 1994–2013:** eligible counts are missing; voter counts are
  complete (2,056 municipality observations per election).
- **NRW 1966/1970:** source-verified counts and turnout for counties and
  county-free cities. Their synthetic AGS are specific to each election
  and must not be treated as official municipality codes.
- **SH 1983:** source-verified in-person results. Municipal postal votes
  and overall turnout remain unavailable; see the detailed scope note
  above.
- **BW 1952:** constituent-assembly results on 1 January 1979 municipal
  boundaries. Full municipal electorate and turnout are unavailable
  because the source excludes unallocated Wahlschein holders. Source
  totals preserve KPD +1 / SRP -1 against official figures; see
  `docs/sources/bw_1952.md`.
- **MV 1990:** the municipality source covers in-person voting. Its CSU
  and DSU entries are separate, as in the [official state
  result](https://www.laiv-mv.de/static/LAIV/Wahlen/Dateien/Dokumente/Landtagswahlen/Ergebnisseite/LW%201990%20Erst-Zweitstimmen.pdf).
  Preserve both; differences from the complete state totals reflect
  coverage.

`data/state_elections/metadata/source_limitations.csv` supplies a narrow
warning list keyed by dataset, state and year. Its
`flag_source_unreliable` can be joined for filtering without changing
the election-file schema. A missing warning is not evidence that an
election has passed a source audit. The completeness table measures
recorded fields, not their correctness.

Current municipality coverage begins in **BW 1952, TH 1994 and NI
1974**; min/max years do not promise an uninterrupted election series.
TH 1990 is available at constituency level. See the generated
completeness table for actual elections and the state-data README for
additional coverage limits.

Use the generated `column_schema.csv` to select the columns for the file
at hand. For example, with the repository’s `state_unharm` loaded:

``` r
schema <- read.csv("data/state_elections/metadata/column_schema.csv")
party_cols <- subset(schema, dataset == "state_unharm" &
  role %in% c("party_share", "residual_share"))$column
party_data <- state_unharm[party_cols]
# This excludes cdu_csu, flags, participation, turnout and covariates.
# Keep NA visible: a sum of known categories does not prove full coverage.
```

## Constituency level

**Files:** `ltw_wkr_unharm` (10,128 x 380), `ltw_wkr_unharm_long`
(169,134 x 17) in `data/state_elections/final/`. 106 elections,
1980–2026 (Saarland reaches back to 1980; all other states 1990 or
later).

Landtagswahl results at constituency level for all 16 states, in the
same wide and long shapes as the federal Wahlkreis files, with `stimme`,
`wkr_nr`, `wkr_name`, `state_abbr`, the turnout block, `other`,
`flag_no_valid_votes` and `flag_naive_turnout_above_1`. The long file
carries `party`, `votes` and `vote_share`.

| Integer flag                     | Description                                                                                                                                                                                                                                                                                                                                     |
|:---------------------------------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `flag_wkr_boundaries_recomputed` | 1 where the constituency figures were back-cast by the statistical office onto a *later* election’s Wahlkreiseinteilung, so they are not on the boundaries in force on election day. Hessen 2013 (106 of 110 rows) and Baden-Württemberg 2001 (11 of 70 rows) — see below. 0 everywhere else, including every other state-year.                 |
| `flag_wkr_changed_since_prev`    | Territory compared with the *same-numbered* Wahlkreis at the state’s previous Landtagswahl: 1 = re-cut, 0 = same territory, `NA` = not assessed. Assessed so far only for Sachsen-Anhalt 2026: 1 for WK 07 Haldensleben and WK 08 Wolmirstedt, 0 for the other 39 — see below. `NA` in every other state-year means *unknown*, not *unchanged*. |

**`wkr_name` is per election year, not per constituency number.** States
renumber and rename their Wahlkreise, so the same `wkr_nr` can be a
different constituency in a different year: Brandenburg’s WK 11 is
*Oranienburg I* in 1990, *Havelland I* in 1994 and 1999, and *Uckermark
I* from 2004 onwards. Always key on `(state, election_year, wkr_nr)`;
never join constituencies across years on the number alone.

**`wkr_nr` has one fixed width per state.** Constituency numbers are
zero-padded the same way in every election year of a state: three digits
in Niedersachsen, Nordrhein-Westfalen, Rheinland-Pfalz, Bayern,
Saarland, Brandenburg and Thüringen, and two digits in the other states.
Berlin uses Bezirk-Wahlkreis codes such as `01-01`. Releases before
September 2026 left some years unpadded in Schleswig-Holstein,
Nordrhein-Westfalen, Sachsen and Sachsen-Anhalt, so the same number was
`"1"` in one year and `"01"` in another, and Mecklenburg-Vorpommern
unpadded in every year.

**Select one party-result ballot per constituency.** Use
`stimme %in% c("zweitstimme", "einzelstimme")` for the party/list
result. Filtering only `zweitstimme` drops single-vote BW elections
through 2021, Saarland and earlier NRW constituency elections. Bremen
currently uses the `zweitstimme` label. Assert one selected row per
`(state, election_date, wkr_nr)` in the wide file before aggregating
participation; combining first and second ballots doubles the same
voters. The long files repeat participation across parties as well. Keep
constituency IDs as strings, including Berlin’s `01-01`. `state_unharm`
has no `stimme` column: it already selects the party/list result or the
state’s combined-vote convention.

**Berlin 2026.** The 78 Wahlkreise were re-cut for 2026:
Friedrichshain-Kreuzberg has five instead of six and Treptow-Köpenick
seven instead of six. The same number is therefore not always the same
constituency as in 2023. The source labels each independent direct
candidate with the surname; GERDA pools their votes as `eb`, as in 2021
and 2023.

**Independent candidates labelled with their own name are pooled as `eb`.**
Some sources label an independent direct candidate with the candidate’s own
name: Brandenburg 2009–2024 (“EB” and the surname), Hamburg 2008, 2011,
2020 and 2025, Hessen 2009, Mecklenburg-Vorpommern 2011, Niedersachsen 2003,
Rheinland-Pfalz 2001–2026 and Sachsen 1994 and 2004–2024. GERDA does not
publish these names as party columns. Since December 2026 their votes are in
`eb`, as for Berlin: one row per constituency and ballot, with the votes where
such a candidate stood and the source’s own notation (`NA` or 0) elsewhere.
This covers 88 labels in 23 state-years, which releases before December 2026
published as 83 columns of their own. In two constituencies two of these
candidates stood (Niedersachsen 2003 and Sachsen 2019); `eb` holds their sum
there. Independents with a generic label (`einzelbewerber`, `ezb`, `eb_1`, …)
and Wählergruppen keep their columns.

**Hessen 2013 sits on the 2018 constituency boundaries.** The only
published constituency figures for the 2013 Landtagswahl are the
comparison columns of the 2018 report, which the Hessisches
Statistisches Landesamt recomputed onto the Wahlkreiseinteilung created
by the December 2017 amendment to the Landtagswahlgesetz. Those rows
carry `flag_wkr_boundaries_recomputed == 1`. The two Frankfurt am Main
constituencies affected by the one sub-municipal transfer (WK 34 and WK
37, Stadtbezirk 531 Schwanheim) were *not* recomputed in that report and
therefore stand on their own 2013 boundaries, flagged 0. Their combined
figures are identical either way, so aggregating WK 34 and WK 37 gives a
boundary-consistent pair.

**Baden-Württemberg 2001 comes from the 2006 report’s comparison
columns.** Eleven of the 70 Wahlkreise were recomputed there onto the
2006 boundaries and carry `flag_wkr_boundaries_recomputed == 1`; the
other 59 stand on their own 2001 boundaries. Five fringe parties (2,806
votes statewide, 0.1%) appear only as the source’s combined residual,
which the dataset carries in the `sonstige` column.

**Sachsen-Anhalt 2026: two Wahlkreise were re-cut.** All 41 Wahlkreise
keep their 2021 numbers and names. The February 2025 amendment to the
Landeswahlgesetz, however, moved the Gemeinde Niedere Börde (AGS
15083390; 5,815 eligible voters in 2021, 5,525 in 2026) from WK 08
Wolmirstedt to WK 07 Haldensleben. The rows for WK 07 and WK 08 carry
`flag_wkr_changed_since_prev == 1`; the other 39 Wahlkreise are
unchanged (flag 0). Their 2021 and 2026 rows compare like for like. That
includes WK 35 Halle I, whose 9% smaller electorate reflects population
change. To compare WK 07 or WK 08 across the two elections, add the WK
07 and WK 08 figures together. For the list vote you can instead move
Niedere Börde’s 2021 result in `state_unharm` from WK 08 to WK 07, which
is what the Statistisches Landesamt’s own 2021-versus-2026 comparison
does.

Three further source caveats from the August 2026 additions: Bremen 2003
and 2007 are the official *vorläufige* results (their Hefte publish no
final Wahlbereich table; internally exact, within 0.13pp of the final
statewide shares); Berlin’s `number_voters` can exceed `valid + invalid`
for one Stimme because a voter may leave one of the two votes blank; and
Berlin 2021 is the election as held (later annulled and repeated in
2023, which is a separate election year in the data). The full account
of which missing elections are recoverable and which are not is
`docs/ltw_wkr_recoverability.md`.

# Municipal elections

Kommunalwahlen — municipal council (Gemeinderat / Stadtrat) elections.

**Files:** `municipal_unharm` (101,949 x 54, 1969–2026), `municipal_harm`
(70,389 x 60, 1990–2026, 2021 boundaries), `municipal_harm_25` (81,620 x
60, 2025 boundaries), `municipal_lists_unharm` (8,259 x 13, Bayern 2020
only, see below) in `data/municipal_elections/final/`.

Municipalities formed after 2021 (Jahnatal, Uder, Berga-Wünschendorf, …)
have no rows of their own in `municipal_harm`: their results are split
onto their 2021 constituents, which therefore all show the merged unit’s
shares. `municipal_harm_25` carries them under their own codes.

The Bayern series (1990–2026, six-year cycle) includes the 8 March 2026
Gemeinde- and Stadtratswahlen from GENESIS-Online Bayern (statistic
14431, final results). For 2026 the source publishes weighted votes
(gewichtete Stimmen, ballot-equivalent), so Bayern’s 2026 `valid_votes`
counts valid ballots rather than the cumulative individual votes of
earlier years; vote shares are unaffected.

Berlin is one row per election of the Abgeordnetenhaus (second votes),
up to 20 September 2026. From 2026 `die_partei` holds the votes of Die
PARTEI; in earlier years they are in `other`.

Rheinland-Pfalz now runs 1969–2019 (eleven elections), rebuilt in July
2026 from a single Statistisches-Landesamt series. The same weighting
caveat applies to every RP year: the source reports *gewichtete*
Stimmen, so RP `valid_votes` counts valid ballots, not cumulative
individual votes. Two further RP-specific points: roughly 1,200–1,470
Gemeinden per election elect their council by **Mehrheitswahl** and
therefore have no party shares at all (`other` = 1, `flag_majority_vote`
= 1), and the RP rows are the one case where `*_unharm` is not on the
election-year boundaries — the Landesamt back-casts the whole series
onto 2025 boundaries.

**Rheinland-Pfalz 2024** (9 June) comes from the Landeswahlleiter's results
app (rlp-kw24.wahlen.23degrees.eu), on election-day boundaries, because the
StaLA series ends in 2019. 755 Gemeinden elected their council from lists:
votes and seats per list, with `valid_votes` again the valid ballots (the
app's gewichtete Stimmen add up to them). 1,544 elected it by Mehrheitswahl,
for which the app gives no counts at all: `flag_majority_vote` = 1, `other` =
1 and every count `NA`. Two Gemeinden with admitted lists but no published
result are left out, and three results are still marked preliminary in the
app. The app's 2019 figures equal the StaLA series in 690 of 692 Gemeinden
(Lampaden differs; Mudersbach has no StaLA row). In the two list-election
Gemeinden of VG Dierdorf the app prints twice the electorate of the same
day's Kreistagswahl, so `eligible_voters` and `turnout` are `NA` there
(`data/municipal_elections/metadata/rlp_2024_withheld_counts.csv`).
`seats_total` is not yet filled for 2024; the seats per list are.

**Schleswig-Holstein 1994–2013 covers only the four kreisfreie Städte.**
For these five elections Statistikamt Nord published per-Gemeinde votes
only for the Kreiswahl: its Gemeinde tables show Kreiswahl votes next to
Gemeindewahl seats, and the Gemeinderat vote counts of the roughly 1,100
kreisangehörige Gemeinden were not published. Statistikamt Nord
confirmed in 2025 that it holds no such counts: its 1998 and 2003
Gemeindewahl files contain only the seat distribution, and the 2013
Gemeindewahl was not recorded. Until September 2026 those Kreiswahl
figures appeared here as Gemeindewahl results; they have been removed
(5,565 rows) and remain available, correctly labelled, in
`county_elec_unharm`. The rows of the kreisfreie Städte are their own
Ratsversammlung results. Full coverage resumes in 2018.

**Nordrhein-Westfalen, Baden-Württemberg and Schleswig-Holstein before
1990 (December 2026).** `municipal_unharm` now also holds council
elections transcribed from the printed result volumes of the three
statistical offices (Statistische Bibliothek):

- Nordrhein-Westfalen 1969, 1975, 1979, 1984 and 1989: every Gemeinde
  and kreisfreie Stadt (1,274 rows in 1969; 393 to 396 after the
  territorial reform).
- Baden-Württemberg 1975, 1980 and 1984 (1,091, 1,110 and 1,110 rows).
  The 1975 volume lacks the Gemeinden that voted later (27 codes of 1980
  have no 1975 row), among them Pforzheim.
- Schleswig-Holstein 1974, 1978, 1982, 1986 and 1990: the four
  kreisfreie Städte only. For the other Gemeinden the volumes print
  council seats next to Kreiswahl votes, as in 1994–2013; those votes
  are in `county_elec_unharm`.

Codes, names and boundaries are those of the election year. Party seats
and `seats_total` come from the same volumes. The harmonized files start
in 1990: they hold Schleswig-Holstein 1990 (the four kreisfreie Städte)
like any election of 1990, but none of the earlier years.

- Nordrhein-Westfalen 1969 is on the boundaries of 1 January 1970, as
  the volume prints it, before the reform of 1972–1975. Some of its
  codes were given to other Gemeinden in 1972 and 1973, so do not join
  1969 codes to later code lists by code alone. In Gemeinden of up to
  3,000 inhabitants (councils of 7 or 13 seats) each voter could mark up
  to three candidates, so `valid_votes` exceeds `number_voters` in those
  693 rows.
- Nordrhein-Westfalen 1969 is not one election day: because of the
  territorial reform, 34 Gemeinden voted on 23 March 1969 and 47
  (Krefeld, Viersen and Witten among them) on 15 March 1970. The volume
  prints them unmarked with the others, and all rows carry the general
  date, 9 November 1969. The named units are in
  `data/municipal_elections/metadata/nrw_1969_other_election_days.csv`.
- Rows kept as printed although they look wrong: Wipperfürth 1979
  (electorate about 3,000 lower than the Kreis row and the neighbouring
  elections imply), Bedburg-Hau 1979 (valid and invalid votes do not add
  up to the voters) and Dingden 1969 (more valid votes than eligible
  voters, with one vote each).
- Where the votes exceed what the printed voters could cast,
  `number_voters` and `turnout` are withheld, as for the rows found in
  October 2026 (`voter_count_corrections.csv`): Schmallenberg 1975, and
  Kernen im Remstal 1980, Satteldorf 1980 and Frankenhardt 1984 in
  Baden-Württemberg.
- Baden-Württemberg `valid_votes` counts individual votes, as from 1989:
  a voter has as many votes as there are seats. In Stuttgart 1980 and
  1984, Heidelberg 1980 and Mannheim 1980 the volume prints
  ballot-equivalent votes (gleichwertige Stimmen) instead, so
  `valid_votes` is close to the number of ballots there; vote shares are
  not affected.
- Baden-Württemberg 1980 takes the re-determined results that the
  Landesamt published on 14 July 1981 after court rulings for Karlsruhe,
  Bruchsal, Rheinstetten, Mühlhausen and Winden im Elztal
  (`data/municipal_elections/metadata/bw_1980_neufeststellung.csv`).
- In Baden-Württemberg 1975–1984 `flag_majority_vote` is 1 or 0, because
  the volumes say which Gemeinden elected their council by majority vote
  (97 to 136 per election). From 1989 it is `NA`.

**Sachsen-Anhalt 2024** comes from the Landesamt’s Gemeinderat file
(before September 2026 the Kreistag results were published here by
mistake) and includes seats. The seven Gemeinden of VG Vorharz voted on
15 September 2024 and carry that date.

**Sachsen-Anhalt, earlier releases and 2005–2010.** Releases before 13
November 2024 published Kreistag results by Gemeinde as the 1994–2019
council results. Between 2005 and 2010 the Gemeindegebietsreform spread
the council elections over several years (mostly 2009, some in 2010, a
few in 2005–2008), so a common election grid has to pool these years.

**Sachsen-Anhalt dates and the election of 7 June 2009 (December
2026).**

- Every Sachsen-Anhalt row now carries the date of its own election.
  Until December 2026 the dates came from a table with one date per state
  and year, so merger and repeat elections carried the date of the
  general election: 98 rows of 2005–2010 (e.g. Arendsee, 6 December 2009,
  was dated 7 June 2009), Naumburg (15 June 2014) and Stendal, whose row
  holds the repeat election of 21 June 2015 and is now filed under 2015.
- The general election of 7 June 2009 is complete: 806 Gemeinden, from
  the Landeswahlleitung’s file `gw09dat1`. Earlier releases had 119 of
  them, because the Landesamt’s workbook keeps one election per Gemeinde
  and period (the latest). As in the workbook rows, NPD votes are in
  `other`.
- Six council elections of 2001–2003 (merger elections in Gemeinden that
  did not vote on 13 June 2004) are now included.
- Some Gemeinden voted twice in 2009: on 7 June and, after a merger,
  again between September and December. `municipal_unharm` has both
  elections, so 34 codes have two rows in 2009; the key is
  `(ags, election_date)`.
- In the harmonized files such territory is counted once. Where all of
  it voted on 7 June 2009, the harmonized files use those results (52
  later elections are left out); where only part of it did, they use the
  later election (35 rows of 7 June are left out). The decision per
  election and its evidence (Destatis Gebietsänderungen 2010,
  electorates) are in
  `data/municipal_elections/metadata/st_2009_same_territory.csv`.
- Not available: the 1994 results of 16 Gemeinden that merged before 1999
  (the workbook lists the Gemeinden of 1999 only) and Rade 2004.

**Party shares of merged municipalities (December 2026).** Where a
harmonized row combines several predecessors, its party shares are the
mean of the predecessors’ shares weighted by their voters (`number_voters`
times `pop_cw`, the same voters the row’s counts add up), so every ballot
counts once, however many votes it carries.

- Voters (ballots), not `valid_votes`: under Kumulieren and Panaschieren
  the number of votes per voter depends on the size of the council (see
  “Multi-vote systems”), so pooling votes would let a town’s voters
  outweigh a village’s. Voters, not population: the voters are counted at
  the election.
- A party with no list in a predecessor counts as zero votes there.
  Majority-vote predecessors (`other` = 1) are pooled like any other.
- Where a predecessor has no voter count, the whole row is weighted by
  `eligible_voters` instead, or by population where that is missing too.
  This applies to 47 merged rows: 46 in Brandenburg 1993 and one in
  Mecklenburg-Vorpommern 1994, all by population.
- Until December 2026 the shares were averaged with weight `pop_cw` alone,
  which is 1 for every whole municipality, so a village counted as much as
  the town it merged with. This affected the rows built from more than one
  predecessor: 2,930 in `municipal_harm` and 2,996 in `municipal_harm_25`,
  94 % of them in East Germany, almost all before 2015. In the median such
  row the most affected party’s share moves by 11 percentage points
  (Raguhn-Jeßnitz 2009: CDU 17.7 % before, 29.9 % now). Statewide, `other`
  was 8 to 21 points too high in Brandenburg 1993 and 1998, Sachsen 1994,
  Sachsen-Anhalt 1994–2009 and Thüringen 1994–2014 (2 to 4 points in
  Mecklenburg-Vorpommern 1994–2004), and SPD, PDS/Die Linke and CDU too
  low by up to 9, 6 and 5 points. Every party’s statewide share now equals
  the voter-weighted share in `municipal_unharm` within 0.1 points, once
  `municipal_unharm` gets the same two adjustments as the harmonized files
  (Sachsen-Anhalt 2009 territory counted once; joint lists credited to a
  party, see “Joint lists”). Counts, turnout and rows with a single
  predecessor are unchanged.

**Corrections, October 2026.**

- Thüringen 2024 now includes the five kreisfreie Städte (Erfurt, Gera,
  Jena, Suhl, Weimar). The Landesamt’s Gemeinderat workbook covers only
  the Landkreise, so their Stadtrat results come from the result pages
  of the same Landesamt database.
- Thüringen 2019 now carries the Linke, Brandenburg 2014 the Greens and
  Berlin 2011 the Piraten. Until October 2026 their votes sat in
  `other`.
- Aachen 2014 and 2020 held the results of other elections: the 2014
  Oberbürgermeister election and the 2020 Städteregionstag vote in the
  city. They now hold the official Stadtrat results from IT.NRW, and
  Aachen carries its current code 05334002 from 2014 on.
- Two Brandenburg rows are corrected from the Landesamt’s printed
  reports. In the source workbook, Brandenburg an der Havel 1993 had 28
  valid votes per voter, and the party shares of Mittenwalde 1998 summed
  to 1.148.
- In 15 rows the source’s voter count is too low: the valid votes exceed
  three times the voters, although every voter has three votes. Mostly
  the postal voters were left out of the count while their votes were
  kept, so the votes and party shares are right.
  - Where an official document gives the right count, it is used:
    Lichtenow 1998, Binz 2024 and Kratzeburg 2024.
  - Otherwise `number_voters` and `turnout` are `NA` (3 rows in
    Niedersachsen, 2 in Brandenburg and 7 in Mecklenburg-Vorpommern). In
    the harmonized files a unit is `NA` too if any of its predecessors
    is.
  - The rows and their evidence are listed in
    `data/municipal_elections/metadata/voter_count_corrections.csv`.
- Two Niedersachsen rows are kept as published although they cannot be
  right. Kutenholz 1986 carries the 1991 result, and Golmbach 1991 has
  about twice the electorate and voters of the Kreistag election held
  the same day. The Landesamt für Statistik Niedersachsen has no records
  left to check or correct them, nor the three withheld Niedersachsen
  voter counts (reply of 9 December 2026).

**Corrections, December 2026.** In Hof, Feucht and Roth the votes of DIE
FRANKEN in 2014 and 2020 were counted as votes of Die Linke. They are in
`other` now. Die Linke in Hof 2014 falls from 8.4 % to 2.9 %, and in
Feucht it had no list in either year. Six rows of each file change.

**Majority vote (`flag_majority_vote`).** Where no list or only one list
is admitted, the council is elected by Mehrheitswahl. Voters choose
individual candidates, and each voter has as many votes as there are
seats, so `valid_votes` per voter can exceed three. A party label on a
candidate does not make a party list. Party shares and seats are
therefore not defined: in these rows every party column and every
`seats_*` column is `NA`, and `other` is 1.

`flag_majority_vote` is 1 for these rows, 0 for list elections and `NA`
where the source does not say, which is every state except Thüringen,
Rheinland-Pfalz and Baden-Württemberg 1975–1984. In the harmonized files
it is 1 where any predecessor voted by majority.

Until October 2026, Thüringen 1994–2019 credited the candidates’ party
labels to the parties (Büttstedt 2019: CDU 94.8 %), while Thüringen 2024
and Rheinland-Pfalz did not. All years now follow the same rule. This
affects 210 to 284 Thüringen municipalities per election.

**Freie Wähler in Brandenburg.** In Brandenburg, `freie_wahler` holds
the party BVB / FREIE WÄHLER (Brandenburger Vereinigte Bürgerbewegungen
/ Freie Wähler) running on its own, in any spelling of its name.

- The following lists are in `other`: local “Freie Wähler …”
  associations, voter groups, fire-brigade lists, and the party’s joint
  lists with another named group (for example `AUB-BVB/FREIE WÄHLER` and
  `FBI / BVB / FREIE WÄHLER`).
- The source’s list type cannot tell the party from local groups (its
  local lists run as Wählergruppen or Listenvereinigungen), so the list
  name decides.
- Until October 2026 the column counted every list whose short name
  contained “Freie Wähler”, “FW” or “Freie WG”. It missed the party’s
  lists written in capitals, such as Bernau 2024 with 15,616 votes.
  Brandenburg’s `freie_wahler` shares are therefore much lower than in
  earlier releases.

Thüringen 1994–2019 cannot be split this way: its source reports a
single column “Freie Wähler/FWG/FW” that includes local groups.

**Joint lists.** In `municipal_unharm`, a list put forward jointly by a
party and another group (Listenvereinigung, gemeinsamer Wahlvorschlag)
counts as `other`, not as the party, even where it is the party’s own
local list. In Potsdam 2014, for example, the CDU ran as `CDU/ANW` (15.5
%), so `cdu_csu` is `NA` there. The harmonized files credit that list to
`cdu_csu`, and Frankfurt (Oder)’s 2014 joint Green list
(`GRÜNE/B 90&BI Stadtentw.`, 6.2 %) to `gruene`; every list credited
this way is listed in
`data/municipal_elections/metadata/harm_joint_list_credits.csv`.
Brandenburg 2019 and 2024 are an exception to the rule: there, joint
lists that include the Greens are counted in `gruene`.

Unlike the other pipelines, municipal elections carry a fixed set of ten
major parties, plus three far-right parties, rather than every party
that ever ran. Vote shares are proportions of `valid_votes`. Municipal
elections are not synchronized nationally — each state sets its own
schedule.

Shared blocks apply: identifiers, turnout, harmonization.

| Variable                                                                                              | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                               |
|:------------------------------------------------------------------------------------------------------|:----------|:----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `election_type`                                                                                       | character | Type of council election: `Gemeinderatswahl` for the council of a Gemeinde or kreisfreie Stadt; the city-states carry `Bürgerschaftswahl` (Bremen), `Bürgerschaftswahl (Gesamtstimmen Landesliste)` (Hamburg) and `Abgeordnetenhauswahl (Zweitstimmen)` (Berlin). In the harmonized files it and `election_date` come from the predecessor municipality that contributes most of the target’s electorate. |
| `flag_mixed_election_date`                                                                            | integer   | Harmonized files: 1 where the predecessors of a target municipality voted on different dates within the year (e.g. one held a by-election), so `election_date` describes only the largest of them; 0 otherwise. Until December 2026 a coding error set it to 0 in every row.                                                                                                                              |
| `cdu_csu`, `spd`, `linke_pds`, `gruene`, `afd`, `piraten`, `fdp`, `die_partei`, `freie_wahler`, `bsw` | numeric   | Vote share for each of the ten major parties, as a proportion of `valid_votes`.                                                                                                                                                                                                                                                                                                                           |
| `other`                                                                                               | numeric   | Combined share of all remaining lists — local voter groups, joint nominations, independents, minor parties. In many small municipalities this is the largest column.                                                                                                                                                                                                                                      |
| `npd_heimat`, `freie_sachsen`, `iii_weg`                                                              | numeric   | Vote shares of NPD / Die Heimat (one party, renamed in 2023, one column), Freie Sachsen and Der III. Weg, as proportions of `valid_votes`, wherever the source reports the party as a list of its own; elsewhere their votes are part of `other`. See below.                                                                                                                                              |
| `seats_*`                                                                                             | numeric   | Council seats won, thirteen columns matching the party columns. Not harmonized; in the harmonized files filled only for the pass-through years — see below.                                                                                                                                                                                                                                               |
| `seats_total`                                                                                         | numeric   | Council size: the seats of the council elected at that election, excluding the mayor; overhang and balancing seats included. Not a party column, so leave it out when summing party seats. Not harmonized; see below.                                                                                                                                                                                     |
| `seats_total_source`                                                                                  | character | Source of `seats_total`: a `source_id` of `data/municipal_elections/metadata/council_seats_sources.csv`. `NA` where `seats_total` is `NA`.                                                                                                                                                                                                                                                                |
| `replaced_0_with_na_*`                                                                                | numeric   | Thirteen flags (1/0) recording zero-to-`NA` recoding — see below.                                                                                                                                                                                                                                                                                                                                         |
| `flag_majority_vote`                                                                                  | integer   | 1 where the council was elected by majority vote (no party shares or seats; `other` = 1), 0 for a list election, `NA` where the source does not say (all states except Thüringen, Rheinland-Pfalz and Baden-Württemberg 1975–1984). Harmonized files: 1 if any predecessor voted by majority. See above.                                                                                                  |

**Far-right parties (`npd_heimat`, `freie_sachsen`, `iii_weg`).** Added
in September 2026, taken out of `other` wherever the source reports the
party as a list of its own; where it does not, their votes stay in
`other`, so `NA` in these columns can also mean that the source does not
name the party. NPD / Die Heimat has results in every state in at least
one election (with seats in 186 rows of `municipal_unharm`); Freie
Sachsen only in Sachsen 2024 (32 Gemeinden, seats in 30 of them); Der
III. Weg in Brandenburg 2024, Nordrhein-Westfalen 2025 and
Rheinland-Pfalz 2019. Two source gaps: the Sachsen-Anhalt Gemeinderat
file for 1994–2019 has no NPD column (2024 has one), and the Saxon files
never name Der III. Weg.

## Zero votes versus no list (`replaced_0_with_na_*`)

Where a source reports exactly 0 votes for one of the thirteen party
columns, `01_municipal_unharm.R` recodes both the vote count and the
vote share from 0 to `NA` and sets the matching
`replaced_0_with_na_<party>` flag to 1.

A reported 0 almost always means the party **fielded no list** in that
municipality, not that it ran and won no votes. A list on the ballot
virtually always attracts at least a few votes; the affected
municipalities are overwhelmingly small (median ~950 valid votes,
concentrated in Rheinland-Pfalz and Baden-Württemberg); and of the
~110,000 flagged cells in `municipal_unharm` only three record a council
seat for the flagged party. Leaving the 0 in place would bias averages
and time trends downward.

How to read a party column:

- **non-`NA` value** — the party ran; the value is its vote share.
- **`NA`** — no result is recorded for the party there. In practice the
  party fielded no list in that municipality, or the source does not
  carry the party at all in that state-year (for example AfD before
  2013, BSW before 2024).

The flag records only **how the source wrote** a missing list, not
whether the party was on the ballot: 1 where the source printed a
literal 0, 0 where it left the cell blank or has no column for the
party. Sources differ. Among the missing cells of carried parties, the
source printed a 0 in all of them in Schleswig-Holstein, in most in
Sachsen-Anhalt, Saarland and Baden-Württemberg, in some years in
Nordrhein-Westfalen, Niedersachsen, Mecklenburg-Vorpommern and Bayern,
and never in Hessen, Rheinland-Pfalz, Brandenburg, Sachsen, Thüringen or
Bremen. So `NA` with flag = 0 is the common case for a party that did
not stand: in Sachsen 2024 the AfD has a result in 259 Gemeinden and is
`NA` with flag 0 in the other 159. Do not read flag = 0 as “not
carried”.

“Party X ran in municipality Y” is thus simply `!is.na(x)`. Do **not**
replace `NA` with 0 before averaging. Note that the underlying sources
do not themselves distinguish “ran and received 0 votes” from “did not
run”, so that distinction cannot be recovered with certainty. The flags
are present in all three municipal files and remain strictly 0/1 after
harmonization, where a flag is 1 if it is 1 for any predecessor. A
harmonized share is `NA` only if no predecessor had a list; where some
did, the share pools them with zero votes for the others, weighted by
voters (see “Party shares of merged municipalities”).

## Council seats (`seats_*`)

Seat counts are the number of council mandates a party won. They are not
harmonized: a population-weighted sum of seats across merged
municipalities is not a real council. The harmonized files carry the
`seats_*` columns, but they are filled only for the years those files
pass through without harmonizing (2021 in `municipal_harm`, 2025 onward
in `municipal_harm_25`) and `NA` for every harmonized year.

Coverage, `NA` elsewhere: Baden-Württemberg 1989–2024, Hessen 1993–2021,
Thüringen 1994–2024, Nordrhein-Westfalen 1994–2025 (kreisfreie Städte
only from 2025), Brandenburg 2003–2024, Rheinland-Pfalz 1984–2019 (party
lists only — the roughly 1,200–1,470 Gemeinden that elect their council
by Mehrheitswahl have no party seats), Sachsen-Anhalt 1994–2019,
Mecklenburg-Vorpommern 2019 and 2024, Saarland 2019, Niedersachsen
2011/2016 (ordinary Gemeinden) and 2021 (the eight kreisfreie Städte —
the two sources are complementary, never a complete year),
Schleswig-Holstein 2018, Bremen 1991–2023, Hamburg 2025, Bayern
1996–2026 and Sachsen 2024. No party seats for Berlin or for Sachsen
before 2024.

Bayern 1996–2020 and Sachsen 2024 were added in December 2026. The
Bayern seats come from the Landesamt’s party table, which covers eight
parties; Die PARTEI and DIE FRANKEN are not in it, so their votes are in
`other` and their seats are not shown. The 2020 seats equal those in the
Landesamt’s report B VII 3-6. The Sachsen seats are the final result
(Stand 1 March 2025).

**Zero seats.** In Bayern 1996–2020 and Sachsen 2024, 0 means that the
party had a list and won no seat, and `NA` that it had no list. Other
sources also print 0 where a party had no list: Schleswig-Holstein 2018,
Nordrhein-Westfalen 1994–2014, Baden-Württemberg 1989–2019, Bayern 2026
and Sachsen-Anhalt 1994–2019. Read a 0 together with the vote share,
which is `NA` without a list.

**Party seats do not sum to council size.** Only the thirteen named
parties have seat columns, while local voter groups, joint nominations
and independents hold a substantial share of German local seats. The row
sum is a lower bound on council size, not the total; `seats_total` below gives the total.

**Council size (`seats_total`).** Added in November 2026. It is the size
of the council elected at that election, excluding the mayor, as the
statistical office reports it: the total where the source prints one,
otherwise the sum of the seats of all lists (Brandenburg 2008 and 2014,
Mecklenburg-Vorpommern 2019 and 2024, Schleswig-Holstein 2023). Overhang
and balancing seats are included (Nordrhein-Westfalen,
Schleswig-Holstein, the Ausgleichssitze of Baden-Württemberg). Sources
differ on seats that stay empty because a list won more seats than it
had candidates: Niedersachsen and Thüringen count them, while
Brandenburg, Sachsen-Anhalt, Sachsen 2024 and the sums of list seats
count only the seats filled. A small council can therefore come out
below its legal size; Sachsen-Anhalt 1994–2004 has 57 councils with
fewer than six seats, and in Sachsen 2024 137 of 418 councils are below
their legal size. Like the party seats, `seats_total` is not harmonized
and is filled in the harmonized files only for their pass-through years.
`seats_total_source` names the source document; the sources are listed
in `data/municipal_elections/metadata/council_seats_sources.csv`, and
`data/municipal_elections/processed/council_seats_total_sources.csv`
keeps every value each source gives. The values come from GERDA's own
raw files and, where those have no total, from a collection of
statistical-office files that Marlon Boehmer compiled and contributed in
November 2026. They supply Bayern 1990–2020, Sachsen 2004–2014 and
several other states and years. Where both give a total they agree,
except in three Gemeinde-elections, where GERDA's file is used: Datteln
2009, Tauberbischofsheim 2019 and Rogätz 2019
(`processed/council_seats_total_disagreements.csv`).

Coverage of `seats_total`: Schleswig-Holstein 1974–1990 (the four
kreisfreie Städte), 2018 and 2023, Niedersachsen 1991–2016 and the eight
kreisfreie Städte plus Hannover in 2021, Nordrhein-Westfalen 1969–1989
and 1994–2025 (kreisfreie Städte from 1999), Hessen 1993–2026,
Rheinland-Pfalz 1994–2019, Baden-Württemberg 1975–2024, Bayern
1990–2026, Saarland 2014 and 2019, Brandenburg 2008–2024,
Mecklenburg-Vorpommern 2014–2024, Sachsen 2004–2014 and 2024,
Sachsen-Anhalt 1994–2024 and Thüringen 1994–2024. In Sachsen-Anhalt,
where 34 codes held two council elections in 2009, each election has its
own value. Sachsen 2004, 2009 and 2014 and Saarland 2014 come from
preliminary results (vorläufige Ergebnisse). Rheinland-Pfalz rows whose
2025 code covers several Gemeinden of the election year are `NA`,
because the StaLA back-cast adds their councils. No council size for the
city-states.

## Every list in Bayern 2020 (`municipal_lists_unharm`)

`municipal_unharm` pools every list without a party column in `other`.
In Bayern these are mostly local voter groups and joint lists, and in
2020 they won 18,263 of the 32,952 council seats.
`municipal_lists_unharm` has one row per list for the council elections
of 15 March 2020 in all 2,056 Gemeinden. It is not harmonized and covers
no other election.

The source is the Landesamt’s report B VII 3-6/G 2020 (final results,
tables 9.1 and 10). Votes are weighted votes, so the lists of a Gemeinde
add up to its valid ballots, apart from rounding.

| Variable | Type | Description |
| :------------------------------ | :-------- | :---------------------------------------------------- |
| `list_nr` | integer | Position of the list within the Gemeinde, as printed. With `ags` and `election_year` it identifies a row. |
| `list_name` | character | Label as printed. Three labels consisted of a private person’s name; they read “Wählergruppe” here. |
| `flag_list_name_replaced` | integer | 1 for these three lists, else 0. |
| `party` | character | Party column of `municipal_unharm` the list belongs to, only where the label is exactly the party’s name. Joint lists (“CSU/Freie Wähler”) and local groups are `other`. Die PARTEI is `die_partei` here, while `municipal_unharm` leaves it in `other` for Bayern. |
| `votes`, `vote_share` | numeric | Weighted votes and their share of the valid ballots. |
| `seats` | numeric | Seats won. |

Shares and seats per party equal `municipal_unharm` in every Gemeinde.
In Amorbach and Oberschwarzach the report prints a few more voters than
`municipal_unharm` (1,869 and 917 instead of 1,865 and 916); the latter
keeps its source’s count.

# County elections

Kreistagswahlen — county council elections, 1948–2026, plus a separate
county-council composition panel.

**Files:** `county_elec_unharm` (86,422 x 600),
`county_elec_harm_21_muni` (52,412 x 612), `county_elec_harm_21_cty`
(2,595 x 609), `county_council_seats` (7,200 x 22) in
`data/county_elections/final/`.

Shared blocks apply, with 588 party columns. Results are reported at
municipality level in most states, so the harmonized data comes in two
shapes: `_muni` keeps the municipality as the unit, `_cty` aggregates to
the county. Baden-Württemberg and Bayern publish at county level and are
harmonized with county crosswalks; the other states use municipality
crosswalks.

| Variable                                                         | Type    | Description                                                                                            |
|:-----------------------------------------------------------------|:--------|:-------------------------------------------------------------------------------------------------------|
| `waehlergruppen`                                                 | numeric | Combined share of local voter groups (Wählergruppen), which win a large share of county council seats. |
| `einzelbewerber`                                                 | numeric | Combined share of independent candidates.                                                              |
| `flag_total_votes_incongruent`                                   | integer | 1 where summed party votes do not match `valid_votes`.                                                 |
| `perc_total_votes_incogruence`                                   | numeric | That discrepancy as a share of `valid_votes` (note the retained misspelling).                          |
| `area_ags`, `population_ags`, `employees_ags`, `pop_density_ags` | numeric | Municipality covariates joined in (`_muni` file), through 2024; later elections take 2024 (`flag_covars_carried_forward`). |
| `area`, `population` | numeric | `_cty` file: county area (km²) and inhabitants for the election year, from `cty_area_pop_emp`; 2025 and 2026 take 31.12.2024 (`flag_covars_carried_forward`). |

**Bayern joint lists.** Most Bavarian joint lists are the Freie Wähler
party running together with its own Kreisverband (“FREIE WÄHLER/Freie
Wähler Kreisverband X e.V.”): in 2026, 56 of 91 joint lists and 8.2 of
the 10.2 % that `gemeinsame_wv` holds. `freie_waehler` counts only lists
that ran alone (4.0 % in 2026), so it understates the Freie Wähler’s
local strength in every year. GENESIS reports joint lists for 1984–2020
only as one sum, which is why they cannot be split by party; 2026, which
comes from the Landesamt XML with every list named, follows the same
rule so the series stays comparable (until September 2026 its joint
lists were credited to the first-named party). The municipal data counts
joint lists in `other`; for the 25 kreisfreie Städte both files agree
exactly on every party.

Niedersachsen’s three-vote system makes the standard formula invalid, so
`invalid_votes` is `NA` there. Hamburg is excluded (its
Bezirksversammlungswahlen are not comparable), as are pre-digital
PDF-only years (Nordrhein-Westfalen 1946–1964 and 1994, Saarland 1974–1979,
Brandenburg 1993/1998).

Rheinland-Pfalz (1964–2019, twelve elections) is the longest series in
the file and covers the 24 Kreistagswahlen plus the Stadtratswahlen of
the 12 kreisfreie Städte. As in the municipal file, RP `valid_votes`
counts valid ballots (the source reports gewichtete Stimmen), so
`invalid_votes = number_voters - valid_votes` is a true invalid-ballot
count there; the whole RP series is delivered on 2025 boundaries. Four
2009 Gemeinden in Kreis Trier-Saarburg report 1–9 more valid ballots
than voters (a Briefwahl allocation artefact); their counts are kept as
published and only `invalid_votes` is blanked. Two rows have
`number_voters > eligible_voters` (Börfink 1969, Urbar 1989) and are
left as recorded.

2024 (9 June) adds the Kreistage and the Stadträte of the 12 kreisfreie
Städte from the Landeswahlleiter's results app, one row per Gemeinde (2,301).
The app books postal votes on the Gemeinden, and their rows add up exactly to
each Kreis's result. Party shares are gewichtete Stimmen over valid ballots,
as in the StaLA series. Against the printed final result, the valid ballots,
every list's votes and all 1,672 seats agree; the app, partly updated after
printing, has 276 fewer eligible voters (Alzey-Worms, Bad Dürkheim, Kusel) and
26 fewer voters (Bad Dürkheim). GERDA keeps the app's figures. In eight
Gemeinden the app's electorate is far below that of the same day's municipal
elections (mostly printed equal to the voters); `eligible_voters` and
`turnout` are `NA` there (list with evidence in
`data/municipal_elections/metadata/rlp_2024_withheld_counts.csv`), and so are
the 2024 electorate and turnout of the eight Kreise that contain them in
`county_elec_harm_21_cty`. As in the StaLA rows, a list without votes in a
Gemeinde is `NA`, not 0.

**Nordrhein-Westfalen, Schleswig-Holstein and Baden-Württemberg before
1990 (December 2026).** Transcribed from the same volumes as the
municipal rows of these years (see “Municipal elections”); codes and
names are those of the election year. The harmonized files hold
Schleswig-Holstein 1990 like any election of 1990, but none of the
earlier years.

- Nordrhein-Westfalen 1969, 1975, 1979, 1984 and 1989: one row per Kreis
  (Kreistag) and per kreisfreie Stadt (Stadtrat), 90 rows in 1969 and 54
  in the later years. This is the unit of 2025, not the Gemeinde rows of
  1999–2020. The Stadtrat rows are the same elections as in
  `municipal_unharm`. The volume gives no code for three Kreise of 1969
  (Düsseldorf-Mettmann, Rees, Iserlohn), whose Gemeinden carry two Kreis
  prefixes; each takes the prefix most of its Gemeinden carry (05132000,
  05138000, 05835000). `invalid_votes` is `NA` in 1969, when the volume
  does not print it. Ten of the 1969 Kreistage and the councils of
  Krefeld and Witten were elected on 23 March 1969 or 15 March 1970
  rather than on 9 November 1969
  (`data/municipal_elections/metadata/nrw_1969_other_election_days.csv`).
- Schleswig-Holstein 1974, 1978, 1982, 1986 and 1990: the Kreiswahl
  result in each kreisangehörige Gemeinde, plus the council results of
  the four kreisfreie Städte, the same layout as from 1998.
- Baden-Württemberg 1984: one row per Landkreis, as from 1994. As in the
  later years, `valid_votes` counts individual votes and `invalid_votes`
  invalid ballots. The volume also prints the Wahlkreise; they add up to
  the Landkreis rows.

**Brandenburg postal votes are modelled, not observed, for
municipalities inside an Amt.** Brandenburg pools postal ballots into
districts that carry no municipality code (3–10% of valid votes,
depending on year), so they are distributed back over the pool’s member
municipalities rather than dropped; without this, turnout for those
Gemeinden would be Urnenwahl-only and understated. The quality of that
distribution differs sharply by year, and analyses sensitive to it
should treat the two groups differently:

- **2014, 2019, 2024**: the pool is a single Amt and the weight is each
  Gemeinde’s count of Wahlschein holders (`Wahlberechtigte A2`) — the
  same key the federal pipeline uses for joint Briefwahlbezirke.
- **2003, 2008**: no Wahlschein counts exist and the pooled districts
  identify only the Landkreis, so a Kreis-wide pool (6.9% and 9.6% of
  valid votes) is spread by eligible-voter share. This assumes postal
  voters are distributed and vote alike across an entire Kreis.

Set `bb_postal_allocation` in `01_county_elec_unharm.R` to `"amt"` to
allocate only 2014–2024, or `"none"` to drop pooled postal votes
entirely, and re-run stages 1–2. See `docs/data_pipeline.md` §8.

## County council seats (`county_council_seats`)

Seat distributions in county councils (Kreistage) and the councils of
kreisfreie Städte, as a **yearly panel** covering 2008–2025 (400
counties x 18 years). This is a council-composition panel, not an
election table: a county’s seat distribution is repeated every year
until the next election changes it.

| Variable                                                                                                        | Type      | Description                                                                                                                                                                                                                                                     |
|:----------------------------------------------------------------------------------------------------------------|:----------|:----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `county`                                                                                                        | character | County identifier (5-digit), matching `county` in `county_elec_unharm`.                                                                                                                                                                                         |
| `county_name`                                                                                                   | character | Name of the county or kreisfreie Stadt.                                                                                                                                                                                                                         |
| `county_type`                                                                                                   | character | `"Landkreis"` or `"kreisfreie Stadt"`.                                                                                                                                                                                                                          |
| `state`, `state_name`                                                                                           | character | State identifier and name.                                                                                                                                                                                                                                      |
| `year`                                                                                                          | integer   | Calendar year (2008–2025).                                                                                                                                                                                                                                      |
| `government_party`                                                                                              | character | Party of the county executive (Landrat / Oberbürgermeister); `"parteilos"` = independent. Inferred from the source column `Regierungspartei`, whose exact interpretation is not documented upstream. `NA` for 2023–2025, as the newer sources do not report it. |
| `seats_total`                                                                                                   | integer   | Total council size. `NA` where the source left it blank (39 rows).                                                                                                                                                                                              |
| `seats_spd`, `seats_cdu_csu`, `seats_fdp`, `seats_gruene`, `seats_freie_wahler`, `seats_linke_pds`, `seats_afd` | integer   | Seats won by each major party. Blank in source = 0 seats.                                                                                                                                                                                                       |
| `seats_regional`                                                                                                | integer   | Seats won by regional parties (e.g. SSW). Not comparable across the 2022/2023 boundary — see below.                                                                                                                                                             |
| `seats_other`                                                                                                   | integer   | Seats won by all remaining parties combined. Not comparable across that boundary either.                                                                                                                                                                        |
| `seats_local_other`                                                                                             | integer   | `seats_freie_wahler + seats_regional + seats_other`: everything not held by the six major parties. Defined identically in all years, so this is the column to use for time series.                                                                              |
| `flag_seats_total_incongruent`                                                                                  | logical   | `TRUE` where `seats_total` does not equal the sum of the nine party columns (8 rows). Source discrepancies are kept as recorded.                                                                                                                                |
| `comment`                                                                                                       | character | Free-text note from the source.                                                                                                                                                                                                                                 |
| `source`                                                                                                        | character | Source URL(s) for the row.                                                                                                                                                                                                                                      |
| `last_checked`                                                                                                  | Date      | Date the source entry was last verified.                                                                                                                                                                                                                        |

**The three-way split of non-major-party seats is not comparable over
time.** The hand-compiled 2008–2022 rows often folded Freie Wähler and
local voter groups into `seats_regional`, whereas the parsed 2023–2025
rows assign Freie Wähler to `seats_freie_wahler`, local groups to
`seats_other`, and reserve `seats_regional` for genuine regional
parties. Landkreis Böblingen, for example, shows `seats_regional` 26 and
`seats_freie_wahler` 0 in 2019, then 0 and 24 in 2024, with no real
change in who won the seats. The six major-party columns are consistent
throughout; for anything involving the rest, use `seats_local_other`.

**Boundaries.** The panel uses one fixed set of ~400 current county
codes for every year. Counties created by a reform inside the window
(Städteregion Aachen 2009, the eight Mecklenburg-Vorpommern counties of
2011, merged Landkreis Göttingen 2016) are empty before they existed
rather than backfilled, and the councils those reforms abolished are not
included.

# European elections

European Parliament elections, 2009–2024, at municipality level. Vote
shares are proportions of **`valid_votes`**, as in the state and
municipal files. Releases before September 2026 used `number_voters`;
multiply such an older share by `number_voters / valid_votes` to convert
it.

**Files:** `european_muni_unharm` (44,863 x 89), `european_muni_harm`
(43,150 x 92), and `european_muni_unharm_proportional` and
`european_muni_harm_proportional` (an older rule for shared mail-in
votes, below) in `data/european_elections/final/`.

Shared blocks apply, with 71 party columns.

| Variable                            | Type    | Description                                                                                                                                                                                      |
|:------------------------------------|:--------|:-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `voters_wo_sperrvermerk`            | numeric | Eligible voters without Sperrvermerk (A1).                                                                                                                                                       |
| `voters_w_sperrvermerk`             | numeric | Eligible voters with Sperrvermerk (A2) — EU citizens.                                                                                                                                            |
| `voters_par24_2`                    | numeric | Voters registered under § 24(2) EuWO (A3) — Germans abroad.                                                                                                                                      |
| `voters_w_wahlschein`               | numeric | Voters with a Wahlschein (absentee ballot certificate, B1).                                                                                                                                      |
| `flag_turnout_above_1`              | integer | 1 where turnout exceeded 1 before capping (allocated mail-in voters can exceed a small municipality’s electorate).                                                                               |
| `flag_low_polling_cards` | integer | 1 for a member of a joint mail-in district whose polling-card holders (A2 + A3) per eligible voter are under a quarter of the district's rate, so its allocated mail-in votes and turnout may be too low. In the harmonized file 1 if any predecessor is. |
| `flag_aggregated`, `n_predecessors` | integer | Harmonization bookkeeping — see the shared block.                                                                                                                                                |
| `flag_pooled`                       | integer | 2024: 1 for a Gemeinde the source counts inside a neighbour (`NA` counts and shares) and for the neighbour whose counts include it; 0 otherwise. In the harmonized file 1 if any predecessor is. |

Zero handling here follows the *zero preserved* pattern: a 0 means the
source reported no votes, and parties that did not run in a given year
are also 0. The pooled Gemeinden of 2024 (below) are the exception:
their shares are `NA`.

Berlin appears as 14 Bezirke rows per year in the unharmonized file and
as a single row (AGS `11000000`) in the harmonized one. Mail-in votes from shared districts are allocated within each `(county, BWBez)`
group by the municipality's share of the group's polling-card holders (A2 + A3),
as in the federal data. Releases before December 2026 used eligible voters; in a
test on 2024 municipalities with their own mail-in district, grouped into
pseudo-districts, that put municipal valid votes off by 4.3% on average, against
0.6% with polling cards (GitHub issue #12). A pool without any polling-card
holders (1 of 912 in 2009) falls back to eligible voters. The change moves turnout in member
municipalities by about 3 points on average and leaves turnout above 1 in 3
municipality-years instead of 95. In Niedersachsen most of these are
Samtgemeinde-level Briefwahl districts. Releases before September 2026
dropped them, losing 48,000–163,000 valid votes per election
(Niedersachsen turnout 2024: 61.5% instead of 64.1%), and also dropped
the gemeindefreie Bezirke Lohheide (`03351501`) and Osterheide
(`03358501`). A joint mail-in district is shared with every municipality
of its group, including a lead municipality that also has postal
districts of its own (some Verwaltungsgemeinschaften in Thüringen);
earlier releases gave it to the other members only, which pushed some of
them above 100% turnout.

Crosswalk years: 2009, 2014 and 2019 use the crosswalk of their own
year. 2024 is mapped back from the Gemeinden as they stood on election
day: each 2021 Gemeinde is assigned to the 2024 Gemeinde that contained
it, and a merged 2024 result is split over its 2021 members by 2021
population, so those members share one set of vote shares. Until
September 2026, 2024 went through the 2020 crosswalk, which left 25
Gemeinden merged after 2021 without a 2024 row and their votes under the
surviving code.

**Gemeinden counted inside a neighbour (2024).** From 2024 the source
merges the ballot districts of very small Gemeinden into a neighbour’s
(§ 61 EuWO). These 133 Gemeinden (Schleswig-Holstein 32, Rheinland-Pfalz
93, Thüringen 8) have no result of their own: they are rows with `NA`
counts and shares, and they and their 102 receivers carry
`flag_pooled = 1`. Earlier releases dropped them. For Dierfeld
(Rheinland-Pfalz) the source shows only an all-zero row and names no
receiver; the federal Leitbands of 2021 and 2025 count it in
Manderscheid, which is therefore its receiver here too.

Each state’s eligible voters, voters, valid and invalid votes add up
exactly to the ballot-district source file, and party shares sum to
exactly 1 in every row that has a result. Allocated voter counts are
whole numbers. Allocated party votes (below) are not rounded, so in
municipalities that receive shared mail-in votes `share * valid_votes`
is not a whole number.

**Mail-in allocation: raked default and `_proportional` files.** As in
the federal files, the default files split a shared mail-in district’s
party votes among its member municipalities by raking since December
2026: each member keeps its allocated valid votes, and its party votes
are fitted by iterative proportional fitting to both its valid votes and
the district’s party votes, starting from its in-person party shares
shrunk toward the district’s with a weight of 300 votes.
`european_muni_unharm_proportional` and
`european_muni_harm_proportional` keep the rule of earlier releases:
every member gets the pool’s party proportions. Both versions have the
same rows and columns. In the 2024 pseudo-district test, raking lowers
the mean absolute error of main-party shares from 0.55 to 0.41
percentage points. Compared with the `_proportional` files, party shares
of changed municipalities move by 0.10 (2009) to 0.26 (2024) points on
average, and by more than 1 point in 5% (2009) to 15% (2024) of
municipalities. The `_proportional` files are built by running both
European scripts with `GERDA_MAILIN_METHOD=proportional`; checks are in
`code/checks/checks_mailin_issue12.R`.

# Mayoral elections

Direct elections of municipal mayors (Bürgermeister /
Oberbürgermeister), 1945–2026, covering 13 states. Head-of-county
elections are published separately — see the Landrat section.

**Files:** `mayoral_unharm` (62,886 x 19), `mayoral_harm` (57,965 x 29),
`mayoral_candidates` (123,165 x 49), `mayor_panel` (48,727 x 36),
`mayor_panel_harm` (48,695 x 37), `mayor_panel_annual` (249,351 x 32),
`mayor_panel_annual_harm` (249,121 x 33) in
`data/mayoral_elections/final/`.

Hessen is a complete series from the introduction of direct mayoral
elections in 1993 (HSL historical file, obtained on request). The
statistical office redacts candidate names there. Names 1993–2012 come
from Hessami (2018, *Review of Economics and Statistics* 100(1);
replication data doi:10.7910/DVN/FZWOMK, CC0): the elected person is
named in the published files, losing candidates only in the restricted
twin. Later names come from the published B VII m snapshots and the 2026
hessenschau results (2017–2026), plus 11 winners of 2013. The HSL’s
October 2026 web table adds the elections of June–September 2026 and
others the workbook lacks. A municipal votemanager supplement adds 60
further rounds and replaces all 15 remaining 2026 hessenschau
percentage-only rounds with full counts. Newly collected non-winner
names are restricted; elected names and opaque runoff links remain in
the public input. Hessen single-candidate elections are Ja/Nein votes:
the candidate’s votes can legitimately fall short of `valid_votes`,
whose count includes the Nein votes. Two such votes failed (Driedorf
2016, Morschen 2022) and have no winner.

Brandenburg covers 1993–2026. The **hauptamtliche** Bürgermeister and
Oberbürgermeister of the amtsfreie Gemeinden/Städte and the four
kreisfreie Städte come from the Landeswahlleiter’s workbook (2010–2026,
obtained on request; the source states that digital transmission by the
Gemeinden only became compulsory in 2014, so 2010–2013 makes no claim to
completeness), the Gemeinden’s result reports in the Landeswahlleiter’s
archive (2004–2013) and the Landeswahlleiter’s old result pages as
archived by the Internet Archive (2001–2017). The Statistische Berichte
B VII 3-6 of the Landesbetrieb für Datenverarbeitung und Statistik
Brandenburg (1993–2003) and the Amt für Statistik Berlin-Brandenburg
(2008–2024) add the hauptamtliche elections of 1993–2008 and the
**ehrenamtliche** Bürgermeister of the amtsangehörige Gemeinden elected
on the general election days 1998–2024; most of these are winner-only,
and the 1993 figures are the reports’ preliminary results (the Amt für
Statistik holds no final result). The Amt für Statistik permits their
use with this source citation. Unusually, the workbook’s results are
back-cast onto the **current** municipal boundaries (Gebietsstand
01.01.2026), so these `mayoral_unharm` rows do not sit on election-year
boundaries; rows from the other sources keep the AGS of the election or
report year. Losing candidates are named only in the restricted twin.
Brandenburg single-candidate elections are Ja/Nein votes, as in Hessen.

Rheinland-Pfalz adds the **ehrenamtliche Ortsbürgermeister** elected on 9
June 2024 and in the runoffs of 23 June 2024 (`office_type`
"Ehrenamtliche(r) Bürgermeister\*in"), from the Landeswahlleiter's results
app: 1,713 Gemeinden, 34 of them with a runoff, every Wahlvorschlag with its
votes. No candidate is named, the elected included, in the public files or
the restricted twin, so these elections do not enter `mayor_panel`. Local
lists appear by type only (Einzelbewerber, Wählergruppe, gemeinsamer
Wahlvorschlag), because their names often name a person. Single-candidate
elections are Ja/Nein votes. 23 single candidates were rejected and 10 first
rounds without a majority have no runoff in the app; these 33 elections carry
`flag_decisive_round_missing` and seat nobody. In Trimport the app marks the
wrong candidate as elected; GERDA seats the candidate with 72.4 %, as the
official notice of the result does. Not included: 532 Gemeinden without a
candidate (the council elects), 13 whose result the app does not show, and two
results of 5 votes without a Wahlvorschlag. The electorate of the five
Gemeinden of VG Dierdorf is `NA` (the app prints twice the Kreistag count).
The hauptamtliche mayors of Rheinland-Pfalz come from the StaLA's
Direktwahlen workbook, as before.

Nordrhein-Westfalen covers 1999--2025. The IT.NRW workbooks start in 2009;
the Bürgermeister-, Oberbürgermeister- and Landratswahlen of 12 September 1999
and 26 September 2004 (runoffs two weeks later) and the by-elections of
2000--2003 come from the final reports of the Landesamt für Datenverarbeitung
und Statistik (Kommunalwahlen 1999 and 2004, Heft 3), transcribed by Hanno
Hilbig and checked against the reports. The Bürgermeister rows are winner-only:
the elected person's party and share in each round, no counts, no names and
`n_candidates` `NA`. The Oberbürgermeister and Landrat rows have each round's
counts and its leader, without names. The reports' joint category for both,
"Wählergruppe/Einzelbewerber", carries the label of the IT.NRW workbooks,
"Wählergr./Einzelbew.". Vlotho's by-election of 2003 is a runoff-only
row, since the report prints no first-round date. Without names, these
elections do not enter the mayor panel.

Baden-Württemberg combines the Statistisches Landesamt's report B VII 3-j/25
(the most recent election in each Gemeinde up to 31.12.2024; winner only,
without party) with the full results of the Gemeinden's Komm.ONE and
votemanager pages, which replace the report's rows wherever they hold the
decisive round. Elections from 18 January 2026 on come from the Gemeinden's new
Komm.ONE result pages: 135 decided elections up to 13 December 2026 (158
rounds; 25 of them the "vorläufiges Endergebnis" with every district counted).
Three first rounds without a majority whose runoff was not yet published, and
pages showing interim counts, are left out. Write-in votes count in
`valid_votes` but get no candidate row, and losing candidates of these pages
are named only in the restricted twin. Twelve rounds that the report
misdates (dates that are not Sundays: three are the "Stand" stamp of the
Gemeinde's result page, three have the wrong year or month) carry the date of
the Gemeinde's notice or result page
(`data/mayoral_elections/metadata/bw_municipal_date_corrections.csv`); the
report's 2019 row for Feldberg (Schwarzwald) is the Neuwahl of 27 January,
not the first round of 13 January.

Niedersachsen's Oberbürgermeisterwahlen of 13 September 2026 come from the
preliminary result of the Landesamt für Statistik ("Vorläufiges Ergebnis", as
in the earlier years), their runoffs of 27 September from the cities' result
pages. Only the elected persons are named; the losing candidates are named in
the restricted twin only. The Bürgermeister and Samtgemeindebürgermeister
elections of that day are not yet included.

Sachsen's Bürgermeisteratlas of the Statistisches Landesamt ends in 2025. Seven
Oberbürgermeisterwahlen of 2026, two of them with a second Wahlgang, come from
the cities' own result documents; only the elected person is named.
Aue-Bad Schlema's reports print no Wahlvorschläge, so its candidates have no
party. Dippoldiswalde's election of 10 May 2026 is missing.

## Election level (`mayoral_unharm` / `mayoral_harm`)

One row per municipality, election and round.

| Variable           | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         |
|:-------------------|:----------|:--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `election_type`    | character | `Bürgermeisterwahl`, `Oberbürgermeisterwahl`, `VG-Bürgermeisterwahl` (Verbandsgemeinde), or `SG-Bürgermeisterwahl` (Samtgemeinde).                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| `round`            | character | `"hauptwahl"` (first round) or `"stichwahl"` (runoff).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| `winner_party`     | character | Party or nominating list of the winner. This is the formal Wahlvorschlagsträger, **not** the winner’s party membership: candidates affiliated with a party frequently run as Einzelbewerber in local elections and are recorded with a blank party. Do not “correct” these against secondary sources.                                                                                                                                                                                                                                                               |
| `party_family`     | character | Party family of `winner_party` (the round’s winner, or the leader of a Hauptwahl that went to a runoff), as `candidate_party_family` below. Also in `mayoral_harm` and `landrat_unharm`.                                                                                                                                                                                                                                                                                                                                                                            |
| `winner_votes`     | numeric   | Votes for the winner. In a Hauptwahl that went to a runoff, `winner_party`, `party_family`, `winner_votes` and `winner_voteshare` describe the round’s leader, who was not elected in that round (all states; Niedersachsen, Hessen and Baden-Württemberg are filled from `mayoral_candidates`, Landrat rows of Niedersachsen and Hessen from `landrat_candidates`). `NA` where the source reports shares only, where the winner was not the first-listed Wahlvorschlag in a winner-only source, or where a winner-only source names only the person elected later. |
| `winner_voteshare` | numeric   | Winner’s share of valid votes (0–1).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| `flag_superseded`  | logical   | `TRUE` for a round that did not seat a mayor and was superseded by a later valid round: either annulled (`Wahlart` contains “ungültig”), or a Hauptwahl without an absolute majority that was not resolved by a runoff and was followed by a repeat Hauptwahl within 250 days. Duly-won Hauptwahlen that merely preceded a later by-election are **not** flagged. Rows are kept, not dropped — filter `== FALSE` for decisive rounds only. Also `TRUE` for the annulled Obersontheim rounds of March 2021 (BW). `FALSE` elsewhere.                                  |

`mayoral_harm` adds the harmonization block plus `flag_pre_1990`,
`flag_aggregated`, `flag_turnout_above_1`, `flag_voteshare_above_1` and
`flag_pct_only` (the last marking rows whose source gives percentages
only, so absolute counts are `NA`).

## Candidate level (`mayoral_candidates`)

One row per candidate per election cycle, wide across rounds: Hauptwahl
results carry the `_hw` suffix and Stichwahl results the `_sw` suffix.

| Variable                                                                               | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
|:---------------------------------------------------------------------------------------|:----------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `election_date`, `election_date_sw`                                                    | Date      | Hauptwahl and Stichwahl dates. `election_date_sw` is `NA` without a runoff.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `has_stichwahl`                                                                        | logical   | Whether the cycle went to a runoff.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `turnout`, `turnout_sw`                                                                | numeric   | Turnout in each round.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `candidate_name`, `candidate_last_name`, `candidate_first_name`                        | character | Candidate name. New non-winner names from the municipal votemanager/archive supplement are restricted. `candidate_name` keeps the source string; the last/first parts have academic titles removed. `NA` for losing candidates in Bayern, Sachsen-Anhalt and Thüringen, whose names are kept in the restricted twin only. `NA` also for every Bayern row before 2026: the printed *Bürgermeisterverzeichnisse* and the candidate lists of the Bayerisches Landesamt für Statistik name the winners, but the Landesamt declined permission to redistribute their names, birth years and professions (16.10.2026), so they are in the restricted twin only. The Bayern winners of 2026 are named from the Landesamt’s *Mandatsträger* file. `NA` also for every losing candidate of a 2026 election and of Gifhorn’s Landratswahl of 2025: where a source names them (Schleswig-Holstein, Hessen, Mecklenburg-Vorpommern, Niedersachsen, Baden-Württemberg), they are named in the restricted twin only. Releases before December 2026 named the 2026 losing candidates of Schleswig-Holstein, Hessen and Mecklenburg-Vorpommern. |
| `candidate_party`                                                                      | character | Nominating list — as with `winner_party`, the formal Wahlvorschlagsträger.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| `candidate_party_family`                                                               | character | Party family of `candidate_party` (`code/shared/party_family.R`): `cdu_csu`, `spd`, `gruene`, `linke_pds`, `fdp`, `afd`; `fw_wg` (FREIE WÄHLER or any local Wählergruppe; not the council files’ `freie_wahler`, the party alone); `independent` (Einzelbewerber, parteilos, an own-name label, Sachsen-Anhalt’s blank label); `other` (another party); `joint_list` (two or more of these); `NA` without a label (Baden-Württemberg) or for a category mixing families. Also in `landrat_candidates`.                                                                                                                                                                                                                                    |
| `candidate_votes_hw`, `candidate_voteshare_hw`, `candidate_rank_hw`, `n_candidates_hw` | numeric   | Hauptwahl votes, share, rank (1 = most votes), and field size.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `candidate_votes_sw`, `candidate_voteshare_sw`, `candidate_rank_sw`, `n_candidates_sw` | numeric   | The same for the Stichwahl; `NA` for candidates not in the runoff.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| `is_winner`                                                                            | logical   | Whether this candidate won the cycle (outright in the Hauptwahl or in the runoff). Use this rather than max votes — in winner-only sources the winner is flagged directly.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| `flag_superseded`                                                                      | logical   | As in `mayoral_unharm`, made constant within each `(ags, election_date, election_type)`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
| `flag_decisive_round_missing`                                                          | logical   | The cycle has no seated winner in the available records: an unresolved first round, failed vote, declined election or annulled cycle. `is_winner` is `NA` for every candidate. Includes Obersontheim March 2021 and Schwanau May 2022.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `candidate_birth_year`, `candidate_profession`                                         | num/chr   | Available for some states only. Bayern: birth year of the 2026 winners only (*Mandatsträger* file); the register birth years and professions are in the restricted twin only.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             |
| `office_type`                                                                          | character | Office type; Bayern, Saarland, Brandenburg and Rheinland-Pfalz (ehrenamtliche Ortsbürgermeister 2024).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |

**Predicted candidate characteristics.** Gender and name-origin fields
are *estimates from names*, not verified attributes, and should be
described as such in any published analysis.

| Variable                                                                                                                       | Type      | Description                                                                                                   |
|:-------------------------------------------------------------------------------------------------------------------------------|:----------|:--------------------------------------------------------------------------------------------------------------|
| `candidate_gender`                                                                                                             | character | `"m"` or `"w"`.                                                                                               |
| `candidate_gender_source`                                                                                                      | character | `"raw"` (from the election authority) or `"predicted"`.                                                       |
| `candidate_gender_method`                                                                                                      | character | `raw`, `full_de`, `full_global`, `hyphen_first_de`, `hyphen_first_global`, `accent_norm_global`, or `manual`. |
| `candidate_gender_prob`                                                                                                        | numeric   | Confidence, 0–1: 1.0 raw, 0.99 `full_de`/`manual`, 0.95 `hyphen_first_de`, 0.90 global.                       |
| `candidate_name_origin`                                                                                                        | character | `"german"`, `"turkish"`, `"arabic"`, `"eastern_european"`, `"southern_european"`.                             |
| `candidate_name_origin_conf`                                                                                                   | numeric   | Confidence, 0.50–0.95.                                                                                        |
| `candidate_name_origin_method`                                                                                                 | character | `"combined"`, `"surname_match"`, `"firstname_match"`, `"surname_pattern"`, `"default"`.                       |
| `candidate_migration_bg`                                                                                                       | integer   | 0 = German-origin name, 1 = likely non-German origin.                                                         |
| `candidate_migration_bg_prob`                                                                                                  | numeric   | Probability of migration background, 0–1.                                                                     |
| `candidate_local_surname`, `candidate_surname_county_share`, `candidate_surname_n_counties`, `candidate_surname_overrep_ratio` | num/int   | **Placeholders, all `NA`.** Surname-rootedness measures awaiting telephone directory data.                    |

Gender classification uses the Python `gender-guesser` package; raw
gender from Rheinland-Pfalz, Saarland and Baden-Württemberg takes
precedence over prediction. Cross-validation against raw data: 99.79%
accuracy for Rheinland-Pfalz, 100% for Saarland. Of 107,457 candidate
rows, 24,447 carry a name and 22,905 a gender — the remainder are states
that do not publish losing candidates’ names. Bayern winners before 2026
carry a gender predicted from the given name in the LfStat registers,
although that name is not published (LfStat, 16.10.2026); their
name-origin and migration-background fields are `NA`.

## Mayor panels

`mayor_panel` has one row per person per election (48,727 rows, 23,500
distinct mayors, 1945–2026); `mayor_panel_annual` expands this to one
row per person per year (249,351 rows), forward-filling the term. The
`_harm` variants add `ags_21` and map to 2021 boundaries (48,695 and
249,121 rows). Everything “within the municipality” follows a
municipality across Kreisreform renumberings of its code (Sachsen-Anhalt
2007, Sachsen 2008): the mayor keeps one `person_id` and the term count
continues.

| Variable                           | Type      | Description                                                                                                                                                                                                                                                                |
|:-----------------------------------|:----------|:---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `person_id`                        | character | Unique mayor identifier (e.g. `p_09_00001` for Bayern), linking a person’s terms, also across a merger where the same name wins in the merged municipality within 15 years.                                                                                                |
| `term_number`                      | integer   | Sequential term within (person, municipality), starting at 1; a merger starts a new municipality, a renumbering does not.                                                                                                                                                  |
| `consecutive_terms`                | integer   | Consecutive terms, resetting after a gap of more than one cycle.                                                                                                                                                                                                           |
| `winner_party`, `winner_voteshare` | chr/num   | Party and vote share in the decisive round.                                                                                                                                                                                                                                |
| `party_family`                     | character | Party family of `winner_party`, as `candidate_party_family`. Also in `mayor_panel_annual`.                                                                                                                                                                                 |
| `winning_margin`                   | numeric   | Vote-share gap between winner and runner-up.                                                                                                                                                                                                                               |
| `margin_change`                    | numeric   | Change in that margin since the previous election.                                                                                                                                                                                                                         |
| `n_candidates`                     | numeric   | Size of the candidate field.                                                                                                                                                                                                                                               |
| `is_incumbent`                     | integer   | 1 where `term_number >= 2`.                                                                                                                                                                                                                                                |
| `was_predecessor_mayor`            | integer   | 1 if this person was mayor of a Gemeinde that merged into this municipality; not counted in `term_number`.                                                                                                                                                                 |
| `next_runs_again`                  | integer   | 1 if this person wins the next election, 0 if someone else does, `NA` if there is no subsequent election or one whose winner is not in the panel lies in a year in between (likewise for `party_switch` and `margin_change`).                                              |
| `party_switch`                     | integer   | 1 where the winner’s party family differs from the previous winner’s, 0 where they share one (a joint list shares each member’s family; two minor parties compare as parties). Since 19.10.2026; it compared labels before, so successive local lists counted as switches. |
| `is_new_party_mayor`               | integer   | 1 where none of the winner’s party families has won in this municipality before.                                                                                                                                                                                           |
| `tenure_start`                     | numeric   | Year of the person’s first election in this municipality.                                                                                                                                                                                                                  |
| `years_in_office`                  | numeric   | `election_year - tenure_start`.                                                                                                                                                                                                                                            |
| `term_start_date`                  | Date      | Date of first taking office (Bayern: Amtsantritt; elsewhere the first election date).                                                                                                                                                                                      |
| `n_terms`, `total_tenure_years`    | int/num   | Total terms observed, and the year span from first to last election.                                                                                                                                                                                                       |
| `has_margin_variation`             | logical   | Whether the winning margin varies across this person’s terms — useful for judging fixed-effects feasibility.                                                                                                                                                               |

`mayor_panel_annual` replaces the term-summary columns with
position-in-cycle measures:

| Variable                 | Type    | Description                                                                                     |
|:-------------------------|:--------|:------------------------------------------------------------------------------------------------|
| `year`                   | integer | Calendar year.                                                                                  |
| `years_since_election`   | numeric | `year - election_year`.                                                                         |
| `years_to_next_election` | numeric | Years until the next election (`NA` if unknown).                                                |
| `electoral_cycle_pos`    | numeric | Position in the cycle, from 0 in the election year to just under 1 in the year before the next. |

A term runs to the year before the next election of the municipality,
named or not. It ends earlier when the municipality ceases to exist (a
merger), and at the longest term the law allows (plus one year) where
the source lacks an election that must have been held; in Thüringen six
years after a pre-2020 election with no later one in any source. A year
without a row has no known mayor.

Both panels carry the same predicted-characteristics columns as
`mayoral_candidates`, constant within a term.

# Landrat elections

Direct elections of county executives (Landrat / Landrätin, plus the
heads of Städteregion Aachen and Regionalverband Saarbrücken),
1945–2026, 11 states, 263 counties. Published separately from mayoral
elections.

**Files:** `landrat_unharm` (2,313 x 19), `landrat_candidates` (5,566 x
35) in `data/landrat_elections/final/`. Hessen covers all 21 Landkreise
from 1993 onward (HSL historical file).

Columns are identical to the corresponding mayoral files —
`landrat_unharm` matches `mayoral_unharm` minus `flag_superseded` (which
is Bayern-mayoral only), and `landrat_candidates` matches
`mayoral_candidates` minus `flag_superseded` and the
predicted-characteristics block. Both carry
`flag_decisive_round_missing` and `flag_elected_by_council` (below).
`election_type` is `Landratswahl` throughout, and `ags` is the county’s
8-digit code.

**Brandenburg Landräte elected by the Kreistag.** In Brandenburg the
voters elect a Landrat only with more than half of the valid votes, and
that majority must amount to at least 15 % of the eligible voters (§ 72
Abs. 2 BbgKWahlG, applied to the Landrat by § 83). The same test applies
in the runoff; if the runoff leader misses it, the voters have elected
nobody and the Kreistag elects the Landrat.

| Variable                      | Type    | Description                                                                                                                                                                                                                                                                                                                                                                                                                   |
|:------------------------------|:--------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `flag_decisive_round_missing` | logical | `TRUE` on every row of a cycle whose decisive round is not in the data; in `landrat_candidates`, `is_winner` is `NA` for every candidate of such a cycle (none of them is named), and in `landrat_unharm` the Hauptwahl row keeps its round leader. Currently `FALSE` everywhere: the five Sachsen-Anhalt runoffs of 6 May 2007, flagged from October to November 2026, now come from the annex of the StaLA registers B VII 702. |
| `flag_elected_by_council`     | logical | `TRUE` on every row of a Brandenburg cycle whose decisive round missed the majority-plus-15 % rule, so the Kreistag elected the Landrat. In `landrat_candidates`, `is_winner` is `NA` for every candidate of such a cycle; in `landrat_unharm`, `winner_party`, `winner_votes` and `winner_voteshare` are `NA` on the failed Stichwahl row, while the Hauptwahl row keeps its round leader as usual. `FALSE` everywhere else. |

Brandenburg is covered from its first direct elections (10 January 2010)
onward. Twelve cycles are flagged, 9 of them among the 14 first direct
elections of 2010–2016; in each the runoff leader polled between 11.2 %
and 14.9 % of the electorate. The Kreistag then chose the runoff leader
nine times (twice by lot, Barnim 2010 and Ostprignitz-Ruppin 2018), the
runoff loser twice (Elbe-Elster and Spree-Neiße 2010) and, in Uckermark
2010, Dietmar Schulze, who had not stood. Because it is not bound to the
ballot, its choice is not recorded as a ballot winner;
`data/landrat_elections/final/README.md` lists all twelve. Filter
`flag_elected_by_council == FALSE` for Landräte chosen by the voters.

Nordrhein-Westfalen's Landratswahlen of 1999 and 2004 and the by-elections of
2002 and 2003 come from the final reports of the Landesamt für
Datenverarbeitung und Statistik, as described in the mayoral section: each
round's counts and its leader, without names.

Niedersachsen's Landratswahlen and the Region Hannover's election of its
Regionspräsident of 13 September 2026 come from the preliminary result of the
Landesamt für Statistik, their runoffs of 27 September and Gifhorn's election
of 26 October 2025 from the Landkreise's result pages. The Region Hannover's
runoff has shares only: its report prints no counts. Hessen's Landratswahl in
the Schwalm-Eder-Kreis (8 and 29 November 2026) comes from the Kreis's
votemanager, since the HSL table ends before it. In these Niedersachsen and
Hessen elections only the elected persons are named; the losing candidates are
named in the restricted twin only.

Only Bayern reaches back to the 1950s. This is a matter of electoral law
rather than data availability: most states introduced direct Landrat
elections much later, and Baden-Württemberg has never elected Landräte
directly (its councils choose them).

# Crosswalks

Municipality and county boundary crosswalks, used by every harmonized
dataset and publishable in their own right.

**Files:** `ags_crosswalks` (405,993 x 11), `ags_1990_to_2025_crosswalk`
(451,494 x 9), `cty_crosswalks` (14,165 x 11) in
`data/crosswalks/final/`.

| Variable                                         | Type      | Description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      |
|:-------------------------------------------------|:----------|:-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `ags` / `county_code`                            | character | Source municipality or county code, as of `year`. Eight digits with leading zeros for municipalities.                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `ags_name` / `county_name`                       | character | Source name.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     |
| `year`                                           | integer   | Year whose boundaries the source code refers to.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
| `ags_21` / `ags_25` / `county_code_21`           | character | Target code under the harmonized boundary definition.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `ags_name_21` / `ags_name_25` / `county_name_21` | character | Target name.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     |
| `pop_cw`, `area_cw`, `emp_cw`                    | numeric   | Population-, area- and employment-based weights for the source→target mapping. Each sums to 1 within a source `(code, year)`.                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `area`, `population`, `employees`                | numeric   | Area (km²), population (thousands) and employees (thousands) of the source unit. In `ags_1990_to_2025_crosswalk` the 2024 rows hold BBSR’s area and population of 31.12.2024, on the Zensus 2022 base (see the covariates section). A Gemeinde that was part of another in a given year has no row of its own then and appears only through its predecessor’s `pop_cw` share (Groß Krams 1990 is 25 % of Redefin), so year-to-year changes of small units can come from the crosswalk rather than from population change. |

A source unit that did not change appears once with weight 1. A
municipality that merged appears once, pointing at its successor with
weight 1. A municipality that split appears once per successor, with
weights summing to 1.

<div>

> **Note**
>
> When chaining crosswalks across several target years, verify that the
> resulting weights still sum to 1 per source `(code, year)`.
> Un-rescaled chained weights silently inflate or deflate harmonized
> vote counts.

</div>

# Party crosswalk

Links the party columns of the federal municipality files to two party
datasets: ParlGov, for party families and positions, and PolPaL, for a
party ID that other party datasets link to as well. The `gerda` R
package ships the same table; its `party_crosswalk()` returns one column
of it for a vector of party names.

**File:** `party_crosswalk` (121 x 25) in `data/crosswalks/`, built by
`code/crosswalks/03_partycodes.R`.

The table has one row per party column of `federal_muni_raw`,
`federal_muni_unharm`, `federal_muni_harm_21` and
`federal_muni_harm_25`; `party_gerda` is unique. The `_proportional`
versions of these files have the same party columns. The table does not cover the
other GERDA files. The federal county files spell some parties
differently (`freie_waehler`, `oedp`, `bueso`, `die_basis`), so those
names do not match `party_gerda`.

| Variable                                                                                      | Type               | Description                                                                                           |
|:----------------------------------------------------------------------------------------------|:-------------------|:------------------------------------------------------------------------------------------------------|
| `party_gerda`                                                                                 | character          | GERDA party column name.                                                                              |
| `party_name`, `party_name_ascii`, `party_name_short`, `party_name_english`                    | character          | ParlGov party name.                                                                                   |
| `family_name`, `family_name_short`, `family_id`                                               | character, numeric | ParlGov party family.                                                                                 |
| `left_right`, `state_market`, `liberty_authority`, `eu_anti_pro`                              | numeric            | ParlGov party positions on 0–10 scales, from expert surveys. One value per party, not per election.   |
| `cmp`, `euprofiler`, `ees`, `castles_mair`, `huber_inglehart`, `ray`, `benoit_laver`, `chess` | numeric            | The party’s ID in other datasets, as recorded by ParlGov.                                             |
| `country_id`, `party_id`                                                                      | numeric            | ParlGov country ID (54, Germany) and party ID. All ParlGov columns are `NA` where `party_id` is `NA`. |
| `polpal_id`                                                                                   | numeric            | PolPaL party ID. Where `polpal_id_since` is not `NA`, the party of the column’s latest election.      |
| `polpal_id_earlier`                                                                           | numeric            | PolPaL ID of the party the column holds before `polpal_id_since`.                                     |
| `polpal_id_since`                                                                             | numeric            | First federal election year in which the column holds `polpal_id`.                                    |

**Matching.** ParlGov rows are matched by ParlGov `party_id`. For a
party that ParlGov has, the crosswalk’s PolPaL ID for an election year
must equal every ID that PolPaL links to that ParlGov party or to its
result in that election; the build script stops if one differs. PolPaL
has at least one such link for 167 of the 195 party-years with a ParlGov
ID. The other 28 are all years of `familie` and `bfb`, the years other
than 2021 of the three Tierschutzpartei columns, `rep` 2005–2013, `dvu`
2009, and 2025 for `afd`, `spd`, `ssw`, `grune` and `gruene`: ParlGov
2024 has no 2025 election, and PolPaL links these five ParlGov parties
only through their election results. Parties that ParlGov lacks were
matched to PolPaL by name and checked by hand against the party names of
the Bundeswahlleiterin’s files and the years the party ran. PolPaL IDs
equal Party Facts IDs where Party Facts has the party. A column without
an ID either has no counterpart in the source or cannot be assigned to
one party (see below).

**Columns that hold two parties.** Six columns hold one party up to an
election and a different party from then on. For these, `polpal_id` is
the party of the latest election. The ID for a given election year is

``` r
if_else(!is.na(polpal_id_since) & election_year < polpal_id_since,
        polpal_id_earlier, polpal_id)
```

| Columns                  | `polpal_id_earlier`              | `polpal_id`                             | `polpal_id_since` |
|:-------------------------|:---------------------------------|:----------------------------------------|:------------------|
| `grune`, `gruene`        | 10 Die Grünen                    | 1816 Bündnis 90/Die Grünen              | 1994              |
| `die_linke`, `linke_pds` | 86 PDS (Linkspartei.PDS in 2005) | 1545 Die Linke                          | 2009              |
| `graue`, `die_grauen`    | 1652 Die Grauen – Graue Panther  | 9630 Die Grauen – Für alle Generationen | 2017              |

The rule uses the year only, which leaves one exception. In 1990
`gruene` in `federal_muni_unharm` and the harmonized files holds the
East German list (`b90_gr`, PolPaL 865, ParlGov 255) in the East German
states and both lists in Berlin, which is a single row; the rule gives
10 for all of them. `federal_muni_raw` keeps the two lists apart in
`grune` and `b90_gr`.

ParlGov treats the Greens and PDS/Die Linke as one party each (ParlGov
772 and 791), so their ParlGov columns apply to every year. This does
not hold for `graue` and `die_grauen`: ParlGov 292 is the Graue Panther,
dissolved in 2008, and its attributes do not describe the 2017 and 2021
votes, which went to a party founded in 2017.

Other columns to note:

- `b90_gr` is the East German list Bündnis 90/Grüne –
  BürgerInnenbewegung of 1990 (ParlGov 255, PolPaL 865), which ran
  separately from the West German Greens. In `federal_muni_unharm` and
  the harmonized files its votes are part of `gruene` (see above).
- `dkp` is the Deutsche Kommunistische Partei (PolPaL 9629). ParlGov
  does not have it, so its ParlGov columns are empty. Versions of the
  crosswalk before December 2026 gave it the attributes of the KPD
  (ParlGov 649).
- `kpd` has no ID. Its votes (1983, 1990, 2002) went to later parties of
  that name, not to the KPD banned in 1956.
- `frauen` and `die_frauen` have no ID. They hold the Frauenpartei and
  the Feministische Partei DIE FRAUEN, which the Frauenpartei joined
  in 1997. PolPaL has only the Frauenpartei (10093), with no link to DIE
  FRAUEN.
- `bfb` has a ParlGov row but no PolPaL entity.

**Coverage.** Share of federal valid votes in columns with an ID, from
the counts in `federal_muni_raw` (percent):

| Election | `party_id` (ParlGov) | `polpal_id` |
|:---------|---------------------:|------------:|
| 1980     |                99.70 |       99.89 |
| 1983     |                99.74 |       99.91 |
| 1987     |                99.65 |       99.69 |
| 1990     |                99.58 |       99.58 |
| 1994     |                99.40 |       99.58 |
| 1998     |                98.57 |       98.50 |
| 2002     |                98.77 |       99.86 |
| 2005     |                99.38 |       99.84 |
| 2009     |                99.20 |       99.53 |
| 2013     |                99.38 |       99.52 |
| 2017     |                98.99 |       99.68 |
| 2021     |                98.47 |       99.65 |
| 2025     |                93.93 |       99.82 |

The largest parties without a PolPaL ID are Pro DM (0.87 % in 1998), BFB
(0.25 % in 1998), RRP (0.23 % in 2009) and DSU (0.19 % in 1990). ParlGov
lacks BSW, which explains most of the 2025 gap.

**Sources.** Both inputs are kept as German subsets in
`data/crosswalks/raw/`, with checksums in the README of each folder:

- ParlGov, 2024 release, table `view_party`, as downloaded on
  2026-09-28: Döring, Holger, Constantin Huber and Philip Manow. 2024.
  “ParlGov 2024 Release.” Harvard Dataverse.
  [doi:10.7910/DVN/2VZ5ZC](https://doi.org/10.7910/DVN/2VZ5ZC).
- PolPaL, snapshot of 2026-12-04: Bederke, P., and L. Kaftan. 2026.
  “PolPaL - Political Party Links (2026-12-04).” <https://polpal.org>.
  PolPaL has no versioned releases, so the IDs are those of the database
  on that date. The data are licensed under the Open Data Commons
  Attribution License (ODC-By 1.0): cite PolPaL when you use the
  `polpal_*` columns.

# Covariates

Yearly municipality and county characteristics, harmonized to 2021
boundaries and generated alongside the crosswalks.

**Files:** `ags_area_pop_emp` (384,790 x 7) in
`data/covars_municipality/final/`, `cty_area_pop_emp` (14,000 x 7) in
`data/covars_county/final/`.

| Variable                              | Type      | Description                                                                                    |
|:--------------------------------------|:----------|:-----------------------------------------------------------------------------------------------|
| `ags_21` / `county_code_21`           | character | Municipality or county identifier at 2021 boundaries.                                          |
| `ags_name_21` / `county_name_21`      | character | Name under the 2021 definition.                                                                |
| `year`                                | numeric   | Year of observation.                                                                           |
| `area_ags` / `area_cty`               | numeric   | Area in km², from official Gemeindeverzeichnis files; 2024, and county values for 2022–2024, from BBSR’s reference files. |
| `population_ags` / `population_cty`   | numeric   | Population in thousands.                                                                       |
| `employees_ags` / `employees_cty`     | numeric   | Employees subject to social-security contributions, in thousands. Available 1997–2020. |
| `pop_density_ags` / `pop_density_cty` | numeric   | Population density in inhabitants per km², derived from the population and area columns.       |

Both panels run 1990–2024.

**Election files.** Area and population describe the election year. An
election later than the file’s last covariate year takes that year’s values,
with `flag_covars_carried_forward` = 1:

| Files | Last covariate year | First election on the Zensus 2022 base |
| :---- | :---- | :---- |
| `federal_muni_harm_21`, `federal_muni_harm_25`, `federal_cty_harm` | 2024 | 2025 |
| `state_harm_21`, `state_harm_25`, `municipal_harm`, `municipal_harm_25`, `county_elec_harm_21_muni` | 2024 | 2024 |
| `county_elec_harm_21_cty` | 2024 | 2023 |
| `state_harm_23` | 2023 | None |

The 2024 values are BBSR’s of 31.12.2024. Files on 2021 boundaries map them back
by 2021 population. Pre-1990 Rheinland-Pfalz rows in `municipal_harm_25` also take
them, without the flag. The 1980–1987 rows of `federal_muni_harm_21` and
`federal_muni_harm_25` have no area or population (`NA`).

<div>

> **Note**
>
> **Population changes base at the Zensus 2022.** Municipal population
> follows the older base through 31.12.2023 and the Zensus 2022 base
> from 31.12.2024. County population follows the older base through
> 31.12.2022 and appears to follow the Zensus 2022 base from 31.12.2023,
> which BBSR does not label. For 31.12.2023 the two series therefore
> differ, by 1.45 % nationally. The drop between the bases is mainly a
> change of method, not a loss of inhabitants, so do not read it as
> population change. Per-capita values move by about 1.3 % nationally
> across the break, and by 5 % or more in some cities and counties.

</div>

Shapefiles (VG250 municipality and county boundaries for 2000 and 2021)
are published alongside these under `data/shapefiles/`.

# Known artifacts

Columns that exist in published files but carry no analytic meaning,
listed so that users are not left guessing:

- `total_votes_incogruence` and `perc_total_votes_incogruence` — the
  column names misspell “incongruence”. Retained so existing code keeps
  working.
- `candidate_local_surname`, `candidate_surname_county_share`,
  `candidate_surname_n_counties`, `candidate_surname_overrep_ratio` in
  `mayoral_candidates` — placeholders, uniformly `NA`.

# Work in progress

The database is work in progress. If you have suggestions, comments, or
issues, please email us or file an issue on
[GitHub](https://github.com/awiedem/german_election_data).

# Citation

Please cite the accompanying
[paper](https://www.nature.com/articles/s41597-025-04811-5) when using
this dataset:

Heddesheimer, Vincent, Hanno Hilbig, Florian Sichart, & Andreas
Wiedemann. 2025. “GERDA: The German Election Database.” *Scientific
Data* **12**, 618.
[doi:10.1038/s41597-025-04811-5](https://doi.org/10.1038/s41597-025-04811-5).

    @article{Heddesheimer2025GERDA,
       author = {Vincent Heddesheimer and Hanno Hilbig and Florian Sichart and Andreas Wiedemann},
       doi = {10.1038/s41597-025-04811-5},
       issn = {2052-4463},
       issue = {1},
       journal = {Scientific Data},
       month = {4},
       pages = {618},
       title = {GERDA: The German Election Database},
       volume = {12},
       url = {https://www.nature.com/articles/s41597-025-04811-5},
       year = {2025}
    }
