### Sachsen-Anhalt 2009: count territory that voted twice in 2009 only once
#
# Sourced by 02_municipal_harm.R and 03_municipal_harm_25.R. The harmonised
# files sum every row of an (ags_21, election_year). In 2009, 60 Sachsen-Anhalt
# Gemeinden elected a council between September and December whose territory
# had already voted, wholly or partly, on 07.06.2009; summing both elections
# would count those voters twice. The decision per later election is made in
# 00_st_2009_same_territory.R and stored in
# data/municipal_elections/metadata/st_2009_same_territory.csv:
#   "june"       (52): the whole territory voted on 07.06.2009 -> the later
#                      election is left out of the harmonised files;
#   "later"       (8): only part of it voted then -> the 07.06.2009 rows of its
#                      territory are left out and the later election is used;
#   "later_only" (11): none of it voted then -> nothing is left out.
# municipal_unharm keeps every election.

st_2009_harm_exclusions <- function(
    path = "data/municipal_elections/metadata/st_2009_same_territory.csv") {
  m <- data.table::fread(path, colClasses = list(character = c("late_ags", "member_ags")))
  stopifnot(
    data.table::uniqueN(m$late_ags) == 71,
    all(m$decision %in% c("june", "later", "later_only"))
  )
  ex <- rbind(
    unique(m[decision == "june",
             .(ags = late_ags, election_date = as.Date(late_date),
               reason = "later 2009 election; its whole territory voted on 07.06.2009")]),
    unique(m[decision == "later" & member_voted_0607 == TRUE,
             .(ags = member_ags, election_date = as.Date("2009-06-07"),
               reason = paste0("07.06.2009; territory re-elected on ", late_date,
                               " as ", late_ags, ", which is used instead"))])
  )
  stopifnot(nrow(ex) == 52 + 35, !anyDuplicated(ex[, .(ags, election_date)]))
  ex
}

drop_st_2009_same_territory <- function(df) {
  ex <- st_2009_harm_exclusions()
  key_df <- paste(df$ags, as.Date(df$election_date))
  key_ex <- paste(ex$ags, ex$election_date)
  hit <- key_df %in% key_ex
  # every listed election must be in the input exactly once
  stopifnot(all(key_ex %in% key_df), sum(hit) == nrow(ex), !anyDuplicated(key_df[hit]))
  message("Sachsen-Anhalt 2009: ", sum(hit), " rows of territory that voted twice ",
          "left out of the harmonised files (", sum(ex$election_date != as.Date("2009-06-07")),
          " later elections, ", sum(ex$election_date == as.Date("2009-06-07")),
          " rows of 07.06.2009)")
  df[!hit, ]
}
