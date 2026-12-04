# Replace `lookup_table` in gerda's R/sysdata.rda with the new party crosswalk.
# Keeps the other internal objects unchanged and the xz compression of the file.
# Run from the root of the gerda repository:
#   Rscript <this file> <path to german_election_data>/data/crosswalks/party_crosswalk.rds

args <- commandArgs(TRUE)
stopifnot(length(args) == 1, file.exists(args[1]), file.exists("R/sysdata.rda"))

e <- new.env()
objs <- load("R/sysdata.rda", envir = e)
stopifnot("lookup_table" %in% objs)

new <- readRDS(args[1])
stopifnot(
  identical(names(new)[1], "party_gerda"),
  !anyDuplicated(new$party_gerda),
  all(names(e$lookup_table) %in% names(new)),
  all(c("polpal_id", "polpal_id_earlier", "polpal_id_since") %in% names(new))
)
e$lookup_table <- new

save(list = objs, envir = e, file = "R/sysdata.rda", compress = "xz")

# Check: the other objects are unchanged
f <- new.env()
load("R/sysdata.rda", envir = f)
stopifnot(setequal(ls(f), objs), identical(f$lookup_table, new))
cat("lookup_table:", nrow(new), "rows x", ncol(new), "columns\n")
