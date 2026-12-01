# Rebuild AntClassify generic_db objects after editing the canonical CSV.
# Run from the package root in R.

generic_db <- utils::read.csv(
  "inst/extdata/generic_db.csv",
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

# Update exported dataset
save(generic_db, file = "data/generic_db.rda", compress = "xz")

# Update internal package data while preserving all other internal objects
internal_env <- new.env(parent = emptyenv())
load("R/sysdata.rda", envir = internal_env)
internal_env$generic_db <- generic_db
save(list = ls(internal_env, all.names = TRUE),
     file = "R/sysdata.rda", envir = internal_env, compress = "xz")

message("generic_db atualizado em data/generic_db.rda e R/sysdata.rda")
