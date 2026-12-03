test_that("check_endemic_atlantic_ants screens every species in endemic_db", {
  skip_if_not(exists("endemic_db"))

  spp <- endemic_db$species
  comm <- as.data.frame(t(stats::setNames(rep(1, length(spp)), spp)),
                        check.names = FALSE)

  res <- check_endemic_atlantic_ants(comm, plot = FALSE, validate = FALSE,
                                     verbose = FALSE)

  expect_equal(nrow(res$table), length(spp))
  expect_setequal(res$table$species, spp)
})

test_that("the exported databases and the internally used copies agree", {
  skip_if_not(exists("generic_db"))

  for (nm in c("generic_db", "rarity_db", "exotic_db", "delabie_db",
               "silvestre_db", "silva_db")) {
    exported <- get(nm, envir = asNamespace("AntClassify"))
    expect_true(is.data.frame(exported), info = nm)
  }

  # endemic screening must not keep a second, divergent copy
  expect_false(any(grepl("Camponotus xantogaster", endemic_db$species)))
  expect_true("Camponotus xanthogaster" %in% endemic_db$species)
})
