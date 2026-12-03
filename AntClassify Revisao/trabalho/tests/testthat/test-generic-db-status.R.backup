test_that("generic_db contains explicit guild assignment metadata", {
  expect_true(all(c("target", "guild", "guild_status", "guild_notes", "foraging_strategy") %in% names(generic_db)))
  expect_equal(generic_db$guild_status[match("Acanthoponera", generic_db$target)], "DataDeficient")
  expect_equal(generic_db$guild_status[match("Neocerapachys", generic_db$target)], "DataDeficient")
  expect_true(is.na(generic_db$guild[match("Acanthoponera", generic_db$target)]))
  expect_true(is.na(generic_db$guild[match("Neocerapachys", generic_db$target)]))
})

test_that("assign_guild_ants preserves status and excludes DataDeficient from guild plots", {
  skip_if_not(exists("generic_db"))
  comm <- data.frame(
    "Acanthoponera minor" = 2,
    "Neocerapachys sp." = 1,
    "Hylomyrma primavesi" = 3,
    check.names = FALSE
  )
  result <- assign_guild_ants(comm, verbose = FALSE, plot = FALSE, validate = FALSE)
  tab <- result$table
  expect_true(all(c("antclassify_guild_status", "antclassify_guild_notes", "antclassify_foraging_strategy") %in% names(tab)))
  expect_equal(tab$antclassify_guild_status[tab$species == "Acanthoponera minor"], "DataDeficient")
  expect_true(is.na(tab$antclassify_guild[tab$species == "Acanthoponera minor"]))
  expect_equal(tab$antclassify_guild_status[tab$species == "Hylomyrma primavesi"], "Assigned")
})
