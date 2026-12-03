test_that("antclassify_community returns the documented structure", {
  comm <- matrix(
    c(5, 0, 2, 0, 1, 3,
      2, 4, 0, 2, 0, 0),
    nrow = 2, byrow = TRUE,
    dimnames = list(c("Site1", "Site2"),
                    c("Atta sexdens", "Camponotus atriceps", "Pheidole megacephala",
                      "Wasmannia auropunctata", "Solenopsis saevissima", "Nylanderia fulva")))

  res <- antclassify_community(comm, validate = FALSE, ask = FALSE)

  expect_named(res, c("by_site", "guild_abundance", "guild_richness"))
  expect_equal(nrow(res$guild_abundance), 2L)
  expect_equal(length(res$guild_richness), 2L)
  expect_equal(rownames(res$guild_abundance), c("Site1", "Site2"))
  expect_equal(length(res$by_site), 2L)
  expect_true(all(res$guild_richness >= 1))
})

test_that("antclassify_community handles an empty site and default site names", {
  comm <- matrix(
    c(0, 0, 0,
      1, 1, 1),
    nrow = 2, byrow = TRUE,
    dimnames = list(NULL, c("Atta sexdens", "Camponotus atriceps",
                            "Pheidole megacephala")))

  res <- antclassify_community(comm, validate = FALSE, ask = FALSE)

  expect_equal(res$guild_richness[1], 0L)
  expect_true(all(grepl("^Site_", rownames(res$guild_abundance))))
  expect_equal(sum(is.na(res$guild_abundance[1, ])), 0)
})

test_that("antclassify_community validates its arguments", {
  comm <- matrix(1, nrow = 1, dimnames = list("A", "Atta sexdens"))

  expect_error(antclassify_community(comm, guild_col = "nope", validate = FALSE))
  expect_error(antclassify_community("not a matrix", validate = FALSE))
})

test_that("antclassify_community supports every guild column", {
  comm <- matrix(c(1, 2), nrow = 1,
                 dimnames = list("S", c("Atta sexdens", "Camponotus atriceps")))

  for (gc in c("antclassify_guild", "silva_guild", "delabie_guild", "silvestre_guild")) {
    res <- antclassify_community(comm, guild_col = gc, validate = FALSE, ask = FALSE)
    expect_true(is.matrix(res$guild_abundance), info = gc)
    expect_equal(nrow(res$guild_abundance), 1L, info = gc)
  }
})

test_that("antclassify_community works on the shipped atlantic_ants dataset", {
  skip_if_not(exists("atlantic_ants"))

  res <- antclassify_community(atlantic_ants, validate = FALSE, ask = FALSE)

  expect_equal(nrow(res$guild_abundance), nrow(atlantic_ants))
  expect_equal(length(res$guild_richness), nrow(atlantic_ants))
  expect_true(all(res$guild_richness > 0))
  expect_true(sum(res$guild_abundance) > 0)
})
