test_that("validate_species_names rejects invalid input", {
  expect_error(validate_species_names("not a matrix", verbose = FALSE),
               "must be a data.frame or matrix")

  bad <- data.frame(a = c("x", "y"), stringsAsFactors = FALSE)
  expect_error(validate_species_names(bad, verbose = FALSE),
               "numerical")
})

test_that("validate_species_names maps names through the GBIF match endpoint", {
  skip_if_not_installed("curl")
  skip_if_not_installed("jsonlite")

  fake_response <- function(url, handle) {
    body <- '{"matchType":"EXACT","acceptedName":"Atta sexdens","canonicalName":"Atta sexdens","usageKey":1316142}'
    list(content = charToRaw(body))
  }

  testthat::local_mocked_bindings(
    curl_fetch_memory = fake_response,
    .package = "curl"
  )

  comm <- data.frame(
    "Atta_sexdens" = 5,
    "Pheidole.megacephala" = 2,
    check.names = FALSE
  )

  out <- validate_species_names(comm, verbose = FALSE, use_cache = FALSE,
                                return_changes = TRUE)

  expect_named(out, c("comm", "changes"))
  expect_equal(colnames(out$comm), c("Atta sexdens", "Atta sexdens"))
  expect_equal(nrow(out$changes), 2L)
  expect_true(all(c("original_name", "matched_name", "matchType", "usageKey",
                    "from_cache", "changed") %in% names(out$changes)))
  expect_true(all(out$changes$matchType == "EXACT"))
})

test_that("validate_species_names keeps unmatched names and reports them", {
  skip_if_not_installed("curl")
  skip_if_not_installed("jsonlite")

  fake_response <- function(url, handle) {
    list(content = charToRaw('{"matchType":"NONE"}'))
  }

  testthat::local_mocked_bindings(
    curl_fetch_memory = fake_response,
    .package = "curl"
  )

  comm <- data.frame("Genus_unknown" = 1, check.names = FALSE)

  expect_warning(
    out <- validate_species_names(comm, verbose = FALSE, use_cache = FALSE),
    "unresolved|not resolved|could not"
  )

  expect_equal(colnames(out), "Genus_unknown")
})
