#' AntClassify Full Ecological Pipeline
#'
#' Runs all ecological classification functions of the package.
#'
#' @param comm Community matrix (samples x species). Species names as columns, samples as rows.
#' @param verbose Logical; if TRUE, displays progress messages.
#' @param plot Logical; if TRUE, displays guild proportion plots (passed to assign_guild_ants).
#' @param validate Logical; if TRUE, validates species names using GBIF.
#' @param delay Numeric; seconds between API calls (if validate = TRUE).
#' @param ask Logical; if TRUE (default), allows interactive resolution of ambiguous guild classifications in \code{assign_guild_ants}. Set to FALSE for non-interactive use.
#' @param preferred_guilds Optional named list to specify preferred guilds for genera with multiple options. Passed to \code{assign_guild_ants}; see \code{?assign_guild_ants} for details.
#' @return A list containing results from all analyses (guilds, exotic, endemic, rarity).
#' @export
#'
#' @examples
#' \dontrun{
#' # Load the built-in example dataset
#' data(ant_community)
#'
#' # Run the full pipeline (validation disabled for speed)
#' results <- antclassify(ant_community, validate = FALSE, plot = FALSE)
#'
#' # Inspect the results
#' names(results)
#' head(results$guilds$table)
#' results$exotic$table
#' results$endemic$table
#' results$rarity$table
#' }
antclassify <- function(comm, verbose = TRUE, plot = TRUE, validate = FALSE, delay = 0.5, ask = interactive(), preferred_guilds = NULL) {

  if (verbose) message("*************************************************")
  if (verbose) message("Starting AntClassify")
  if (verbose) message("*************************************************")

  if (!is.data.frame(comm) && !is.matrix(comm)) {
    stop("Error: input must be a data.frame or matrix.")
  }

  comm <- as.data.frame(comm)

  if (!all(sapply(comm, is.numeric))) {
    stop("Error: all columns should be numerical (species abundance).")
  }

  results <- list()

  # Validate species names once if requested
  if (isTRUE(validate)) {
    if (verbose) message("\n>>> Validating species names via GBIF")
    comm <- validate_species_names(comm, verbose = verbose, delay = delay)
  }

  # Run guild classification (validation already handled above)
  if (verbose) message("\n>>> Running guild classification")
  results$guilds <- assign_guild_ants(comm, verbose = verbose, plot = plot, validate = FALSE, ask = ask, preferred_guilds = preferred_guilds)

  # Run exotic check (no additional validation)
  if (verbose) message("\n>>> Checking exotic species")
  results$exotic <- check_exotic_ants(comm, verbose = verbose, plot = plot, validate = FALSE)

  # Run endemic check (no additional validation)
  if (verbose) message("\n>>> Checking Atlantic Forest endemic species")
  results$endemic <- check_endemic_atlantic_ants(comm, verbose = verbose, plot = plot, validate = FALSE)

  # Run rarity check (no additional validation)
  if (verbose) message("\n>>> Checking Atlantic Forest rarity patterns")
  results$rarity <- check_rarity_atlantic_ants(comm, verbose = verbose, plot = plot, validate = FALSE)

  if (verbose) message("\n***********************************************")
  if (verbose) message("AntClassify finished successfully")
  if (verbose) message("*************************************************")

  # propagate_gbif_metadata: copy GBIF metadata attrs from guilds to results
  if (!is.null(results$guilds$table)) {
    for (.a in c("gbif_access_date", "gbif_backbone_uuid",
                  "gbif_backbone_doi", "rgbif_version")) {
      .v <- attr(results$guilds$table, .a)
      if (!is.null(.v)) attr(results, .a) <- .v
    }
  }

  return(invisible(results))
}
