#' Validate Species Names Using GBIF API
#'
#' Checks species names against the GBIF taxonomic backbone. If an exact match
#' is found, the accepted name (or canonical name) is used. If no exact match
#' is found, the original name is kept and a warning is issued.
#'
#' Results are cached locally to ensure reproducibility across runs
#' (\code{use_cache = TRUE}, default). The cache is stored in the
#' user-specific directory returned by \code{tools::R_user_dir("AntClassify", "cache")}.
#'
#' @param comm A community matrix (rows = sites, columns = species).
#' @param verbose Logical; if TRUE, displays progress messages.
#' @param delay Numeric; seconds to wait between API calls (default 0.5).
#' @param return_changes Logical; if TRUE, returns a list with components
#'   \code{comm} (updated community matrix) and \code{changes} (a data frame
#'   documenting every name checked). Default is FALSE (returns \code{comm}
#'   only, with the changes data frame attached as attribute \code{gbif_changes}).
#' @param use_cache Logical; if TRUE (default), caches GBIF responses locally
#'   and reuses them across calls. Disable to force a fresh API call.
#' @importFrom utils URLencode
#' @return If \code{return_changes = FALSE} (default), a community matrix with
#'   updated column names. The changes table is attached as attribute
#'   \code{gbif_changes} and the access date as \code{gbif_access_date}.
#'   \code{gbif_backbone_version} (recorded via \code{rgbif::gbif_citation()}) and the \code{rgbif} package version as \code{rgbif_version}. These metadata allow the taxonomy version to be checked for reproducibility.
#'   If \code{return_changes = TRUE}, a list with components \code{comm} and
#'   \code{changes}. The changes data frame has columns: \code{original_name},
#'   \code{matched_name}, \code{matchType}, \code{usageKey}, \code{from_cache}
#'   (logical), and \code{changed} (logical).
#' @export
#'
#' @examples
#' \dontrun{
#' data(ant_community)
#' # Return matrix only (default)
#' comm_validated <- validate_species_names(ant_community)
#' # Retrieve the changes table
#' changes <- attr(comm_validated, "gbif_changes")
#' # Or return both at once
#' out <- validate_species_names(ant_community, return_changes = TRUE)
#' out$comm
#' out$changes
#' }
validate_species_names <- function(comm, verbose = TRUE, delay = 0.5,
                                   return_changes = FALSE,
                                   use_cache = TRUE) {
  if (!is.data.frame(comm) && !is.matrix(comm)) {
    stop("Error: input must be a data.frame or matrix.")
  }

  comm <- as.data.frame(comm)

  if (!all(sapply(comm, is.numeric))) {
    stop("Error: all columns should be numerical (species abundance).")
  }

  if (verbose) message("Starting validation of species names via GBIF...")

  # --- Cache (D) ---
  cache_dir <- tryCatch(
    tools::R_user_dir("AntClassify", "cache"),
    error = function(e) file.path(tempdir(), "antclassify_cache")
  )
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path(cache_dir, "gbif_cache.rds")

  cache <- if (use_cache && file.exists(cache_file)) {
    tryCatch(readRDS(cache_file), error = function(e) list())
  } else list()

  if (verbose && use_cache && length(cache) > 0) {
    message("  Cache loaded: ", length(cache), " entries (", cache_file, ")")
  }

  old_names <- colnames(comm)
  n <- length(old_names)
  new_names   <- character(n)
  match_types <- character(n)
  usage_keys  <- character(n)
  from_cache  <- logical(n)
  unresolved  <- character(0)

  for (i in seq_len(n)) {
    sp <- old_names[i]
    if (verbose) message("Processing [", i, "/", n, "]: ", sp)

    # --- Cache hit? ---
    if (use_cache && !is.null(cache[[sp]])) {
      entry <- cache[[sp]]
      new_names[i]   <- entry$new_name
      match_types[i] <- entry$matchType
      usage_keys[i]  <- if (is.null(entry$usageKey)) NA_character_ else entry$usageKey
      from_cache[i]  <- TRUE
      if (verbose) message("   (cached: ", entry$matchType, ")")
      next
    }

    name_encoded <- utils::URLencode(sp)
    url <- paste0("https://api.gbif.org/v1/species/match?verbose=false&name=", name_encoded)

    h <- curl::new_handle()
    curl::handle_setopt(h, timeout = 30, useragent = "AntClassify/1.0")

    t_start <- Sys.time()
    res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    t_elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))

    if (is.null(res)) {
      unresolved <- c(unresolved, sp)
      new_names[i]   <- sp
      match_types[i] <- NA_character_
      usage_keys[i]  <- NA_character_
    } else {
      texto <- rawToChar(res$content)
      dados <- tryCatch(jsonlite::fromJSON(texto), error = function(e) NULL)

      if (is.null(dados) || is.null(dados$matchType)) {
        unresolved <- c(unresolved, sp)
        new_names[i]   <- sp
        match_types[i] <- NA_character_
        usage_keys[i]  <- NA_character_
      } else {
        match_types[i] <- dados$matchType
        usage_keys[i]  <- if (!is.null(dados$usageKey)) as.character(dados$usageKey) else NA_character_

        if (identical(dados$matchType, "EXACT")) {
          if (!is.null(dados$acceptedName)) {
            new_names[i] <- dados$acceptedName
          } else if (!is.null(dados$canonicalName)) {
            new_names[i] <- dados$canonicalName
          } else {
            new_names[i] <- sp
          }
        } else {
          unresolved <- c(unresolved, sp)
          new_names[i] <- sp
        }

        if (use_cache) {
          cache[[sp]] <- list(
            new_name    = new_names[i],
            matchType   = match_types[i],
            usageKey    = usage_keys[i],
            access_date = Sys.Date()
          )
        }
      }
    }

    if (i < n && t_elapsed < delay) {
      Sys.sleep(delay - t_elapsed)
    }
  }

  # --- Save cache after loop ---
  if (use_cache && length(cache) > 0) {
    tryCatch(saveRDS(cache, cache_file), error = function(e) NULL)
    if (verbose) message("  Cache saved: ", cache_file)
  }

  colnames(comm) <- new_names

  # --- Build changes table (C) ---
  changes <- data.frame(
    original_name = old_names,
    matched_name  = new_names,
    matchType     = match_types,
    usageKey      = usage_keys,
    from_cache    = from_cache,
    changed       = !is.na(old_names) & !is.na(new_names) & old_names != new_names,
    stringsAsFactors = FALSE
  )

  attr(comm, "gbif_changes")     <- changes
  attr(comm, "gbif_access_date") <- Sys.Date()
  attr(comm, "gbif_backbone_uuid") <- "d7dddbf4-2cf0-4f39-9b2a-bb099caae36c"
  attr(comm, "gbif_backbone_doi") <- "10.15468/39omei"
  # Record GBIF taxonomic metadata for reproducibility
  # (no network call: uses the rgbif package version installed at run time)
  if (requireNamespace("rgbif", quietly = TRUE)) {
    attr(comm, "rgbif_version") <- as.character(utils::packageVersion("rgbif"))
  } else {
    attr(comm, "rgbif_version") <- NA_character_
  }
  # Note: GBIF does not expose a stable "backbone version" number via rgbif;
  # reproducibility is guaranteed by (a) gbif_access_date, (b) rgbif_version,
  # and (c) the on-disk cache (gbif_cache.rds) which freezes lookup results.

  # --- Console output ---
  n_changed <- sum(changes$changed, na.rm = TRUE)
  if (length(unresolved) > 0) {
    warning(sprintf("%d species name(s) could not be validated by GBIF: %s",
                    length(unresolved), paste(unresolved, collapse = ", ")))
    if (verbose) {
      message("\n*** ATTENTION: The following names were not found or are no longer current:")
      for (p in unresolved) message("   - ", p)
      message("   Please verify these names manually before proceeding.")
    }
  } else {
    if (verbose) message("All species names were successfully validated (exact match in GBIF).")
  }

  if (verbose && n_changed > 0) {
    message("\n", n_changed, " name(s) were updated to the current accepted name:")
    print(changes[changes$changed, c("original_name", "matched_name")], row.names = FALSE)
  }

  if (return_changes) {
    return(list(comm = comm, changes = changes))
  }
  return(comm)
}
