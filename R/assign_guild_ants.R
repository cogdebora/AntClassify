#' @title Assign Functional Guilds for Ants
#' @description Classifies ants into functional guilds using four different ecological databases.
#' @param comm A community matrix where species are columns and samples are rows.
#' @param verbose Logical; if TRUE, displays progress messages.
#' @param plot Logical; if TRUE, displays guild proportion plots.
#' @param validate Logical; if TRUE, validates species names using GBIF before analysis.
#' @param delay Numeric; seconds to wait between GBIF API calls when validate = TRUE.
#' @param ask Logical; if TRUE (default), prompts for interactive resolution of ambiguous classifications. Set to FALSE for non-interactive use (reproducible scripts, testing, vignettes).
#' @param preferred_guilds Optional named list to specify preferred guilds for genera with multiple options (e.g., \code{list(Solenopsis = "Specialist litter or soil predators (cryptic)")}). Works with \code{ask = FALSE} for reproducible workflows. Options are validated against \code{guild_alternatives}.
#' @importFrom dplyr group_by summarise mutate
#' @importFrom ggplot2 ggplot aes geom_col coord_flip labs theme_classic theme element_text element_blank element_line scale_y_continuous scale_x_discrete
#' @importFrom stringr str_split_fixed str_wrap
#' @importFrom stats reorder
#' @importFrom scales percent_format
#' @importFrom magrittr %>%
#' @importFrom rlang sym
#' @importFrom utils head
#' @return Invisibly returns a list with two elements:
#'   \item{table}{A data frame with species, abundance, percentage, guild assignments from each system, and \code{antclassify_assignment_level} ("genus" or "species") indicating the taxonomic level of the assignment.}
#'   \item{plots}{A list of four ggplot2 objects, one for each guild classification system.}
#' @export

assign_guild_ants <- function(
    comm,
    verbose = TRUE,
    plot = TRUE,
    validate = FALSE,
    delay = 0.5,
    ask = interactive(),
    preferred_guilds = NULL
) {

  # ---------------------------------------------------------
  # Step 0: Validate input
  # ---------------------------------------------------------

  if (!is.data.frame(comm) && !is.matrix(comm)) {
    stop("Error: input must be a data.frame or matrix.")
  }

  comm <- as.data.frame(comm)

  if (!all(sapply(comm, is.numeric))) {
    stop("Error: all columns should be numerical (species abundance).")
  }

  # ---------------------------------------------------------
  # Optional validation of species names using GBIF
  # ---------------------------------------------------------

  if (isTRUE(validate)) {

    comm <- validate_species_names(
      comm,
      verbose = verbose,
      delay = delay
    )

  }
    if (verbose) {
    .rbv <- attr(comm, "rgbif_version")
    .ad  <- attr(comm, "gbif_access_date")
    if (!is.null(.ad))  message("GBIF access date: ", .ad)
    if (!is.null(.rbv)) message("rgbif version: ", .rbv)
    }

  if (verbose) {
    message("Step 1: Preparing community data...")
  }

  # ---------------------------------------------------------
  # Prepare community data
  # ---------------------------------------------------------

  numeric_data <- as.data.frame(comm)

  colnames(numeric_data) <- trimws(
    gsub("[._]", " ", colnames(numeric_data))
  )

  # Calculate total abundance
  total_abundance <- sum(
    colSums(numeric_data, na.rm = TRUE)
  )

  # Create species data frame
  species_df <- data.frame(
    species = colnames(numeric_data),
    abundance = as.numeric(
      colSums(numeric_data, na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )

  species_df$percentage <- (
    species_df$abundance / total_abundance
  ) * 100

  # Extract genus names
  genus_list <- stringr::str_split_fixed(
    species_df$species,
    pattern = " ",
    n = 2
  )[, 1]

  if (verbose) {
    message("Step 2: Matching species to functional guilds...")
    for (.db in c("generic_db", "silva_db", "delabie_db", "silvestre_db")) {
      if (exists(.db, inherits = TRUE)) {
        .v <- attr(get(.db, inherits = TRUE), "version")
        if (!is.null(.v)) message("Database (", .db, ") version: ", .v)
      }
    }
  }

  # ---------------------------------------------------------
  # AntClassify
  # ---------------------------------------------------------

  genus_match <- match(genus_list, generic_db$target)

  species_df$antclassify_guild <- generic_db$guild[genus_match]
  species_df$antclassify_guild_status <- generic_db$guild_status[genus_match]
  species_df$antclassify_guild_notes <- generic_db$guild_notes[genus_match]
  species_df$antclassify_foraging_strategy <- generic_db$foraging_strategy[genus_match]

  # Assignment level: generic_db is genus-level only, so any match is 'genus'
  species_df$antclassify_assignment_level <- ifelse(
    is.na(genus_match), NA_character_, "genus"
  )

  # ---------------------------------------------------------
  # AntClassify - Alternative guilds
  # ---------------------------------------------------------

  # Define alternative guilds for reviewed genera
  guild_alternatives <- list(

    Camponotus = c(
      "Leaf litter omnivores and scavengers (cryptic or non-cryptic)",
      "Generalist predators (dominant, cryptic, epigeic, or arboreal)"
    ),

    Heteroponera = c(
      "Generalist omnivores (dominant or opportunistic in soil, leaf litter, or arboreal)"
    ),

    Neoponera = c(
      "Specialist litter or soil predators (non-cryptic)",
      "Generalist omnivores (dominant or opportunistic in soil, leaf litter, or arboreal)"
    ),

    Pheidole = c(
      "Leaf litter omnivores and scavengers (cryptic or non-cryptic)",
      "Generalist predators (dominant, cryptic, epigeic, or arboreal)"
    ),

    Solenopsis = c(
      "Specialist litter or soil predators (cryptic)"
    ),

    Gnamptogenys = c(
      "Generalist predators (dominant, cryptic, epigeic, or arboreal)"
    )
  )

  # Assign available guild options to each species
  species_df$antclassify_guild_options <- I(
    lapply(seq_along(genus_list), function(i) {

      primary_guild <- species_df$antclassify_guild[i]
      alternatives <- guild_alternatives[[genus_list[i]]]

      options <- c(primary_guild, alternatives)

      options <- options[
        !is.na(options) & nzchar(options)
      ]

      unique(options)
    })
  )

  # Flag ambiguous genera (those with multiple available options)
  species_df$antclassify_guild_is_ambiguous <- vapply(
    species_df$antclassify_guild_options,
    function(opts) length(opts) > 1,
    logical(1)
  )

  # Apply user-specified preferred guilds
  if (!is.null(preferred_guilds)) {
    if (!is.list(preferred_guilds) || is.null(names(preferred_guilds))) {
      stop("'preferred_guilds' must be a named list: list(Genus = 'guild string')")
    }
    for (genus in names(preferred_guilds)) {
      rows <- which(genus_list == genus)
      if (length(rows) == 0) {
        warning("Genus '", genus, "' not found in community. Skipping.")
        next
      }
      valid <- any(vapply(
        species_df$antclassify_guild_options[rows],
        function(opts) preferred_guilds[[genus]] %in% opts,
        logical(1)
      ))
      if (!valid) {
        warning("Preferred guild '", preferred_guilds[[genus]],
                "' is not an available option for genus '", genus, "'. Skipping.")
        next
      }
      # Note: preferred_guilds override — anexa nota para transparência
      default_guild_for_note <- species_df$antclassify_guild[rows]
      species_df$antclassify_guild[rows] <- preferred_guilds[[genus]]
      species_df$antclassify_guild_notes[rows] <- paste0(
        ifelse(is.na(species_df$antclassify_guild_notes[rows]), "",
               paste0(species_df$antclassify_guild_notes[rows], " ")),
        "[User override via preferred_guilds; default was: ",
        default_guild_for_note[1], "]"
      )
      if (verbose) message("Applied preferred guild for ", genus, ": ",
                           preferred_guilds[[genus]])
    }
  }

  # ---------------------------------------------------------
  # ---------------------------------------------------------
  # Silva et al. (2015)
  # ---------------------------------------------------------

  species_df$silva_guild <- silva_db$guild[
    match(
      species_df$species,
      silva_db$target
    )
  ]

  # Genus-level fallback
  species_df$silva_guild[
    is.na(species_df$silva_guild)
  ] <- silva_db$guild[
    match(
      genus_list[is.na(species_df$silva_guild)],
      silva_db$target
    )
  ]

  # ---------------------------------------------------------
  # Delabie et al. (2000)
  # ---------------------------------------------------------

  species_df$delabie_guild <- delabie_db$guild[
    match(
      genus_list,
      delabie_db$target
    )
  ]

  # ---------------------------------------------------------
  # Delabie et al. (2000)
  # Interactive resolution of ambiguous classifications
  # ---------------------------------------------------------

  ambiguous_delabie <- list(

    Solenopsis = c(
      "Guild 1 - Litter omnivores and scavengers",
      "Guild 8B - Soil/litter omnivores"
    ),

    Octostruma = c(
      "Guild 1 - Litter omnivores and scavengers",
      "Guild 2 - Litter specialist predators"
    ),

    Tranopelta = c(
      "Guild 5 - Soil cryptic predators",
      "Guild 6 - Subterranean mealybug-dependent"
    ),

    Gnamptogenys = c(
      "Guild 2 - Litter specialist predators",
      "Guild 3 - Litter generalist predators"
    )
  )

  # Store alternative classifications
  species_df$delabie_guild_candidates <- NA_character_

  # Identify ambiguous genera present in the dataset
  present_ambiguous_delabie <- unique(
    genus_list[
      genus_list %in% names(ambiguous_delabie)
    ]
  )

  # ---------------------------------------------------------
  # Inform the user and ask for classification choices
  # ---------------------------------------------------------

  if (length(present_ambiguous_delabie) > 0) {

    if (verbose && isTRUE(ask)) {

      message(
        "\n=================================================="
      )

      message(
        "AMBIGUOUS CLASSIFICATIONS - DELABIE ET AL. (2000)"
      )

      message(
        "=================================================="
      )

      message(
        "\nSome genera have more than one possible functional guild."
      )

      message(
        "Please select the classification you want to use."
      )

      message(
        "\nThe plots will only be generated after these selections."
      )

    }

    # Process each ambiguous genus
    for (genus in present_ambiguous_delabie) {

      candidates <- ambiguous_delabie[[genus]]

      affected_species <- species_df$species[
        genus_list == genus
      ]

      if (verbose) {

        message("\n------------------------------------------")

        message("Genus: ", genus)

        message(
          "Affected taxa: ",
          paste(
            affected_species,
            collapse = ", "
          )
        )

        message("\nPossible classifications:")

        for (j in seq_along(candidates)) {

          message(
            j,
            " - ",
            candidates[j]
          )

        }

      }

      # Ask the user to choose only in interactive sessions.
      # In automated checks, preserve the ambiguity.
      if (isTRUE(ask) && interactive() && !("testthat" %in% loadedNamespaces() && testthat::is_testing())) {
        selection <- utils::menu(
          candidates,
          title = paste(
            "\nChoose the guild for",
            genus
          )
        )
      } else {
        selection <- 0L
      }

      # -----------------------------------------------------
      # User selected a classification
      # -----------------------------------------------------

      if (selection > 0) {

        selected_guild <- candidates[selection]

        species_df$delabie_guild[
          genus_list == genus
        ] <- selected_guild

        species_df$delabie_guild_candidates[
          genus_list == genus
        ] <- paste(
          candidates,
          collapse = " | "
        )

        if (verbose) {

          message(
            "\nSelected classification for ",
            genus,
            ": ",
            selected_guild
          )

        }

      } else {

        # ---------------------------------------------------
        # User did not select a classification
        # ---------------------------------------------------

        species_df$delabie_guild[
          genus_list == genus
        ] <- paste0(
          "Ambiguous classification: ",
          genus
        )

        species_df$delabie_guild_candidates[
          genus_list == genus
        ] <- paste(
          candidates,
          collapse = " | "
        )

        if (verbose) {

          message(
              "  ", genus, " kept as 'Ambiguous classification' (interactive disabled)."
          )

        }

      }

    }

  }
  # ---------------------------------------------------------
  # AntClassify - Interactive resolution of alternative guilds
  # ---------------------------------------------------------

  if (isTRUE(ask) && interactive() && !("testthat" %in% loadedNamespaces() && testthat::is_testing())) {

    genera_with_alternatives <- unique(
      genus_list[
        vapply(
          species_df$antclassify_guild_options,
          length,
          integer(1)
        ) > 1
      ]
    )

    for (genus in genera_with_alternatives) {

      affected_species <- species_df$species[
        genus_list == genus
      ]

      species_index <- which(genus_list == genus)

      candidates <- species_df$antclassify_guild_options[
        species_index[1]
      ][[1]]

      message("\n------------------------------------------")
      message("AntClassify - Genus: ", genus)

      message(
        "Affected taxa: ",
        paste(affected_species, collapse = ", ")
      )

      message("\nAvailable functional guilds:")

      selection <- utils::menu(
        candidates,
        title = paste("Choose the functional guild for", genus)
      )

      if (selection > 0) {

        selected_guild <- candidates[selection]

        species_df$antclassify_guild[
          genus_list == genus
        ] <- selected_guild

        message(
          "Selected functional guild: ",
          selected_guild
        )

      } else {

        message(
          "No selection made. The primary classification will be retained."
        )

      }

    }

  }
  # ---------------------------------------------------------
  # Silvestre et al. (2003)
  # ---------------------------------------------------------

  # Species-level classification has priority
  species_df$silvestre_guild <- silvestre_db$guild[
    match(
      species_df$species,
      silvestre_db$target
    )
  ]

  # Store alternative guilds for ambiguous genera
  species_df$silvestre_guild_candidates <- NA_character_

  # Genera with more than one classification supported
  # by Silvestre et al. (2003)

  ambiguous_silvestre <- list(

    Camponotus = c(
      "Soil and vegetation opportunists",
      "Generalist patrolling Camponotines"
    ),

    Crematogaster = c(
      "Dominant soil omnivores",
      "Small arboreal species with massive recruitment"
    ),

    Trachymyrmex = c(
      "Large-colony leaf-cutting ants (Attines)",
      "Cryptic fungus-growing ants (Attines)"
    )

  )

  # Identify records without species-level classification
  missing_silvestre <- is.na(
    species_df$silvestre_guild
  )

  # Process genus-level classifications
  for (i in which(missing_silvestre)) {

    genus <- genus_list[i]

    # Check if genus has multiple possible classifications
    if (genus %in% names(ambiguous_silvestre)) {

      candidates <- ambiguous_silvestre[[genus]]

      # Store possible classifications
      species_df$silvestre_guild_candidates[i] <- paste(
        candidates,
        collapse = " | "
      )

      # Assign ambiguous category
      species_df$silvestre_guild[i] <- paste0(
        "Ambiguous classification: ",
        genus
      )

    } else {

      # Standard genus-level fallback
      species_df$silvestre_guild[i] <- silvestre_db$guild[
        match(
          genus,
          silvestre_db$target
        )
      ]

    }

  }

  # ---------------------------------------------------------
  # Replace NA with "Unidentified Guild"
  # ---------------------------------------------------------

  # Preserve NA in AntClassify when the genus is DataDeficient.
  # Missing values in the comparison databases are still labelled
  # as "Unidentified Guild" for compatibility with their outputs.
  guild_cols <- c(
    "silva_guild",
    "delabie_guild",
    "silvestre_guild"
  )

  species_df[guild_cols] <- lapply(
    species_df[guild_cols],
    function(x) {

      ifelse(
        is.na(x),
        "Unidentified Guild",
        x
      )

    }
  )

  # ---------------------------------------------------------
  # Replace missing alternative classifications
  # ---------------------------------------------------------

  species_df$silvestre_guild_candidates[
    is.na(species_df$silvestre_guild_candidates)
  ] <- "No alternative classification"

  species_df$delabie_guild_candidates[
    is.na(species_df$delabie_guild_candidates)
  ] <- "No alternative classification"

  # ---------------------------------------------------------
  # Inform user about ambiguous Silvestre classifications
  # ---------------------------------------------------------

  ambiguous_records <- species_df[
    grepl(
      "^Ambiguous classification:",
      species_df$silvestre_guild
    ),
  ]

  if (verbose && nrow(ambiguous_records) > 0) {

    message(
      "\nWARNING: Ambiguous functional guild classification detected."
    )

    message(
      "\nSome taxa could not be assigned to a single functional guild according to Silvestre et al. (2003)."
    )

    message(
      "\nThis ambiguity occurs because the original classification associates different species within the same genus with different functional guilds, reflecting differences in their ecological habits, foraging behavior, nesting strategies, and habitat use."
    )

    message(
      "\nBecause identification was available only at the genus level, it was not possible to determine which guild best represents the taxa in the dataset."
    )

    message(
      "\nThe taxa were therefore assigned to an 'Ambiguous classification' category, and the possible guilds were recorded in the results table. Abundance was not duplicated."
    )

    message(
      "\nAffected taxa and possible classifications:"
    )

    print(
      ambiguous_records[
        ,
        c(
          "species",
          "abundance",
          "silvestre_guild",
          "silvestre_guild_candidates"
        )
      ]
    )

  }

  # ---------------------------------------------------------
  # Show results
  # ---------------------------------------------------------

  if (verbose) {

    message(
      "\nGuild classification results (first 6 rows):"
    )

    print(
      utils::head(species_df)
    )

  }

  # ---------------------------------------------------------
  # Step 3: Generate plots
  # ---------------------------------------------------------

  if (verbose) {
    message("Step 3: Generating plots...")
  }

  # Internal function to create plots
  create_plot <- function(
    data,
    guild_col,
    title_text
  ) {

    # Exclude unassigned taxa (e.g., DataDeficient) from guild proportions.
    # Their status and notes remain available in the returned table.
    keep <- !is.na(data[[guild_col]]) & nzchar(as.character(data[[guild_col]]))
    data <- data[keep, , drop = FALSE]

    if (nrow(data) == 0) {
      return(ggplot2::ggplot() + ggplot2::labs(
        title = title_text,
        subtitle = "No taxa with an assigned guild",
        x = "Functional Guild",
        y = "Proportion"
      ) + ggplot2::theme_classic())
    }

    plot_data <- data %>%
      dplyr::group_by(
        !!rlang::sym(guild_col)
      ) %>%
      dplyr::summarise(
        total = sum(abundance),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        prop = total / sum(total)
      )

    ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = stats::reorder(
          !!rlang::sym(guild_col),
          prop
        ),
        y = prop,
        fill = !!rlang::sym(guild_col)
      )
    ) +

      ggplot2::geom_col(
        color = "black",
        width = 0.7
      ) +

      ggplot2::coord_flip() +

      ggplot2::scale_y_continuous(
        labels = scales::percent_format(
          accuracy = 1
        )
      ) +

      ggplot2::scale_x_discrete(
        labels = function(x) {
          stringr::str_wrap(
            x,
            width = 45
          )
        }
      ) +

      ggplot2::labs(
        title = title_text,
        x = "Functional Guild",
        y = "Proportion"
      ) +

      ggplot2::theme_classic() +

      ggplot2::theme(
        legend.position = "none",

        axis.text.y = ggplot2::element_text(
          size = 9
        ),

        axis.text.x = ggplot2::element_text(
          size = 9
        ),

        axis.title = ggplot2::element_text(
          size = 11
        ),

        plot.title = ggplot2::element_text(
          hjust = 0.5,
          size = 12,
          face = "bold"
        ),

        panel.grid = ggplot2::element_blank(),

        axis.line = ggplot2::element_line(
          color = "black"
        )
      )

  }

  # ---------------------------------------------------------
  # Generate plots for each classification system
  # ---------------------------------------------------------

  p1 <- create_plot(
    species_df,
    "antclassify_guild",
    "Functional Guilds - AntClassify"
  )

  p2 <- create_plot(
    species_df,
    "silva_guild",
    "Functional Guilds - Silva et al. (2015)"
  )

  p3 <- create_plot(
    species_df,
    "delabie_guild",
    "Functional Guilds - Delabie et al. (2000)"
  )

  p4 <- create_plot(
    species_df,
    "silvestre_guild",
    "Functional Guilds - Silvestre et al. (2003)"
  )

  # ---------------------------------------------------------
  # Print plots if requested
  # ---------------------------------------------------------

  if (plot) {

    print(p1)
    print(p2)
    print(p3)
    print(p4)

  }

  # ---------------------------------------------------------
  # References
  # ---------------------------------------------------------

  if (verbose) {

    message(
      "\nGuild classification sources: Delabie et al. (2000), ",
      "Silvestre et al. (2003),\n",
      "Silva et al. (2015), and AntClassify internal database.\n",
      "Full citations are available in the package documentation: ",
      "?assign_guild_ants\n"
    )

  }

  # ---------------------------------------------------------
  # Return results
  # ---------------------------------------------------------

  # propagate_gbif_metadata: copy GBIF metadata attrs to the returned table
  for (.a in c("gbif_access_date", "gbif_backbone_uuid",
                "gbif_backbone_doi", "rgbif_version")) {
    .v <- attr(comm, .a)
    if (!is.null(.v)) attr(species_df, .a) <- .v
  }

  invisible(
    list(
      table = species_df,
      plots = list(
        p1,
        p2,
        p3,
        p4
      )
    )
  )

}
