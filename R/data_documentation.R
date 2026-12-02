#' Internal datasets used by AntClassify
#'
#' The datasets distributed with AntClassify include functional
#' guild, rarity, exotic status and endemic status resources.
#' Their classifications represent independent systems.
#'
#' The generic_db database contains the primary AntClassify
#' guild assignment and associated metadata. DataDeficient taxa
#' have NA in guild and are excluded from guild-proportion plots.
#'
#' @format
#' \describe{
#' \item{delabie_db}{27 rows and 2 columns: target and guild.}
#' \item{endemic_db}{49 rows and 2 columns: species and status.}
#' \item{generic_db}{48 rows and 5 columns: target, guild,
#' guild_status, guild_notes, and foraging_strategy.}
#' \item{rarity_db}{120 rows and 3 columns: species, assessed, and rarity_form.}
#' \item{silva_db}{58 rows and 2 columns: target and guild.}
#' \item{silvestre_db}{66 rows and 2 columns: target and guild.}
#' }
#'
#' @keywords datasets internal
"delabie_db"
#' @rdname delabie_db
"endemic_db"
#' @rdname delabie_db
"generic_db"
#' @rdname delabie_db
"rarity_db"
#' @rdname delabie_db
"silva_db"
#' @rdname delabie_db
"silvestre_db"

#' Exotic ant species recorded in Brazil
#'
#' A curated list of exotic ant species recorded in Brazil, compiled from
#' Wong et al. (2023) and Vieira (2025).
#'
#' @format A data frame with 25 rows and 6 columns:
#' \describe{
#'   \item{species}{Character. Species name.}
#'   \item{source}{Character. Source reference(s): "Wong et al. 2023", "Vieira 2025", or both.}
#'   \item{native_in_some_brazil_regions}{Logical. TRUE if the species is native in some Brazilian regions and exotic in others (e.g., Wasmannia auropunctata, Nylanderia fulva).}
#'   \item{in_bertelsmeier_2017}{Logical. TRUE if the species appears in Bertelsmeier et al. (2017) global compilation of alien ants. NA if not yet cross-checked.}
#'   \item{in_gabi}{Logical. TRUE if the species appears in the Global Ant Biodiversity Informatics (GABI) database as alien. NA if not yet cross-checked.}
#'   \item{in_antmaps}{Logical. TRUE if the species appears in antmaps.org as exotic outside its native range. NA if not yet cross-checked.}
#' }
#' @details The database is versioned (attr(exotic_db, "version")).
#' Current version: 2.0.0.
#'
#' @references
#' Wong, M. K. L., Guenard, B., & Economo, E. P. (2023). The global spread and invasion capacities of alien ants. Current Biology, 33(3), 566-571.
#'
#' Vieira, V. B. (2025). Quem sao e onde estao as formigas exoticas do Brasil? Master's thesis, Universidade Federal do Parana, Curitiba, Brazil.
#'
#' @source \doi{10.6084/m9.figshare.21666191}
"exotic_db"
