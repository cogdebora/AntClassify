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
#' @details Every database carries a version identifier in
#' \code{attr(x, "version")}, which is also printed by the
#' classification functions when \code{verbose = TRUE}. Current versions:
#' \code{generic_db} 1.0.0, \code{rarity_db} 2.0.0, \code{exotic_db} 2.0.0,
#' \code{delabie_db} 1.0.0, \code{silvestre_db} 1.0.0, \code{silva_db} 1.0.0,
#' and \code{endemic_db} 1.0.0. The copies exported by \code{data()} are
#' identical to the copies used internally by the classification functions.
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
#' @format A data frame with 25 rows and 9 columns:
#' \describe{
#'   \item{species}{Character. Species name.}
#'   \item{source}{Character. Source reference(s): "Wong et al. 2023", "Vieira 2025", or both.}
#'   \item{native_in_some_brazil_regions}{Logical. TRUE if the species is native in some Brazilian regions and exotic in others (e.g., Wasmannia auropunctata, Nylanderia fulva).}
#'   \item{gabi_records}{Integer. Number of occurrence records in the GABI release of 18 January 2020. GABI holds native-range records only.}
#'   \item{gabi_native_brazil}{Logical. TRUE if GABI contains native-range records in Brazil.}
#'   \item{in_bertelsmeier_2017}{Logical. TRUE if the species appears in the global compilation of established alien ants of Bertelsmeier et al. (2017).}
#'   \item{wong2023_records}{Integer. Number of records in Wong et al. (2023).}
#'   \item{wong2023_brazil}{Logical. TRUE if Wong et al. (2023) records the species as alien in a Brazilian region.}
#'   \item{cross_check_note}{Character. Note recorded where the cross-check flagged a discrepancy; \code{NA} otherwise.}
#' }
#' @details The database is versioned (attr(exotic_db, "version")).
#' Current version: 3.0.1. Every entry was cross-checked against three
#' independent sources: the GABI database (native ranges; Guénard et al.
#' 2017), which underlies antmaps.org; Wong et al. (2023); and Bertelsmeier
#' et al. (2017). All 25 species occur in all three, except two
#' (\emph{Cardiocondyla obscurior} and \emph{Technomyrmex vitiensis}) that are
#' absent from Bertelsmeier et al. (2017).
#'
#' @references
#' Wong, M. K. L., Guenard, B., & Economo, E. P. (2023). The global spread and invasion capacities of alien ants. Current Biology, 33(3), 566-571.
#'
#' Vieira, V. B. (2025). Quem sao e onde estao as formigas exoticas do Brasil? Master's thesis, Universidade Federal do Parana, Curitiba, Brazil.
#'
#' Guénard, B., Weiser, M., Gomez, K., Narula, N., & Economo, E. P. (2017). The Global Ant Biodiversity Informatics (GABI) database: synthesizing data on the geographic distributions of ant species. Myrmecological News, 24, 83-89.
#'
#' Bertelsmeier, C., Ollier, S., Liebhold, A., & Keller, L. (2017). Recent human history governs global ant invasion dynamics. Nature Ecology & Evolution, 1, 0184.
#'
#' @source \doi{10.6084/m9.figshare.21666191}
"exotic_db"

#' Ant assemblages along a land-use gradient in the Brazilian Atlantic Forest
#'
#' A real, published multi-site community matrix, provided to illustrate the
#' multi-site pipeline (\code{\link{antclassify_community}}) on field data.
#' It contains 20 sampling sites and 105 ant species (9,381 individuals)
#' collected with pitfall traps in the Parque Estadual do Rio Doce,
#' municipality of Marlieria, Minas Gerais, Brazil. The sites span four
#' habitats, from primary forest to secondary-forest edge, and therefore
#' provide a real land-use gradient rather than a single assemblage.
#'
#' Unlike \code{\link{ant_community}}, which is a small simulated set used to
#' demonstrate every branch of the classification functions, this dataset
#' contains field counts. It has no exotic species and no species from the
#' Atlantic Forest endemic list, which is expected for a well-preserved
#' forest reserve: those demonstrations are provided by \code{ant_community}.
#'
#' @format A data frame with 20 rows (sites) and 105 columns (species
#'   abundances). Row names are the original site codes. Site-level habitat
#'   and disturbance are stored in \code{attr(x, "habitat")} and
#'   \code{attr(x, "disturbance")}.
#'
#' @details The subset was extracted from ATLANTIC ANTS (Silva et al. 2022),
#' keeping the records contributed by Coelho and Ribeiro (2006), all of which
#' share a single sampling method (pitfall traps) and a single landscape.
#' Abundances were summed across traps within each site. Morphospecies are
#' retained under their original codes (e.g. \emph{Camponotus} sp01); because
#' they are not identified to species, guild assignment for them is made at
#' the genus level, and rarity, endemic and exotic classification cannot be
#' resolved for them.
#'
#' @source Silva, R. R. et al. (2022) ATLANTIC ANTS: a data set of ants in
#'   Atlantic Forests of South America. \emph{Ecology}, 103(2), e03580.
#'   \doi{10.1002/ecy.3580}. Abundance records from Coelho, I. R. and
#'   Ribeiro, S. P. (2006).
#'
#' @examples
#' data(atlantic_ants)
#' dim(atlantic_ants)
#' table(attr(atlantic_ants, "habitat"))
"atlantic_ants"
