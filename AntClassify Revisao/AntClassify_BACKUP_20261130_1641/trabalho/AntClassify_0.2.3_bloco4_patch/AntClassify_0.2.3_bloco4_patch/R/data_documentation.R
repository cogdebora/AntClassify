#' Internal datasets used by AntClassify.
#'
#' The generic_db table includes the primary trophic guild (`guild`),
#' assignment status (`guild_status`: Assigned, AssignedWithNotes, or
#' DataDeficient), explanatory notes (`guild_notes`), and foraging strategy
#' (`foraging_strategy`). DataDeficient taxa have `NA` in `guild` and are
#' excluded from AntClassify guild-proportion plots.
#'
#' @format Data frames
#' @keywords internal
"delabie_db"

#' @rdname delabie_db
"endemic_db"

#' @rdname delabie_db
"exotic_db"

#' @rdname delabie_db
"generic_db"

#' @rdname delabie_db
"rarity_db"

#' @rdname delabie_db
"silva_db"

#' @rdname delabie_db
"silvestre_db"

