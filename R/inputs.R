#' The national inputs this package downloads
#'
#' One row per input: the fire polygons, Landsat disturbance maps and stand age maps that the
#' functions here read by default, with where each comes from. The columns follow the inputs
#' table of hsaCEtool (`name`, `title`, `theme`, `url`, `path`, `target_file`, `archive`,
#' `access`, `provider`, `terms`, `notes`), plus `year` (the year or years a row covers) and
#' `mirror` (a public copy of `url`; the SCANFI readers use it through [scanfiUrlRemap()]). A `%d` in `url` and
#' `target_file` stands for the year, for inputs with one file per year.
#'
#' `access` is `public` when anyone can download `url`, and `restricted` when `url` needs
#' permission (e.g., a shared Google Drive folder).
#'
#' The function defaults read their URLs from this table, so a moved file is fixed here once.
#' The table is `system.file("extdata", "inputs.csv", package = "forestInputs")`.
#'
#' @param name `NULL` for all rows, or the names of the rows to return.
#'
#' @return a `data.table`, one row per input, every column character, blank cells `NA`.
#'
#' @export
#' @examples
#' inputsTable()[, c("name", "year", "url")]
#' inputsTable("scanfi_age_v2")
inputsTable <- function(name = NULL) {
  tab <- data.table::fread(system.file("extdata", "inputs.csv", package = "forestInputs"),
                           colClasses = "character", na.strings = "")
  if (!is.null(name)) {
    bad <- setdiff(name, tab$name)
    if (length(bad)) {
      stop("Not in the inputs table: ", paste(bad, collapse = ", "), call. = FALSE)
    }
    keep <- tab$name %in% name
    tab <- tab[keep]
  }
  tab
}

#' The URL (or another field) of one input
#'
#' Where forestInputs, and LandR through it, download each input: one row of [inputsTable()].
#'
#' @param name the row's `name`.
#' @param field the column to return, `"url"` by default.
#' @param year the row's `year`, when `name` has a row per year.
#'
#' @return the field of the one row that matches; an error unless exactly one does.
#'
#' @export
#' @examples
#' inputsUrl("knn_biomass", year = 2011)
inputsUrl <- function(name, field = "url", year = NULL) {
  tab <- inputsTable(name)
  if (!is.null(year)) {
    keep <- tab$year %in% as.character(year)
    tab <- tab[keep]
  }
  if (nrow(tab) != 1L) {
    stop("The inputs table has ", nrow(tab), " rows for \"", name, "\"",
         if (!is.null(year)) paste0(" in ", year), call. = FALSE)
  }
  tab[[field]]
}
