#' Stand age from the last disturbance and a forest inventory
#'
#' Stand age in `year` for each cell, from the year and type of its last stand-replacing disturbance (e.g. from
#' [prepInputsDisturbanceYear()] with `withType = TRUE`) and the stand origin year of a forest inventory (e.g. a
#' provincial inventory's projected date minus its projected age), with a second source of origin years (e.g.
#' SCANFI) where the inventory has none. Works on plain vectors, one value per cell, so the caller can read rasters
#' in blocks.
#'
#' For each cell:
#'
#' * with a disturbance at or before `year`: `year` minus the disturbance year, except where the inventory
#'   photographed the stand after the disturbance (`photoYear > lastYear`) and dates its origin more than `olderBy`
#'   years before it (`origin < lastYear - olderBy`), and the disturbance type is in `keepOlderTypes`. There the stand
#'   is taken to have survived it (e.g. a patch left uncut inside a cutblock), and the inventory's age is kept;
#' * without one: `year` minus the inventory's origin, else minus `fallbackOrigin`. An origin after `year` is not
#'   used (the stand was replaced after `year` by a disturbance not in the record, so its age in `year` is unknown):
#'   the next source is tried, and the age is `NA` if none is left.
#'
#' @param year the year ages are for.
#' @param lastYear year of each cell's last stand-replacing disturbance at or before `year`, `NA` where there was
#'   none.
#' @param lastType type of that disturbance: `"fire"` or `"harvest"`, or the codes of [prepInputsDisturbanceYear()]
#'   (1 fire, 2 harvest). Only needed with `keepOlderTypes`.
#' @param origin inventory stand origin year of each cell (`NA` where the inventory has none).
#' @param photoYear year the inventory's description of the stand was made (e.g. photo or reference year).
#' @param fallbackOrigin origin year from a second source, used where `origin` is `NA` or after `year` and there was
#'   no disturbance.
#' @param keepOlderTypes disturbance types after which an older inventory stand is kept (see above); `character(0)`
#'   never keeps it.
#' @param olderBy years by which the inventory's origin must precede the disturbance for the stand to be kept.
#'
#' @return A `data.table` with one row per cell: `age` (integer years, `NA` where unknown) and `source`, where the
#'   age came from: `"disturbance"`, `"inventoryAfterDisturbance"` (the older stand was kept), `"inventory"`,
#'   `"fallback"`, or `NA`.
#'
#' @examples
#' standAgeFromEvents(
#'   year = 2020,
#'   lastYear = c(2000, 2000, NA, NA),
#'   lastType = c("harvest", "fire", NA, NA),
#'   origin = c(1900, 1900, 1950, NA),
#'   photoYear = c(2010, 2010, 2010, NA),
#'   fallbackOrigin = c(NA, NA, NA, 1980)
#' )
#' @export
standAgeFromEvents <- function(year, lastYear, lastType = NULL, origin = NULL, photoYear = NULL,
                               fallbackOrigin = NULL, keepOlderTypes = "harvest", olderBy = 5L) {
  stopifnot(length(year) == 1, !is.na(year), length(olderBy) == 1, !is.na(olderBy))
  year <- as.integer(year)
  n <- length(lastYear)
  lastYear <- as.integer(lastYear)
  if (any(lastYear > year, na.rm = TRUE)) {
    stop("standAgeFromEvents(): lastYear must be at or before year (", year, ")", call. = FALSE)
  }
  asCells <- function(x, name) {
    if (is.null(x)) return(rep(NA_integer_, n))
    if (length(x) != n) stop("standAgeFromEvents(): ", name, " must have one value per cell, as lastYear",
                             call. = FALSE)
    as.integer(x)
  }
  origin <- asCells(origin, "origin")
  photoYear <- asCells(photoYear, "photoYear")
  fallbackOrigin <- asCells(fallbackOrigin, "fallbackOrigin")
  if (length(keepOlderTypes)) {
    if (is.null(lastType)) stop("standAgeFromEvents(): keepOlderTypes needs lastType", call. = FALSE)
    if (length(lastType) != n) stop("standAgeFromEvents(): lastType must have one value per cell, as lastYear",
                                    call. = FALSE)
    if (is.numeric(lastType)) lastType <- c("fire", "harvest")[match(lastType, 1:2)]
    if (is.numeric(keepOlderTypes)) keepOlderTypes <- c("fire", "harvest")[match(keepOlderTypes, 1:2)]
  }

  age <- rep(NA_integer_, n)
  source <- rep(NA_character_, n)

  ## disturbed: years since the disturbance, or the inventory's age where an older stand survived it
  dist <- !is.na(lastYear)
  age[dist] <- year - lastYear[dist]
  source[dist] <- "disturbance"
  if (length(keepOlderTypes)) {
    kept <- dist & lastType %in% keepOlderTypes & !is.na(photoYear) & photoYear > lastYear &
      !is.na(origin) & origin < lastYear - as.integer(olderBy)
    age[kept] <- year - origin[kept]
    source[kept] <- "inventoryAfterDisturbance"
  }

  ## undisturbed: the inventory's origin, else the fallback, if not after year
  inv <- !dist & !is.na(origin) & origin <= year
  age[inv] <- year - origin[inv]
  source[inv] <- "inventory"
  fb <- !dist & !inv & !is.na(fallbackOrigin) & fallbackOrigin <= year
  age[fb] <- year - fallbackOrigin[fb]
  source[fb] <- "fallback"

  data.table::data.table(age = age, source = source)
}
