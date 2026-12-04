#' Year of the last stand-replacing disturbance, from NFDB, NBAC, CanLaD, NTEMS and Pre-CanLaD
#'
#' For [prepInputsStandAgeMap()] (its `firePerimeters`) and `Biomass_borealDataPrep`, which set stand age to
#' `dataYear` minus this year. Each source decides a different period, the one where it agrees best with
#' later SCANFI stand ages and biomass (an ELF 4.3 check of every forest pixel, 1950-2024), and where the
#' resulting ages best predict canopy height on held-out pixels (five ELFs). With all five `sources` (the
#' default, `"all"`):
#'
#' * from `canladStart` (1985): CanLaD (Canada Landsat Disturbance, 30 m) or NTEMS (UBC/CFS Landsat wildfire and
#'   harvest years, 30 m, 1985-2022). A pixel burned when at least `minFraction` of its CanLaD cells are
#'   wildfire (class 1, which CanLaD confirms with NBAC) in a year or the next (a late fire shows in the next
#'   summer's image), or at least `minFraction` of its NTEMS cells are wildfire in one year. A CanLaD fire's
#'   year is that of an NFDB or NBAC polygon over the pixel in those two years, else NTEMS's year when within a
#'   year, else CanLaD's. A pixel was cut when at least `minFraction` of its cells are CanLaD harvest
#'   (`harvestClasses`) or NTEMS harvest. An NTEMS event within a year of a CanLaD one on the same pixel is the
#'   same event. With `polygonAgreement = TRUE` (default), a fire also counts where NFDB and NBAC polygons of
#'   the same year both cover the pixel and neither Landsat record saw it (no disturbance within a year): in
#'   ELF 4.3 such pixels were as short in 2022 as fires all three records saw. One polygon set alone does not
#'   count: where CanLaD saw no fire, SCANFI showed a young stand after only 6-14% of them, and stands under
#'   NFDB-only polygons were mostly tall in 2022 (unburned islands, which NBAC maps and NFDB does not). Adding
#'   NTEMS to CanLaD improved held-out height prediction in all five test ELFs;
#' * `agreeFrom` (1972) to `canladStart - 1`: Pre-CanLaD (Landsat disturbance 1950-1984, 30 m, part of SCANFI
#'   v2), the same way: at least `minFraction` of the pixel's cells are fire (`preCanladFireTypes`) or harvest
#'   (`preCanladHarvestTypes`) of one year. Its fire years are already corrected to NFDB or NBAC. Polygons
#'   alone do not count: 3-10 years after a 1972-1984 fire that NFDB and NBAC both mapped but Pre-CanLaD did
#'   not, SCANFI biomass was 38 t/ha, against 17 t/ha where Pre-CanLaD agreed (58 t/ha in unburned forest).
#'   Pre-CanLaD keeps one disturbance per cell, the last before 1985;
#' * before `polygonsBefore` (default `agreeFrom`, 1972): Pre-CanLaD or an NFDB polygon. No record does well
#'   here (against provincial inventory stand origins of 1950-1971, every rule found 14% or fewer), so both are
#'   used. In the southern interior BC mountains, 1950-1971 NFDB outlines that Pre-CanLaD does not see were
#'   mostly older forest by VRI age (41% fitted the fire, against 81% where Pre-CanLaD saw it), so a region
#'   can count Pre-CanLaD alone from 1950 with `polygonsBefore = 1950`; polygons before it still count.
#'
#' Without `"PreCanLaD"`, the polygons decide before `canladStart`: before `agreeFrom` (1972) an NFDB
#' polygon, then NFDB and NBAC polygons of the same year (or the one polygon source given). Without
#' `"CanLaD"` and `"NTEMS"`, the polygons decide from `canladStart` the same way.
#'
#' Prescribed burns are dropped from NFDB and NBAC unless `prescribed = TRUE`. Kept, they count where the
#' rule counts any polygon: from `canladStart` only where a Landsat record sees the fire (or, with
#' `polygonAgreement`, where both polygon sets map it).
#'
#' Harvest comes from the Landsat records in `harvest` (default all of CanLaD, NTEMS and Pre-CanLaD that are
#' in `sources`), or from a layer of harvest years such as provincial cutblocks, which then replaces them
#' and counts as it is.
#'
#' Regions differ. The rule tested in the southern interior BC mountains (Turner, 2026, for the caribou
#' cumulative effects tool) is `sources = "all", polygonAgreement = FALSE, polygonsBefore = 1950,
#' prescribed = TRUE`, with BC cutblocks as `harvest`: there NFDB and NBAC share BC's own perimeters, and fire
#' only the two polygon sets map was 75% unburned or low severity.
#'
#' For 30 m output, as a finer step before coarsening, pass a 30 m `rasterToMatch`; `minFraction` then
#' has no effect for the 30 m records.
#'
#' @template rasterToMatch
#' @param latestYear the year ages are for (`dataYear`): later disturbances are ignored.
#' @param destinationPath where the downloads go.
#' @param earliestYear disturbances before this year are ignored.
#' @param sources the records to use: any of `"NFDB"`, `"NBAC"`, `"CanLaD"`, `"NTEMS"` and `"PreCanLaD"`, or
#'   `"all"` for all five.
#' @param nfdbURL,nbacURL the NFDB and NBAC polygon archives (`NULL`: that source is not used).
#'   The defaults of these URL and file arguments come from [inputsTable()].
#' @param canladURL folder of CanLaD's annual rasters, or `NULL` for files already in `destinationPath`.
#' @param canladFile one year's CanLaD file name, with `%d` for the year.
#' @param canladStart,agreeFrom see above.
#' @param fireClasses,harvestClasses CanLaD classes counted as stand-replacing fire and harvest.
#' @param preCanladURL folder of the Pre-CanLaD rasters, or `NULL` for files already in `destinationPath`.
#' @param preCanladFiles the Pre-CanLaD disturbance year and type rasters, named `year` and `type`.
#' @param preCanladFireTypes,preCanladHarvestTypes Pre-CanLaD types counted as stand-replacing fire and
#'   harvest (2 fire, 3 harvest, 4 insect).
#' @param ntemsURL folder of the NTEMS zip archives, or `NULL` for `.tif` files already in `destinationPath`.
#' @param ntemsFiles the NTEMS wildfire and harvest year products (file names without extension), named `fire`
#'   and `harvest`.
#' @param polygonAgreement from `polygonAgreementFrom`, also count NFDB and NBAC polygons of the same year that both cover
#'   a pixel, when `"NFDB"`, `"NBAC"` and a Landsat record (`"CanLaD"` or `"NTEMS"`) are in `sources`. `FALSE`
#'   with `sources = c("NFDB", "NBAC", "CanLaD")` gives the rule of LandR 1.2.0.9067.
#' @param minFraction share of a pixel's CanLaD, NTEMS or Pre-CanLaD cells that must be disturbed.
#' @param byYear `TRUE` returns every disturbance, not only the last (for a time since disturbance that ages
#'   between data years, e.g. fireSense's `youngAge`).
#' @param polygonsBefore before this year an NFDB polygon counts even where Pre-CanLaD sees no disturbance.
#'   `1950` (or `earliestYear`) counts Pre-CanLaD alone from 1950; `canladStart` (1985) counts NFDB polygons
#'   through 1984.
#' @param polygonAgreementFrom the first year of `polygonAgreement` (default `canladStart`). `1972` (NBAC's
#'   first year) also counts, in 1972-1984, a fire both polygon sets map where Pre-CanLaD saw none.
#' @param prescribed keep prescribed burns in NFDB and NBAC (`FALSE`: drop them).
#' @param harvest where harvest comes from: `NULL` (all of `"CanLaD"`, `"NTEMS"` and `"PreCanLaD"` that are in
#'   `sources`), any of those three (`character(0)` for none), or a layer of harvest years that replaces them:
#'   polygons (`SpatVector` or `sf`, e.g. BC's consolidated cutblocks) with the year in `harvestField`, or a
#'   `SpatRaster` of harvest years.
#' @param harvestField the year field of `harvest` polygons.
#' @param unknownYear the year given to Pre-CanLaD disturbances of unknown year (999); its readme says 1955.
#' @param withType `TRUE` also returns the type of the last disturbance: a second layer, `type`, 1 fire and 2
#'   harvest (fire when both happened in that year).
#'
#' @return A `SpatRaster` on `rasterToMatch` of the year of each pixel's last stand-replacing disturbance at
#'   or before `latestYear`, `NA` where there was none; with `withType = TRUE`, two layers, `year` and `type`. With `byYear = TRUE`, a list named by year of the
#'   disturbed pixels (cell numbers of `rasterToMatch`), as [disturbancesByYear()] gives.
#'
#' @export
prepInputsDisturbanceYear <- function(
    rasterToMatch, latestYear, destinationPath, earliestYear = 1950L, sources = "all",
    nfdbURL = .input("nfdb"), nbacURL = .input("nbac"),
    canladURL = dirname(.input("canlad")), canladFile = .input("canlad", "target_file"),
    canladStart = 1985L, agreeFrom = 1972L, fireClasses = 1L, harvestClasses = c(2L, 5L),
    preCanladURL = dirname(.input("precanlad_year")),
    preCanladFiles = c(year = .input("precanlad_year", "target_file"),
                       type = .input("precanlad_type", "target_file")),
    preCanladFireTypes = 2L, preCanladHarvestTypes = 3L,
    ntemsURL = dirname(.input("ntems_fire")),
    ntemsFiles = c(fire = sub("\\.tif$", "", .input("ntems_fire", "target_file")),
                   harvest = sub("\\.tif$", "", .input("ntems_harvest", "target_file"))),
    polygonAgreement = TRUE, minFraction = 0.5, byYear = FALSE, polygonsBefore = agreeFrom,
    polygonAgreementFrom = canladStart, prescribed = FALSE, harvest = NULL, harvestField = "HARVEST_YEAR", unknownYear = 1955L, withType = FALSE) {
  latestYear <- as.integer(latestYear)
  landsatHarvest <- c("CanLaD", "NTEMS", "PreCanLaD")
  if (inherits(harvest, "sf")) harvest <- terra::vect(harvest)
  if (is.null(harvest)) {
    harvestFrom <- landsatHarvest
  } else if (is.character(harvest)) {
    bad <- setdiff(harvest, landsatHarvest)
    if (length(bad)) stop("harvest must be NULL, any of \"CanLaD\", \"NTEMS\", \"PreCanLaD\", or a harvest layer; got ",
                          paste0("\"", bad, "\"", collapse = ", "))
    harvestFrom <- harvest
  } else if (inherits(harvest, c("SpatVector", "SpatRaster"))) {
    harvestFrom <- character(0)
  } else {
    stop("harvest must be NULL, a character vector, a SpatVector (or sf) or a SpatRaster")
  }
  sources <- .disturbanceSources(sources)
  polyYears <- function(url, src) {
    if (is.null(url) || !src %in% sources) return(list())
    .polygonYears(url, destinationPath, rasterToMatch, latestYear, earliestYear, prescribed)
  }
  ## pixels with at least minFraction of their fine cells TRUE in a logical raster
  frac <- function(x) {
    v <- terra::values(terra::project(x, rasterToMatch, method = "average"), mat = FALSE)
    which(!is.na(v) & v >= minFraction)
  }
  canladYears <- if ("CanLaD" %in% sources && latestYear >= canladStart) seq(canladStart, latestYear + 1L) else integer(0)
  canlad <- lapply(canladYears, function(y) {
    f <- sprintf(canladFile, y)
    r <- tryCatch(reproducible::prepInputs(
      targetFile = f, url = if (is.null(canladURL)) NULL else paste(canladURL, f, sep = "/"),
      destinationPath = destinationPath, cropTo = rasterToMatch, projectTo = NA, maskTo = NA, writeTo = NULL),
      error = function(e) if (y > latestYear) NULL else stop(e)) # next year's file may not exist yet
    if (is.null(r)) return(list(fire = integer(0), harvest = integer(0)))
    cls <- function(k) terra::classify(r, cbind(as.integer(k), 1L), others = 0L)
    list(fire = frac(cls(fireClasses)), harvest = frac(cls(harvestClasses)))
  })
  names(canlad) <- canladYears
  preCanlad <- list(fire = list(), harvest = list())
  if ("PreCanLaD" %in% sources && earliestYear < canladStart) {
    rd <- function(f) reproducible::prepInputs(
      targetFile = f, url = if (is.null(preCanladURL)) NULL else paste(preCanladURL, f, sep = "/"),
      destinationPath = destinationPath, cropTo = rasterToMatch, projectTo = NA, maskTo = NA, writeTo = NULL)
    yr <- rd(preCanladFiles[["year"]])
    yv <- terra::values(yr, mat = FALSE)
    tv <- terra::values(rd(preCanladFiles[["type"]]), mat = FALSE)
    yv[yv %in% 999L] <- as.integer(unknownYear) # Pre-CanLaD's "unknown" year; its readme says to use 1955
    for (k in c("fire", "harvest")) {
      types <- if (k == "fire") preCanladFireTypes else preCanladHarvestTypes
      w <- which(yv >= earliestYear & yv < canladStart & yv <= latestYear & tv %in% types)
      preCanlad[[k]] <- .yearFractions(yv[w], w, yr, rasterToMatch, minFraction)
    }
  }
  ntems <- list(fire = list(), harvest = list())
  if ("NTEMS" %in% sources && latestYear >= canladStart) {
    for (k in c("fire", "harvest")) {
      f <- ntemsFiles[[k]]
      r <- reproducible::prepInputs(
        targetFile = paste0(f, ".tif"), archive = if (is.null(ntemsURL)) NULL else paste0(f, ".zip"),
        url = if (is.null(ntemsURL)) NULL else paste0(ntemsURL, "/", f, ".zip"),
        destinationPath = destinationPath, cropTo = rasterToMatch, projectTo = NA, maskTo = NA, writeTo = NULL)
      v <- terra::values(r, mat = FALSE) # 0: none
      w <- which(v >= canladStart & v <= latestYear)
      ntems[[k]] <- .yearFractions(v[w], w, r, rasterToMatch, minFraction)
    }
  }
  userHarvest <- .harvestYears(harvest, harvestField, rasterToMatch, earliestYear, latestYear, minFraction)
  byYr <- disturbancesByYear(
    latestYear = latestYear, nfdb = polyYears(nfdbURL, "NFDB"), nbac = polyYears(nbacURL, "NBAC"),
    canladFire = lapply(canlad, `[[`, "fire"),
    canladHarvest = if ("CanLaD" %in% harvestFrom) lapply(canlad, `[[`, "harvest") else list(),
    preCanladFire = preCanlad$fire,
    preCanladHarvest = if ("PreCanLaD" %in% harvestFrom) preCanlad$harvest else list(),
    ntemsFire = ntems$fire, ntemsHarvest = if ("NTEMS" %in% harvestFrom) ntems$harvest else list(),
    harvest = userHarvest, sources = sources, polygonAgreement = polygonAgreement,
    canladStart = canladStart, agreeFrom = agreeFrom, earliestYear = earliestYear,
    polygonsBefore = polygonsBefore, polygonAgreementFrom = polygonAgreementFrom, withType = withType)
  if (isTRUE(byYear)) {
    inRTM <- which(!is.na(terra::values(rasterToMatch, mat = FALSE)))
    return(lapply(byYr, intersect, inRTM))
  }
  out <- lastDisturbanceYear(terra::ncell(rasterToMatch), latestYear, byYr)
  r <- terra::mask(terra::rast(rasterToMatch, vals = out), rasterToMatch)
  if (!isTRUE(withType)) return(r)
  typ <- attr(byYr, "type")
  tv <- rep(NA_integer_, length(out))
  for (y in sort(as.integer(names(byYr)))) {
    k <- as.character(y)
    for (t in c(harvest = 2L, fire = 1L)) { # fire wins when a pixel has both in its last year
      pix <- typ[[if (t == 1L) "fire" else "harvest"]][[k]]
      pix <- pix[out[pix] %in% y]
      tv[pix] <- t
    }
  }
  r <- c(r, terra::mask(terra::rast(rasterToMatch, vals = tv), rasterToMatch))
  names(r) <- c("year", "type")
  r
}

#' @describeIn prepInputsDisturbanceYear the rule, on pixel indices: `nfdb`, `nbac`, `canladFire`,
#'   `canladHarvest`, `ntemsFire`, `ntemsHarvest`, `preCanladFire` and `preCanladHarvest` are lists named by
#'   year of the pixels each source flags that year. Returns a list named by year of the pixels the rule counts as disturbed that year (at or
#'   before `latestYear`).
#' @param nfdb,nbac,canladFire,canladHarvest,ntemsFire,ntemsHarvest,preCanladFire,preCanladHarvest see the
#'   description of `disturbancesByYear()`. `harvest` (here) is a list named by year of pixels from a harvest
#'   layer, which count as they are. With `withType = TRUE` the result has an attribute `type`, a list of two
#'   such lists, `fire` and `harvest`.
#' @export
disturbancesByYear <- function(latestYear, nfdb = list(), nbac = list(), canladFire = list(),
                               canladHarvest = list(), preCanladFire = list(), preCanladHarvest = list(),
                               ntemsFire = list(), ntemsHarvest = list(), sources = "all", polygonAgreement = TRUE, canladStart = 1985L, agreeFrom = 1972L, earliestYear = 1950L,
                               harvest = list(), polygonsBefore = agreeFrom, polygonAgreementFrom = canladStart,
                               withType = FALSE) {
  sources <- .disturbanceSources(sources)
  out <- list()
  typ <- list(fire = list(), harvest = list())
  add <- function(pix, y, type = "fire") {
    y <- rep_len(as.integer(y), length(pix))
    keep <- y <= latestYear & y >= earliestYear
    for (yy in unique(y[keep])) {
      k <- as.character(yy)
      p <- pix[keep & y == yy]
      out[[k]] <<- sort(union(out[[k]], p))
      if (isTRUE(withType)) typ[[type]][[k]] <<- sort(union(typ[[type]][[k]], p))
    }
  }
  get <- function(l, y) { x <- l[[as.character(y)]]; if (is.null(x)) integer(0) else x }
  bothPolys <- all(c("NFDB", "NBAC") %in% sources)
  polyPix <- function(y) {
    n <- if ("NFDB" %in% sources) get(nfdb, y) else integer(0)
    b <- if ("NBAC" %in% sources) get(nbac, y) else integer(0)
    if (y < agreeFrom) n else if (bothPolys) intersect(n, b) else union(n, b)
  }
  ## polygons decide a period when the raster source for it is not used
  polyYrs <- as.integer(union(names(nfdb), names(nbac)))
  landsat <- c("CanLaD", "NTEMS")[c("CanLaD", "NTEMS") %in% sources]
  polyYrs <- polyYrs[ifelse(polyYrs < canladStart, !"PreCanLaD" %in% sources, !length(landsat))]
  for (y in polyYrs) {
    pix <- polyPix(y)
    if (length(pix)) add(pix, y)
  }
  if ("PreCanLaD" %in% sources) {
    for (k in c("fire", "harvest")) {
      l <- if (k == "fire") preCanladFire else preCanladHarvest
      for (t in as.integer(names(l))) if (t < canladStart) add(get(l, t), t, k)
    }
  }
  ## an NTEMS event within a year of a CanLaD one on the same pixel is the same event
  nearIn <- function(pix, l, y) pix %in% c(get(l, y - 1L), get(l, y), get(l, y + 1L))
  useNtems <- "NTEMS" %in% sources
  ## before agreeFrom (1972) no record is good (in CASFRI inventories, every rule found <= 14% of 1950-1971 stand
  ## origins), so NFDB polygons count as well as Pre-CanLaD; one within a year of a Pre-CanLaD event is the same
  if ("PreCanLaD" %in% sources && "NFDB" %in% sources) {
    for (y in sort(as.integer(names(nfdb)))) {
      if (y >= polygonsBefore || y >= canladStart) next
      pix <- get(nfdb, y)
      pix <- pix[!nearIn(pix, out, y)]
      if (length(pix)) add(pix, y)
    }
  }
  if ("CanLaD" %in% sources) {
    for (t in as.integer(names(canladFire))) {
      pix <- get(canladFire, t)
      if (!length(pix)) next
      ## the fire's year: a polygon over the pixel that year, else the year before, else NTEMS's within a
      ## year (that year first), else CanLaD's
      polyNow <- union(get(nfdb, t), get(nbac, t))
      polyBefore <- union(get(nfdb, t - 1L), get(nbac, t - 1L))
      yr <- ifelse(pix %in% polyNow, t, ifelse(pix %in% polyBefore, t - 1L, NA_integer_))
      if (useNtems) for (d in c(0L, -1L, 1L)) yr[is.na(yr) & pix %in% get(ntemsFire, t + d)] <- t + d
      yr[is.na(yr)] <- t
      add(pix, yr)
    }
    for (t in as.integer(names(canladHarvest))) {
      pix <- get(canladHarvest, t)
      if (length(pix)) add(pix, t, "harvest")
    }
  }
  if (useNtems) {
    withCanlad <- "CanLaD" %in% sources
    for (k in list(list(ntemsFire, canladFire, "fire"), list(ntemsHarvest, canladHarvest, "harvest"))) {
      for (y in as.integer(names(k[[1]]))) {
        pix <- get(k[[1]], y)
        if (withCanlad) pix <- pix[!nearIn(pix, k[[2]], y)]
        if (y >= canladStart && length(pix)) add(pix, y, k[[3]])
      }
    }
  }
  ## NFDB and NBAC agreeing, where neither Landsat record saw a disturbance within a year
  if (isTRUE(polygonAgreement) && bothPolys && length(landsat)) {
    for (y in sort(as.integer(intersect(names(nfdb), names(nbac))))) {
      if (y < polygonAgreementFrom) next
      pix <- intersect(get(nfdb, y), get(nbac, y))
      pix <- pix[!nearIn(pix, out, y)]
      if (length(pix)) add(pix, y)
    }
  }
  ## a harvest layer supplied by the user (e.g. provincial cutblocks) counts as it is
  for (y in as.integer(names(harvest))) {
    pix <- get(harvest, y)
    if (length(pix)) add(pix, y, "harvest")
  }
  ord <- order(as.integer(names(out)))
  out <- out[ord]
  if (isTRUE(withType)) attr(out, "type") <- lapply(typ, function(l) l[order(as.integer(names(l)))])
  out
}

#' @describeIn prepInputsDisturbanceYear each pixel's last year in `byYear` (from `disturbancesByYear()`) at or
#'   before `latestYear`: an integer vector of length `n` (the number of pixels), `NA` where none.
#' @param n number of pixels.
#' @param byYear for `lastDisturbanceYear()`: a list named by year of pixels.
#' @export
lastDisturbanceYear <- function(n, latestYear, byYear) {
  out <- rep(NA_integer_, n)
  for (y in sort(as.integer(names(byYear)))) if (y <= latestYear) out[byYear[[as.character(y)]]] <- y
  out
}

## For a single-layer year raster r (Pre-CanLaD, NTEMS) on its own grid: the pixels of rasterToMatch with at
## least minFraction of their cells disturbed in each year, as a list named by year. year holds the years of
## the disturbed cells w of r. Each disturbed cell's centre is mapped to rasterToMatch once, rather than
## projecting one layer per year (38 projections of a national crop took > 25 min for ELF 4.3); a pixel's cell
## count is the area ratio, so undisturbed and NA cells count as undisturbed.
.yearFractions <- function(year, w, r, rasterToMatch, minFraction) {
  if (!length(w)) return(list())
  d <- .cellShares(year, w, r, rasterToMatch)[frac >= minFraction]
  data.table::setorderv(d, c("year", "pix"))
  lapply(split(d$pix, d$year), as.integer)
}

## The share of each pixel of rasterToMatch disturbed each year: a data.table of pix, year and frac (the
## pixel's disturbed cells of r over its cell count), for the disturbed cells w of r and their years.
.cellShares <- function(year, w, r, rasterToMatch) {
  xy <- terra::xyFromCell(r, w)
  if (!terra::same.crs(r, rasterToMatch))
    xy <- terra::project(xy, from = terra::crs(r), to = terra::crs(rasterToMatch))
  perPix <- prod(terra::res(rasterToMatch)) / prod(terra::res(r))
  d <- data.table::data.table(pix = as.integer(terra::cellFromXY(rasterToMatch, xy)), year = as.integer(year))
  d[!is.na(pix), .(frac = .N / perPix), by = c("pix", "year")]
}

## NFDB or NBAC polygons at url (prescribed burns dropped unless prescribed), as a list named by year of the
## pixels of rasterToMatch whose centre a polygon of that year covers, earliestYear to latestYear.
.polygonYears <- function(url, destinationPath, rasterToMatch, latestYear, earliestYear, prescribed = FALSE) {
  fires <- .readFirePolys(url = url, destinationPath = destinationPath, rasterToMatch = rasterToMatch,
                          latestYear = latestYear, urlPre1972 = .nfdbPre1972URL(url, earliestYear))$fires
  d <- as.data.frame(fires)
  keep <- .keepFires(d, earliestYear, prescribed)
  fires <- fires[which(keep), ]
  if (!identical(terra::crs(fires), terra::crs(rasterToMatch))) fires <- terra::project(fires, rasterToMatch)
  yrs <- sort(unique(as.integer(fires$YEAR)))
  stats::setNames(lapply(yrs, function(y)
    which(!is.na(terra::values(terra::rasterize(fires[fires$YEAR == y, ], rasterToMatch, field = 1),
                               mat = FALSE)))), yrs)
}

## A harvest layer given to prepInputsDisturbanceYear(harvest = ): the pixels of rasterToMatch harvested each
## year, as a list named by year. Polygons (e.g. BC cutblocks): pixels whose centre is in a polygon of that
## year, as for NFDB and NBAC. A raster of harvest years: pixels with at least minFraction of their cells
## harvested that year. Anything else (NULL, a character vector of Landsat records): an empty list.
.harvestYears <- function(harvest, harvestField, rasterToMatch, earliestYear, latestYear, minFraction) {
  if (inherits(harvest, "SpatVector")) {
    if (!harvestField %in% names(harvest)) stop("the harvest polygons have no field \"", harvestField, "\"")
    if (!terra::same.crs(harvest, rasterToMatch)) harvest <- terra::project(harvest, rasterToMatch)
    harvest <- terra::crop(harvest, rasterToMatch)
    yr <- suppressWarnings(as.integer(as.data.frame(harvest)[[harvestField]]))
    yrs <- sort(unique(yr[!is.na(yr) & yr >= earliestYear & yr <= latestYear]))
    return(stats::setNames(lapply(yrs, function(y)
      which(!is.na(terra::values(terra::rasterize(harvest[which(yr == y), ], rasterToMatch, field = 1),
                                 mat = FALSE)))), yrs))
  }
  if (inherits(harvest, "SpatRaster")) {
    harvest <- terra::crop(harvest, terra::project(terra::ext(rasterToMatch), terra::crs(rasterToMatch),
                                                   terra::crs(harvest)), snap = "out")
    v <- terra::values(harvest, mat = FALSE)
    w <- which(!is.na(v) & v >= earliestYear & v <= latestYear)
    return(.yearFractions(v[w], w, harvest, rasterToMatch, minFraction))
  }
  list()
}

## the records prepInputsDisturbanceYear() can use; "all" is every one
.disturbanceSourcesAll <- c("NFDB", "NBAC", "CanLaD", "NTEMS", "PreCanLaD")
.disturbanceSources <- function(sources) {
  if (identical(sources, "all")) return(.disturbanceSourcesAll)
  bad <- setdiff(sources, .disturbanceSourcesAll)
  if (length(bad) || !length(sources))
    stop("sources must be \"all\" or any of ", paste0("\"", .disturbanceSourcesAll, "\"", collapse = ", "),
         "; got ", paste0("\"", bad, "\"", collapse = ", "))
  unique(sources)
}

## The NFDB or NBAC records (a data.frame) to keep: from earliestYear, and prescribed burns only if asked.
.keepFires <- function(d, earliestYear, prescribed = FALSE) {
  keep <- d$YEAR >= earliestYear
  if (!isTRUE(prescribed) && "PRESCRIBED" %in% names(d)) keep <- keep & !.isPrescribed(d$PRESCRIBED)
  keep
}

## NFDB and NBAC mark prescribed burns differently (NFDB "PB"/"Y"/"TRUE", NBAC "true"); empty means not prescribed
.isPrescribed <- function(x) {
  x <- toupper(trimws(as.character(x)))
  !is.na(x) & x %in% c("TRUE", "T", "Y", "YES", "1", "PB")
}
