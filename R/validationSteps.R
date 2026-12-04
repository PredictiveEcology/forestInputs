## The first three steps of validateStandInputs(): 30 m records, the pixel-year events table, and the
## held-out height test of stand-age strategies. Plots and inventory are in validationPlots.R.

#' @describeIn validateStandInputs 30 m crops over the template: CanLaD annual
#'   (`canladYears`), Pre-CanLaD year and type, NTEMS fire, harvest and canopy height 2022, and (with
#'   `vriSource`) the BC VRI polygon-ID grid and attribute table from Julie Turner's `hsaCEtool`
#'   (`read_vri_species()` then `vri_release_grid()`, unchanged). CanLaD and Pre-CanLaD are read over
#'   the network for the template's window only; NTEMS is read from `ntemsPath`, downloaded there first
#'   if missing. Returns the paths of the files written.
#' @export
validationRecords <- function(templateRaster, outputPath, ntemsPath, canladYears = 1985:2023,
                              vriSource = NULL) {
  tmpl <- .asRast(templateRaster)
  .mkdir(outputPath)
  files <- c(precanlad_year = file.path(outputPath, "precanlad_year.tif"),
             precanlad_type = file.path(outputPath, "precanlad_type.tif"))
  .cropRemote(.input("precanlad_year"), tmpl, files[["precanlad_year"]])
  .cropRemote(.input("precanlad_type"), tmpl, files[["precanlad_type"]])
  canlad <- stats::setNames(file.path(outputPath, sprintf("canlad_%d.tif", canladYears)), paste0("canlad_", canladYears))
  for (k in seq_along(canladYears)) .cropRemote(sprintf(.input("canlad"), canladYears[k]), tmpl, canlad[[k]])
  files <- c(files, canlad)
  ## NTEMS onto the 30 m grid of the template's extent (as gdalwarp -te -tr 30 -r near)
  grid30 <- terra::rast(terra::ext(tmpl), resolution = 30, crs = terra::crs(terra::rast(canlad[[1]])))
  for (nm in c("ntems_fire", "ntems_harvest", "ntems_height")) {
    out <- file.path(outputPath, paste0(nm, ".tif"))
    files[[nm]] <- out
    if (file.exists(out)) next
    r <- terra::rast(.localInput(nm, ntemsPath))
    e <- terra::project(terra::ext(grid30), terra::crs(grid30), terra::crs(r))
    x <- terra::crop(r, e + 1000)
    part <- paste0(out, ".part.tif")
    terra::project(x, grid30, method = "near", filename = part, overwrite = TRUE,
                   datatype = terra::datatype(r)[1], gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
    file.rename(part, out)
  }
  if (!is.null(vriSource)) files <- c(files, .vriGrid(vriSource, canlad[[1]], outputPath))
  .writeInputsUsed(outputPath, "records", c("canlad", "precanlad_year", "precanlad_type", "ntems_fire",
                                            "ntems_harvest", "ntems_height", if (!is.null(vriSource)) "vri_r1"),
                   years = list(canlad = range(canladYears)),
                   local = list(ntems_fire = ntemsPath, ntems_harvest = ntemsPath, ntems_height = ntemsPath,
                                vri_r1 = vriSource))
  files
}

## BC VRI on the 30 m grid with hsaCEtool, unchanged: the polygons over the grid (her default columns, the
## second species' age, and the harvest and disturbance fields), then the polygon-ID raster and attribute table.
## The intermediate GeoPackage (GBs) is removed once both are written.
.vriGrid <- function(vriSource, grid30file, outputPath) {
  .need("hsaCEtool", "to read BC VRI", github = "JWTurn/hsaCEtool")
  .need("sf", "to read BC VRI")
  .need("nanoparquet", "to read the VRI attribute table")
  release <- as.integer(.input("vri_r1", "year"))
  out <- c(vri_id = file.path(outputPath, sprintf("vri_%d_id.tif", release)),
           vri_polygons = file.path(outputPath, sprintf("vri_%d_polygons.parquet", release)))
  if (all(file.exists(out))) return(out)
  gpkg <- file.path(outputPath, sprintf("vri_%d.gpkg", release))
  cols <- c(eval(formals(hsaCEtool::read_vri_species)$columns), "PROJ_AGE_2", "HARVEST_DATE",
            "EARLIEST_NONLOGGING_DIST_TYPE", "EARLIEST_NONLOGGING_DIST_DATE", "LINE_7B_DISTURBANCE_HISTORY")
  r <- terra::rast(grid30file)
  src <- if (file.exists(vriSource)) normalizePath(vriSource) else vriSource # GDAL does not expand ~
  hsaCEtool::read_vri_species(src, terra::as.polygons(terra::ext(r), crs = terra::crs(r)), gpkg,
                              target_file = .input("vri_r1", "target_file"), layer = "VEG_COMP_LYR_R1_POLY",
                              columns = cols, cache = dirname(src), release = release)
  hsaCEtool::vri_release_grid(gpkg, release, grid30file, outputPath)
  unlink(gpkg)
  out
}

#' @describeIn validateStandInputs the records as one table: for each forest pixel of the template
#'   (`i`, its row among the template's forest pixels: biomass above 0) and year, each source's share
#'   of the pixel (`frac`; 1 for a polygon over the pixel centre). Sources (`src`): `N` NFDB and `B`
#'   NBAC polygons (prescribed burns dropped), `C` CanLaD wildfire and `CH` CanLaD harvest, `P`
#'   Pre-CanLaD fire and `PH` Pre-CanLaD harvest, `T` NTEMS fire and `TH` NTEMS harvest. Saved as
#'   `events.rds`; returns its path.
#' @export
validationEvents <- function(templateRaster, outputPath, destinationPath, nfdbURL = .input("nfdb"),
                             nbacURL = .input("nbac"), earliestYear = 1950L, latestYear = 2022L) {
  tmpl <- .asRast(templateRaster)
  fo <- .forest(tmpl)
  fidx <- match(seq_len(terra::ncell(tmpl)), fo)
  rd30 <- function(nm) terra::rast(file.path(outputPath, paste0(nm, ".tif")))
  ## Pre-CanLaD: one disturbance per cell; year 999 (unknown) read as 1955, as prepInputsDisturbanceYear()
  py <- rd30("precanlad_year"); yv <- terra::values(py, mat = FALSE); yv[yv %in% 999L] <- 1955L
  tv <- terra::values(rd30("precanlad_type"), mat = FALSE)
  w <- which(!is.na(yv) & yv > 0L)
  pre <- data.table::rbindlist(lapply(list(P = 2L, PH = 3L), function(k) {
    ww <- w[tv[w] %in% k]
    if (!length(ww)) return(NULL)
    .cellShares(yv[ww], ww, py, tmpl)[, i := fidx[pix]][!is.na(i), .(i, year, frac)]
  }), idcol = "src")
  rm(yv, tv); gc()
  ## NTEMS: the year of the (latest) event in each cell, 0 none
  nt <- data.table::rbindlist(lapply(c(T = "ntems_fire", TH = "ntems_harvest"), function(nm) {
    r <- rd30(nm); v <- terra::values(r, mat = FALSE); ww <- which(!is.na(v) & v > 0)
    if (!length(ww)) return(NULL)
    .cellShares(v[ww], ww, r, tmpl)[, i := fidx[pix]][!is.na(i), .(i, year, frac)]
  }), idcol = "src")
  ## CanLaD: class 1 wildfire, 2 and 5 harvest
  cl <- data.table::rbindlist(lapply(sort(as.integer(sub("canlad_(\\d+)\\.tif", "\\1",
                                                          list.files(outputPath, "^canlad_\\d+\\.tif$")))), function(y) {
    r <- rd30(paste0("canlad_", y)); v <- terra::values(r, mat = FALSE)
    data.table::rbindlist(lapply(list(C = 1L, CH = c(2L, 5L)), function(k) {
      ww <- which(v %in% k)
      if (!length(ww)) return(NULL)
      .cellShares(rep(y, length(ww)), ww, r, tmpl)[, i := fidx[pix]][!is.na(i), .(i, year, frac)]
    }), idcol = "src")
  }))
  ## NFDB and NBAC polygons over the pixel centre, read as prepInputsDisturbanceYear() reads them
  pl <- data.table::rbindlist(lapply(list(N = nfdbURL, B = nbacURL), function(u) {
    if (is.null(u)) return(NULL)
    py <- .polygonYears(u, destinationPath, tmpl, latestYear, earliestYear)
    data.table::rbindlist(lapply(names(py), function(y) {
      ii <- fidx[py[[y]]]; ii <- ii[!is.na(ii)]
      if (length(ii)) data.table::data.table(i = ii, year = as.integer(y), frac = 1)
    }))
  }), idcol = "src")
  ev <- data.table::rbindlist(list(pre, nt, cl, pl), use.names = TRUE)
  ev <- ev[year >= earliestYear & (year <= latestYear | src == "C")] # CanLaD sees a late fire the next year
  ev[, `:=`(i = as.integer(i), year = as.integer(year))]
  f <- file.path(outputPath, "events.rds")
  saveRDS(ev, f)
  .writeInputsUsed(outputPath, "events", c("nfdb", "nbac"),
                   local = list(nfdb = destinationPath, nbac = destinationPath),
                   urls = list(nfdb = nfdbURL, nbac = nbacURL))
  f
}

## The rules tested. Each is a fire rule for each of three periods, an expression over the fire records: C
## CanLaD (SCANFI's Landsat disturbance layer), T NTEMS, P Pre-CanLaD, N NFDB polygons, B NBAC polygons;
## `|` either (one event when within a year of each other), `&` both (within a year); `none` no fire.
## Harvest is the same in every rule: CanLaD or NTEMS from 1985, Pre-CanLaD before.
## `final` is the default of prepInputsDisturbanceYear(); every other rule changes one period's fire rule and
## keeps the default in the other two, so each period's choice is scored on its own.
.rulePeriods <- c(y1950 = "1950-1971", y1972 = "1972-1984", y1985 = "1985 on")
.periodYears <- list(y1950 = c(1950L, 1971L), y1972 = c(1972L, 1984L), y1985 = c(1985L, 9999L))
.defaultRule <- list(y1950 = quote(P | N), y1972 = quote(P), y1985 = quote(C | T | N & B))
.ruleAlternatives <- list(
  y1950 = alist(none, P, N, P & N),
  y1972 = alist(none, N, B, P | N, P | B, P | N & B),
  y1985 = alist(none, C, T, N, B, C | T, C & T, C | T | N, C | T | B, C & T | N, C & T | B, C & T | N & B))
.ruleText <- function(e) gsub(" ", "", paste(deparse(e), collapse = ""))
.validationRules <- local({
  out <- list(final = .defaultRule)
  for (p in names(.ruleAlternatives)) for (e in .ruleAlternatives[[p]]) {
    r <- .defaultRule; r[[p]] <- e
    out[[paste0(p, ":", .ruleText(e))]] <- r
  }
  out
})

#' The disturbance rules scored by validateStandInputs(): one row per rule, with the period it changes
#' (`"all"` for the default, `final`) and that period's fire rule in words.
#' @noRd
.ruleTable <- function() {
  nm <- c(C = "CanLaD", T = "NTEMS", P = "Pre-CanLaD", N = "NFDB", B = "NBAC", none = "no fire")
  words <- function(e, top = TRUE) {
    if (is.name(e)) return(nm[[as.character(e)]])
    op <- as.character(e[[1]])
    x <- paste(words(e[[2]], FALSE), if (op == "|") "or" else "and", words(e[[3]], FALSE))
    if (!top && op == "&") paste0("(", x, ")") else x
  }
  rows <- lapply(names(.validationRules), function(r) {
    if (r == "final") return(data.table::data.table(rule = r, period = "all", fireRule = "default"))
    p <- sub(":.*", "", r)
    data.table::data.table(rule = r, period = .rulePeriods[[p]], fireRule = words(.validationRules[[r]][[p]]))
  })
  data.table::rbindlist(rows)
}

## Every disturbance a rule counts, from the events table (raster records where their share of the pixel is at
## least f), as a data.table of i and year. A CanLaD fire takes the year of an NFDB or NBAC polygon over the
## pixel that year or the year before, else NTEMS's within a year, as in disturbancesByYear().
.ruleEvents <- function(ev, rule, f, latestYear) {
  s <- .validationRules[[rule]]
  get <- function(code, minFrac = f) unique(ev[ev$src == code & ev$frac >= minFrac, list(i, year)])
  poly <- unique(rbind(get("N", 0), get("B", 0)))
  Tf <- get("T"); C <- get("C")
  if (nrow(C)) {
    C[, row := .I]
    yr <- rep(NA_integer_, nrow(C))
    for (d in list(list(poly, 0L), list(poly, -1L), list(Tf, 0L), list(Tf, -1L), list(Tf, 1L))) {
      hit <- C[d[[1]][, list(i, year = year - d[[2]])], on = c("i", "year"), nomatch = 0L]$row
      hit <- unique(hit[is.na(yr[hit])])
      yr[hit] <- C$year[hit] + d[[2]]
    }
    C[, year := data.table::fifelse(is.na(yr), year, yr)][, row := NULL]
  }
  near <- function(a, b) {
    if (!nrow(a) || !nrow(b)) return(rep(FALSE, nrow(a)))
    m <- b[, list(i, yb = year)][a[, list(i, year, row = .I)], on = "i", allow.cartesian = TRUE, nomatch = 0L]
    seq_len(nrow(a)) %in% m[abs(yb - year) <= 1L, row]
  }
  ops <- list(`|` = function(a, b) unique(rbind(a, b[!near(b, a)])), `&` = function(a, b) unique(a[near(a, b)]))
  src <- list(C = C, T = Tf, P = get("P"), N = get("N", 0), B = get("B", 0))
  fire <- data.table::rbindlist(lapply(names(s), function(p) {
    yy <- .periodYears[[p]]
    env <- list2env(c(lapply(src, function(x) x[year >= yy[1] & year <= yy[2]]), ops,
                      list(none = data.table::data.table(i = integer(), year = integer()))), parent = baseenv())
    eval(s[[p]], env)
  }))
  CH <- get("CH"); TH <- get("TH")[year >= 1985L]
  harvest <- rbind(CH, TH[!near(TH, CH)], get("PH")[year < 1985L])
  out <- unique(rbind(fire, harvest))
  out[year >= 1950L & year <= latestYear]
}

## rows of a with a row of b on the same pixel within a year
.nearEvents <- function(a, b) {
  m <- b[, list(i, yb = year)][a, on = "i", allow.cartesian = TRUE, nomatch = 0][abs(yb - year) <= 1L]
  unique(m[, list(i, year)])
}

## the last year of d at or before Y for each of n pixels
.lastYear <- function(d, n, Y) {
  d <- d[year <= Y]
  out <- rep(NA_integer_, n)
  if (nrow(d)) { m <- d[, list(y = max(year)), by = i]; out[m$i] <- m$y }
  out
}

## VRI per forest pixel from the grid of .vriGrid(): mean origin year (PROJECTED_DATE year - PROJ_AGE_1, as
## hsaCEtool's vri_polygon_values()) and photo year over its 30 m cells; VRI harvests (VH) and burns (VB,
## earliest non-logging disturbance of a burn type) as events with their share of the pixel.
.vriPixels <- function(outputPath, tmpl, fo) {
  release <- as.integer(.input("vri_r1", "year"))
  idf <- file.path(outputPath, sprintf("vri_%d_id.tif", release))
  if (!file.exists(idf)) return(NULL)
  .need("nanoparquet", "to read the VRI attribute table")
  id <- terra::rast(idf)
  tab <- data.table::as.data.table(nanoparquet::read_parquet(sub("_id\\.tif$", "_polygons.parquet", idf)))
  tab[, `:=`(origin = .yr(PROJECTED_DATE) - as.integer(PROJ_AGE_1), photo = as.integer(REFERENCE_YEAR),
             harv = .yr(HARVEST_DATE), distY = .yr(EARLIEST_NONLOGGING_DIST_DATE),
             distT = toupper(trimws(EARLIEST_NONLOGGING_DIST_TYPE)))]
  iv <- terra::values(id, mat = FALSE); w <- which(!is.na(iv) & iv > 0)
  fidx <- match(seq_len(terra::ncell(tmpl)), fo)
  xy <- terra::xyFromCell(id, w)
  cells <- data.table::data.table(i = fidx[terra::cellFromXY(tmpl, xy)], FEATURE_ID = iv[w])[!is.na(i)]
  rm(iv, w, xy); gc()
  perPix <- prod(terra::res(tmpl)) / prod(terra::res(id))
  cells[tab, on = "FEATURE_ID", `:=`(origin = i.origin, photo = i.photo, harv = i.harv, distY = i.distY,
                                     distT = i.distT)]
  px <- cells[, list(vriOrigin = mean(origin, na.rm = TRUE), photo = mean(photo, na.rm = TRUE)), by = i]
  vev <- rbind(cells[!is.na(harv), list(frac = .N / perPix, src = "VH"), by = list(i, year = harv)],
               cells[!is.na(distY) & startsWith(distT, "B"), list(frac = .N / perPix, src = "VB"), by = list(i, year = distY)])
  list(px = px, vev = vev)
}

#' @describeIn validateStandInputs which stand-age strategy best predicts canopy height (NTEMS 2022) on
#'   held-out 10 km blocks (half the blocks fit mean height by age bin, the other half score it).
#'   Factorial of the disturbance rule (`final`, the default of [prepInputsDisturbanceYear()], and rules
#'   that each change the fire rule of one period, 1950-1971, 1972-1984 or 1985 on, to one combination of
#'   the fire records; see `rule`, `period` and `fireRule` in the tables), VRI disturbance
#'   events (off, on) and base age where no event reset the stand (`S` SCANFI 2020 + 2; `V` VRI; `VR`
#'   VRI where its photo is 2010 or later). Height by age is fitted within each local zone (the
#'   regional scheme, all combinations) or within each province of the ELF (the national scheme,
#'   national data only: SCANFI base, no VRI events). The share threshold `f` of the raster records is
#'   chosen on the training blocks. Writes `holdout_scores.csv`, `holdout_zones.csv` (regional, by
#'   province and zone), `holdout_provinces.csv` (national, by province) and `holdout_disputed.csv`
#'   (pixels whose prediction differs from the default). Differences are from the default
#'   (`final`, VRI events off, SCANFI base), with 95% intervals from 200 bootstrap resamples of blocks.
#'   `bases` adds base ages with holes, filled with SCANFI (e.g. `list(C = <CASFRI origin raster>)`, from
#'   [validationCasfriGrid()]); `writePath` is where the tables go (a private folder for CASFRI).
#'   `heightFile` is the 30 m height raster scored (first layer; default NTEMS 2022 in `outputPath`), e.g.
#'   BC lidar from [prepInputsLidarBC()] with `latestYear` the year it was flown. Returns `NULL` (no
#'   tables) when fewer than two blocks have forest with a height.
#' @export
validationHoldout <- function(templateRaster, outputPath, zones, provinces = NULL, scanfiAge2020,
                              latestYear = 2022L, fs = c(0.25, 0.5, 0.75), nBoot = 200L, bases = list(),
                              writePath = outputPath, heightFile = file.path(outputPath, "ntems_height.tif")) {
  tmpl <- .asRast(templateRaster)
  fo <- .forest(tmpl)
  E <- basename(outputPath)
  .mkdir(writePath)
  ev <- readRDS(file.path(outputPath, "events.rds"))
  agg8 <- function(r) {
    stopifnot(terra::nrow(r) == 8L * terra::nrow(tmpl), terra::ncol(r) == 8L * terra::ncol(tmpl))
    terra::values(terra::aggregate(r, 8L, mean, na.rm = TRUE), mat = FALSE)[fo]
  }
  Y <- as.integer(latestYear)
  height <- agg8(terra::rast(heightFile)[[1]])
  scanfiAge <- agg8(terra::crop(.asRast(scanfiAge2020), tmpl, snap = "near")) + (Y - 2020L)
  zone <- .labelsAt(zones, tmpl, fo); zone[is.na(zone)] <- "none"
  prov <- if (is.null(provinces)) rep("all", length(fo)) else .labelsAt(provinces, tmpl, fo)
  prov[is.na(prov)] <- "none"
  region <- paste(prov, zone, sep = "|")
  vri <- .vriPixels(outputPath, tmpl, fo)
  base <- list(S = scanfiAge)
  if (!is.null(vri)) {
    vriAge <- rep(NA_real_, length(fo)); vriAge[vri$px$i] <- Y - vri$px$vriOrigin
    photo <- rep(NA_real_, length(fo)); photo[vri$px$i] <- vri$px$photo
    base$V <- data.table::fifelse(is.na(vriAge), scanfiAge, vriAge)
    base$VR <- data.table::fifelse(!is.na(vriAge) & photo >= 2010, vriAge, scanfiAge)
    vev <- vri$vev[year >= 1950L & year <= Y]
  }
  ## more base ages with holes (e.g. CASFRI): an origin-year raster on the template grid; SCANFI in the holes
  for (nm in names(bases)) {
    o <- terra::values(terra::crop(.asRast(bases[[nm]])[[1]], tmpl, snap = "near"), mat = FALSE)[fo]
    message(E, ": base ", nm, " covers ", sum(!is.na(o)), " of ", length(fo), " forest pixels")
    base[[nm]] <- data.table::fifelse(is.na(o), scanfiAge, Y - o)
  }
  message(E, ": forest pixels ", length(fo), if (!is.null(vri)) paste0("; with VRI age ", sum(!is.na(vriAge))))
  vriOn <- if (is.null(vri)) "off" else c("off", "on")
  events <- list()
  for (r in names(.validationRules)) for (f in fs) {
    d <- .ruleEvents(ev, r, f, Y)
    events[[paste(r, f, "off")]] <- Y - .lastYear(unique(d), length(fo), Y)
    if (!is.null(vri)) {
      v <- unique(vev[frac >= f, list(i, year)])
      d2 <- rbind(d, data.table::fsetdiff(v, .nearEvents(v, d)))
      events[[paste(r, f, "on")]] <- Y - .lastYear(unique(d2), length(fo), Y)
    }
  }
  xy <- terra::xyFromCell(tmpl, fo)
  blk <- paste(floor(xy[, 1] / 10000), floor(xy[, 2] / 10000))
  ok <- !is.na(height)
  ## half the blocks that have a height fit, the other half score. Only blocks with a height: a height over
  ## part of the ELF (lidar) could otherwise leave nothing to fit. Same order and seed as before, so a
  ## height everywhere (NTEMS) splits as it always has
  set.seed(1); ub <- unique(blk); ub <- ub[ub %in% blk[ok]]; train <- blk %in% sample(ub, length(ub) %/% 2L)
  if (length(ub) < 2L) {
    message(E, ": no held-out test: ", length(ub), " block(s) with forest and a height in ", basename(heightFile))
    return(NULL)
  }
  ageBin <- function(a) data.table::fifelse(is.na(a), "none", data.table::fifelse(
    a < 60, as.character(2L * (a %/% 2L)), as.character(10L * (a %/% 10L))))
  te <- which(ok & !train)
  fitPredict <- function(key) {
    m <- data.table::data.table(k = key[ok & train], h = height[ok & train])[, list(p = mean(h)), by = k]
    out <- data.table::data.table(k = key[te], h = height[te], blk = blk[te], region = region[te],
                                  prov = prov[te])[m, on = "k", p := i.p]
    out[is.na(p), p := mean(height[ok & train])][]
  }
  score <- function(rule, vo, b, scheme) {
    unit <- if (scheme == "regional") zone else prov
    best <- NULL
    for (f in fs) {
      a <- events[[paste(rule, f, vo)]]; a <- data.table::fifelse(is.na(a), base[[b]], a)
      key <- paste(unit, ageBin(as.integer(round(a))))
      m <- data.table::data.table(k = key[ok & train], h = height[ok & train])[, p := mean(h), by = k]
      trm <- sqrt(mean((m$h - m$p)^2))
      if (is.null(best) || trm < best$trm) best <- list(trm = trm, f = f, key = key)
    }
    list(f = best$f, te = fitPredict(best$key), bin = best$key[te])
  }
  combos <- data.table::CJ(scheme = c("regional", "national"), rule = names(.validationRules),
                           vriEv = vriOn, base = names(base))
  combos <- combos[scheme == "regional" | (vriEv == "off" & base == "S")]
  res <- list(); keep <- list()
  for (k in seq_len(nrow(combos))) {
    cc <- combos[k]; s <- score(cc$rule, cc$vriEv, cc$base, cc$scheme)
    nm <- paste(cc$scheme, cc$rule, cc$vriEv, cc$base); keep[[nm]] <- s
    res[[nm]] <- cbind(cc, f = s$f, rmse = sqrt(mean((s$te$h - s$te$p)^2)))
  }
  res <- data.table::rbindlist(res)
  boot <- function(a, b, by = NULL) {
    d <- data.table::data.table(s1 = (a$te$h - a$te$p)^2, s0 = (b$te$h - b$te$p)^2, blk = a$te$blk,
                                region = a$te$region, prov = a$te$prov)
    one <- function(d) {
      bb <- d[, list(s1 = sum(s1), s0 = sum(s0), n = .N), by = blk]
      dd <- function(i) sqrt(sum(bb$s1[i]) / sum(bb$n[i])) - sqrt(sum(bb$s0[i]) / sum(bb$n[i]))
      bs <- replicate(nBoot, dd(sample(nrow(bb), replace = TRUE)))
      data.table::data.table(pixels = nrow(d), blocks = nrow(bb), rmse = sqrt(sum(bb$s1) / sum(bb$n)),
                             diff = dd(seq_len(nrow(bb))), lo = stats::quantile(bs, 0.025, names = FALSE),
                             hi = stats::quantile(bs, 0.975, names = FALSE))
    }
    if (is.null(by)) one(d) else d[, one(.SD), by = by]
  }
  rnd <- function(x, num) x[, (num) := lapply(.SD, round, 3), .SDcols = num][]
  set.seed(2)
  res[, c("pixels", "diffVsBase", "lo", "hi") := {
    x <- boot(keep[[paste(scheme, rule, vriEv, base)]], keep[[paste(scheme, "final off S")]])
    list(x$pixels, x$diff, x$lo, x$hi) }, by = list(scheme, rule, vriEv, base)]
  res[, ELF := E]; res <- rnd(res, c("rmse", "diffVsBase", "lo", "hi"))
  set.seed(3)
  zs <- data.table::rbindlist(lapply(names(keep)[startsWith(names(keep), "regional")], function(nm) {
    x <- boot(keep[[nm]], keep[["regional final off S"]], by = "region"); kk <- strsplit(nm, " ")[[1]]
    x[, `:=`(ELF = E, rule = kk[2], vriEv = kk[3], base = kk[4])] }))
  zs[, c("province", "zone") := data.table::tstrsplit(region, "|", fixed = TRUE)][, region := NULL]
  zs <- rnd(zs, c("rmse", "diff", "lo", "hi"))
  set.seed(4)
  disp <- data.table::rbindlist(lapply(names(keep)[startsWith(names(keep), "regional")], function(nm) {
    a <- keep[[nm]]; b <- keep[["regional final off S"]]; w <- a$bin != b$bin; kk <- strsplit(nm, " ")[[1]]
    lab <- data.table::data.table(ELF = E, rule = kk[2], vriEv = kk[3], base = kk[4])
    if (!any(w)) return(cbind(lab, pixels = 0L))
    a$te <- a$te[w]; b$te <- b$te[w]
    cbind(lab, boot(a, b)) }), fill = TRUE)
  disp <- rnd(disp, intersect(c("rmse", "diff", "lo", "hi"), names(disp)))
  set.seed(5)
  ps <- data.table::rbindlist(lapply(names(keep)[startsWith(names(keep), "national")], function(nm) {
    x <- boot(keep[[nm]], keep[["national final off S"]], by = "prov"); kk <- strsplit(nm, " ")[[1]]
    x[, `:=`(ELF = E, rule = kk[2])] }))
  data.table::setnames(ps, "prov", "province")
  ps <- rnd(ps, c("rmse", "diff", "lo", "hi"))
  out <- c(scores = "holdout_scores.csv", zones = "holdout_zones.csv", provinces = "holdout_provinces.csv",
           disputed = "holdout_disputed.csv")
  out[] <- file.path(writePath, out)
  data.table::fwrite(res, out[["scores"]]); data.table::fwrite(zs, out[["zones"]])
  data.table::fwrite(ps, out[["provinces"]]); data.table::fwrite(disp, out[["disputed"]])
  .writeInputsUsed(writePath, "holdout", "scanfi_age_v2", years = list(scanfi_age_v2 = 2020L),
                   local = list(scanfi_age_v2 = if (is.character(scanfiAge2020)) dirname(scanfiAge2020)))
  out
}
