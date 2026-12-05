#' Canopy height from British Columbia's provincial lidar, on a grid
#'
#' BC's Forest Analysis and Inventory Branch publishes forestry products from the provincial lidar
#' (LidarBC) for each BCGS 1:2,500 map tile. Each tile's zip holds a 1 m canopy height model and a
#' 20 m stack of canopy structure metrics. This takes one metric from the 20 m stack (default
#' `chm_p95`, the 95th percentile of return heights, a common lidar measure of top height) for every
#' tile that overlaps `rasterToMatch`, and averages it onto that grid.
#'
#' Each tile goes through one [reproducible::prepInputs()] call that downloads its zip, reads the
#' metric inside it, averages it onto the part of `rasterToMatch` under the tile and writes that small
#' piece (`writeTo`), so memory and time stay those of one tile. Each call is under [reproducible::Cache()]
#' (as `?prepInputs` advises: the cropping, projecting and writing are not cached inside it), in
#' `cachePath`, so a rerun gets each piece back without reading, projecting or writing it again. Tiles
#' are grouped by BCGS 1:20,000 map sheet, one subfolder of `destinationPath` each (each with its own
#' `CHECKSUMS.txt`), so `cores` workers can each take whole sheets. The pieces, already on the grid,
#' are then joined into one raster on `rasterToMatch`, block by block. Each tile gives the cells whose
#' centres fall in it, so a cell on a tile edge is the average of the part of it in its own tile.
#'
#' Several callers (e.g. study areas run at once) each give their own `destinationPath` and the same
#' `destinationPathShared`: each tile is then downloaded once, into `destinationPathShared`, and
#' hard-linked into each `destinationPath`, with `prepInputs()`'s lock on each input in the shared
#' folder. It sets `reproducible.destinationPathShared` for these downloads only.
#'
#' @param rasterToMatch a `SpatRaster` (or file) giving the output grid.
#' @param destinationPath this caller's folder for the tile index, tile zips and gridded pieces.
#' @param metric the band of the 20 m canopy structure metrics to use; see `CSM_stack_*_names.csv`
#'   in any tile zip.
#' @param status tile statuses in the index to use; only `"faib_complete"` tiles have products.
#' @param destinationPathShared a folder shared by callers, where each tile is downloaded once (see
#'   `reproducible.destinationPathShared` in [reproducible::reproducibleOptions()]); `NULL` for none.
#' @param cores map sheets processed at once (each in its own R process).
#' @param maskTo a `SpatRaster` (or file) whose non-`NA` cells are the area wanted (e.g. a study area's
#'   template): tiles over none of them are not used, though they overlap `rasterToMatch`. `NULL`: all of
#'   `rasterToMatch`.
#' @param cachePath where each tile's piece is cached (the project's cache); it should last between runs.
#' @param writeTo the file for the result; `NULL` leaves it in a temporary file.
#' @return a `SpatRaster` on `rasterToMatch` with layers `height` (metres, `NA` where no tile) and
#'   `year` (the year the tile was flown), or `NULL` when no tile overlaps.
#' @export
prepInputsLidarBC <- function(rasterToMatch, destinationPath, metric = "chm_p95", status = "faib_complete",
                              destinationPathShared = NULL, cores = 1L, writeTo = NULL, maskTo = NULL,
                              cachePath = getOption("reproducible.cachePath")) {
  rtm <- .asRast(rasterToMatch)
  ## a number of workers: as text ("4", e.g. from a queue) min() below would compare it as text, and
  ## makePSOCKcluster() would take the result for a host name
  cores <- as.integer(cores)
  ## the pieces' paths go to GDAL (vrt()), which does not expand "~"
  destinationPath <- path.expand(destinationPath)
  if (!is.null(cachePath)) cachePath <- path.expand(cachePath)
  if (!is.null(destinationPathShared)) {
    old <- options(reproducible.destinationPathShared = path.expand(destinationPathShared))
    on.exit(options(old), add = TRUE)
  }
  idx <- prepInputs(url = .input("lidarbc_forest_index"), destinationPath = destinationPath,
                    fun = "terra::vect")
  tiles <- idx[idx$status %in% status & !is.na(idx$objstore) & nzchar(idx$objstore)]
  tiles <- .lidarTilesOver(tiles, rtm, if (!is.null(maskTo)) .asRast(maskTo))
  if (!nrow(tiles)) {
    message("LidarBC: no tiles over the ", if (is.null(maskTo)) "grid" else "study area")
    return(NULL)
  }
  jobs <- .lidarJobs(tiles, rtm, destinationPath, cachePath)
  message("LidarBC: ", nrow(tiles), " tiles in ", length(jobs), " map sheets over the grid")
  shared <- getOption("reproducible.destinationPathShared")
  pieces <- if (cores > 1L) {
    ## new R processes, not forks: a fork of a process that has used curl or GDAL can wait forever
    ## on a lock one of their threads held when it forked
    cl <- parallel::makePSOCKcluster(min(cores, length(jobs)))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    ## The workers run the forestInputs this process runs, loaded from where it was loaded. The functions
    ## sent to them are made in the global environment: one made here carries the forestInputs namespace,
    ## which a worker then loads as it receives the function, from its own startup library path (in an
    ## experimentTmux() job, the project library and its older forestInputs), before .libPaths() is set.
    here <- dirname(getNamespaceInfo("forestInputs", "path"))
    setLibs <- function(lp) invisible(.libPaths(lp))
    runSheet <- function(job, metric, shared) forestInputs:::.lidarSheet(job, metric, shared)
    whereFrom <- function() find.package("forestInputs")
    environment(setLibs) <- environment(runSheet) <- environment(whereFrom) <- globalenv()
    parallel::clusterCall(cl, setLibs, unique(c(here, .libPaths())))
    message("LidarBC: ", length(cl), " workers; forestInputs from ",
            paste(unique(unlist(parallel::clusterCall(cl, whereFrom))), collapse = ", "))
    parallel::clusterApplyLB(cl, jobs, runSheet, metric = metric, shared = shared)
  } else lapply(jobs, .lidarSheet, metric = metric, shared = shared)
  pieces <- unlist(pieces, use.names = FALSE)
  v <- terra::vrt(pieces[!is.na(pieces)], set_names = TRUE)
  out <- terra::extend(terra::crop(v, rtm, snap = "near"), rtm)
  names(out) <- c("height", "year")
  terra::writeRaster(out, if (is.null(writeTo)) tempfile(fileext = ".tif") else writeTo, overwrite = TRUE,
                     gdal = c("COMPRESS=DEFLATE"))
}

## The tiles of the index whose outline (with the 20 m margin) overlaps the grid. A first cut in the
## index's projection (fast: 130,000 tiles); then, in the grid's projection, the tiles that really overlap
## it: the grid's outline projected to BC Albers is not the grid, so the first cut keeps some that do not.
## With `maskTo`, only the tiles over at least one of its non-NA cells (a study area is rarely its rectangle).
.lidarTilesOver <- function(tiles, rtm, maskTo = NULL) {
  box <- terra::as.polygons(terra::ext(rtm), crs = terra::crs(rtm))
  area <- terra::buffer(terra::project(terra::densify(box, terra::res(rtm)[1] * 10), terra::crs(tiles)), 100)
  tiles <- tiles[terra::relate(tiles, area, "intersects")[, 1]]
  if (!nrow(tiles)) return(tiles)
  tiles <- tiles[terra::relate(terra::project(terra::buffer(tiles, 20), terra::crs(rtm)), box, "intersects")[, 1]]
  if (is.null(maskTo) || !nrow(tiles)) return(tiles)
  has <- terra::extract(maskTo[[1]], terra::project(tiles, terra::crs(maskTo)), fun = function(x, ...) any(!is.na(x)),
                        touches = TRUE, ID = FALSE)[[1]]
  tiles[which(has %in% TRUE)]
}

## One job per map sheet, in a form that can go to another R process: numbers, text and the tile outlines
## (wrapped); no raster, as a wrapped raster in a temporary file is only its file name, which another process
## may not find. Each tile's part of the grid is its extent on the grid (.lidarSheet() makes it): the cells
## whose centres are in the map tile (`own`, maskTo), so the parts do not overlap, with the cells averaged
## reaching 20 m past it, as the metrics may.
.lidarJobs <- function(tiles, rtm, destinationPath, cachePath) {
  own <- terra::project(tiles, terra::crs(rtm))
  parts <- terra::project(terra::buffer(tiles, 20), terra::crs(rtm))
  sheet <- substr(tiles$map_tile, 1, 7)
  grid <- list(crs = terra::crs(rtm), res = terra::res(rtm), name = names(rtm)[1])
  lapply(split(seq_len(nrow(tiles)), sheet), function(ks) list(
    dir = file.path(destinationPath, sheet[ks[1]]), urls = tiles$objstore[ks],
    years = as.integer(substr(tiles$startdate[ks], 1, 4)),
    to = lapply(ks, function(k) as.vector(terra::ext(terra::crop(terra::rast(rtm), parts[k], snap = "out")))),
    own = terra::wrap(own[ks]), grid = grid, cachePath = cachePath))
}

## The tiles of one map sheet, each through one prepInputs() call: download the zip into the sheet's
## folder (once, into `shared`, if given), read the metric (.lidarCSM()), average it onto the tile's part
## of the grid and write that piece, the whole call under Cache(). Returns the pieces' files.
.lidarSheet <- function(job, metric, shared = NULL) {
  if (!is.null(shared)) {
    old <- options(reproducible.destinationPathShared = shared)
    on.exit(options(old), add = TRUE)
  }
  own <- terra::unwrap(job$own)
  ## the tile's part of the grid, as a template: constant values, as prepInputs() reads them
  partOf <- function(e) {
    r <- terra::init(terra::rast(terra::ext(e), crs = job$grid$crs, resolution = job$grid$res), 1L)
    names(r) <- job$grid$name
    r
  }
  vapply(seq_along(job$urls), function(i) {
    u <- job$urls[i]
    out <- file.path(job$dir, sub("\\.zip$", paste0("_", metric, "_grid.tif"), basename(u)))
    r <- tryCatch(
      prepInputs(url = u, targetFile = basename(u), archive = NA, destinationPath = job$dir,
                 ## "pkg::fn": prepInputs() finds it with getFromNamespace(), which reaches internal
                 ## functions; it does not parse ":::"
                 fun = "forestInputs::.lidarCSM", metric = metric, year = job$years[i],
                 to = partOf(job$to[[i]]), maskTo = own[i], method = "average", writeTo = out,
                 ## one cache entry per tile, this one around the whole call: prepInputs()'s own caching
                 ## of the read saves no time here (0.56 vs 0.57 s a tile) and keeps a copy of each tile
                 useCache = FALSE, verbose = 0) |>
        Cache(cachePath = job$cachePath, .functionName = "prepInputsLidarBC_tile", verbose = 0),
      error = function(e) {
        ## a tile whose data lie outside its own map tile (e.g. 094A032231, about 14 km away) gives nothing
        ## where the zip is (the sheet's folder or only the shared one): preProcess() says, fetching it if needed
        z <- preProcess(url = u, targetFile = basename(u), archive = NA, destinationPath = job$dir,
                        verbose = 0)$targetFilePath
        ## a tile with only the 1 m canopy height model and no canopy structure metrics (e.g. 094H082412)
        if (!length(.lidarCSMFile(z))) {
          message("LidarBC: tile ", basename(u), " skipped: it has no canopy structure metrics")
          return(NULL)
        }
        if (!.lidarDataInTile(z, own[i], metric)) {
          message("LidarBC: tile ", basename(u), " skipped: its data lie outside its map tile")
          return(NULL)
        }
        stop("LidarBC tile ", basename(u), ": ", conditionMessage(e), call. = FALSE)
      })
    if (is.null(r)) NA_character_ else terra::sources(r)[1]
  }, "")
}

## Do a tile's data overlap its map tile (with the 20 m margin)?
.lidarDataInTile <- function(zip, tile, metric) {
  x <- .lidarCSM(zip, metric, 0L)
  terra::relate(terra::project(terra::as.polygons(terra::ext(x), crs = terra::crs(x)), terra::crs(tile)),
                terra::buffer(tile, 20), "intersects")[1, 1]
}

## The canopy structure metrics file(s) inside a tile's zip
.lidarCSMFile <- function(zip) grep("_csm_.*\\.tif$", utils::unzip(zip, list = TRUE)$Name, value = TRUE)

## One metric of a tile's 20 m canopy structure metrics, read inside its zip, in memory (a few thousand
## cells; prepInputs() then reprojects it, and would otherwise reopen it through a /vsizip/ path), with
## the year the tile was flown as a second layer.
.lidarCSM <- function(targetFile, metric, year) {
  ## GDAL does not expand "~" inside /vsizip/ paths
  z <- normalizePath(targetFile, mustWork = TRUE)
  nm <- .lidarCSMFile(z)
  if (length(nm) != 1L) stop("expected one canopy structure metrics file in ", z, call. = FALSE)
  r <- terra::rast(paste0("/vsizip/", z, "/", nm))
  if (!metric %in% names(r)) stop("no band \"", metric, "\" in the canopy structure metrics", call. = FALSE)
  ## the values, not terra::toMemory(): toMemory() (terra 1.9.50; src/read.cpp:323 and :337 in 1.9-63) marks the
  ## source as in memory before readStop(), which then never closes it, so each call left the zip open with
  ## its GDAL state: about 50 MB a tile, 380 GB in 9.1.1's three lidar workers (2026-12-04)
  r <- r[[metric]]
  r <- terra::rast(r, vals = terra::values(r))
  out <- c(r, terra::init(r, year))
  names(out) <- c("height", "year")
  out
}
