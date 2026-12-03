#' Canopy height from British Columbia's provincial lidar, on a grid
#'
#' BC's Forest Analysis and Inventory Branch publishes forestry products from the provincial lidar
#' (LidarBC) for each BCGS 1:2,500 map tile. Each tile's zip holds a 1 m canopy height model and a
#' 20 m stack of canopy structure metrics. This takes one metric from the 20 m stack (default
#' `chm_p95`, the 95th percentile of return heights, a common lidar measure of top height) for every
#' tile that overlaps `rasterToMatch`, and averages it onto that grid. The tile index and each tile
#' are downloaded with [reproducible::prepInputs()] and [reproducible::preProcess()] into
#' `destinationPath`; tile zips are kept whole and read in place.
#'
#' @param rasterToMatch a `SpatRaster` (or file) giving the output grid.
#' @param destinationPath folder for the tile index and tile zips.
#' @param metric the band of the 20 m canopy structure metrics to use; see `CSM_stack_*_names.csv`
#'   in any tile zip.
#' @param status tile statuses in the index to use; only `"faib_complete"` tiles have products.
#' @return a `SpatRaster` on `rasterToMatch` with layers `height` (metres, `NA` where no tile) and
#'   `year` (the year the tile was flown), or `NULL` when no tile overlaps.
#' @export
prepInputsLidarBC <- function(rasterToMatch, destinationPath, metric = "chm_p95", status = "faib_complete") {
  rtm <- .asRast(rasterToMatch)
  idx <- prepInputs(url = .input("lidarbc_forest_index"), destinationPath = destinationPath,
                    fun = "terra::vect")
  area <- terra::project(terra::as.polygons(terra::ext(rtm), crs = terra::crs(rtm)), terra::crs(idx))
  tiles <- idx[idx$status %in% status & !is.na(idx$objstore) & nzchar(idx$objstore)]
  tiles <- tiles[terra::relate(tiles, area, "intersects")[, 1]]
  if (!nrow(tiles)) return(NULL)
  message("LidarBC: ", nrow(tiles), " tiles over the grid")
  tileDir <- file.path(destinationPath, "lidarbc_tiles")
  zips <- vapply(tiles$objstore, function(u) {
    preProcess(url = u, targetFile = basename(u), archive = NA, destinationPath = tileDir, verbose = 0)
    file.path(tileDir, basename(u))
  }, "")
  .lidarBCGrid(zips, as.integer(substr(tiles$startdate, 1, 4)), tiles, rtm, metric)
}

## One metric of each tile's 20 m canopy structure metrics, read inside its zip, averaged onto rtm;
## and the year each tile was flown (later tiles win where tiles overlap).
.lidarBCGrid <- function(zips, years, tiles, rtm, metric) {
  ## GDAL does not expand "~" inside /vsizip/ paths
  zips <- normalizePath(zips, mustWork = TRUE)
  csm <- vapply(zips, function(z) {
    nm <- grep("_csm_.*\\.tif$", utils::unzip(z, list = TRUE)$Name, value = TRUE)
    if (length(nm) != 1L) stop("expected one canopy structure metrics file in ", z, call. = FALSE)
    paste0("/vsizip/", z, "/", nm)
  }, "", USE.NAMES = FALSE)
  band <- match(metric, names(terra::rast(csm[1])))
  if (is.na(band)) stop("no band \"", metric, "\" in the canopy structure metrics", call. = FALSE)
  h <- terra::vrt(csm, options = c("-b", band))
  h <- terra::project(h, rtm, method = "average")
  yr <- terra::rasterize(terra::project(tiles, terra::crs(rtm)), rtm, field = years)
  out <- c(h, yr)
  names(out) <- c("height", "year")
  out
}
