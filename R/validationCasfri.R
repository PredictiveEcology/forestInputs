#' @describeIn validateStandInputs CASFRI's layer-1 stand origin on the template grid, as a base age
#'   with holes. The CASFRI polygons over the ELF are rasterized on the 30 m grid of the records
#'   (`ntems_height.tif`) and averaged to each template pixel. Three layers: `origin` (mean of
#'   CASFRI's lower and upper origin years), `photo` (the inventory's photo year) and `cover` (the
#'   share of the pixel's 30 m cells with an origin). Pixels with no inventory, or no origin, are `NA`.
#'   CASFRI is shared under data-sharing agreements, so the raster is written only to
#'   `privatePath/<ELF>/casfri_origin.tif`, whose path is returned.
#' @export
validationCasfriGrid <- function(templateRaster, outputPath, casfriFile, privatePath,
                                 layer = "cas_flat_all_layers_same_row") {
  tmpl <- .asRast(templateRaster)
  pd <- file.path(privatePath, basename(outputPath))
  out <- file.path(pd, "casfri_origin.tif")
  if (file.exists(out)) return(out)
  .mkdir(pd)
  grid30 <- terra::rast(file.path(outputPath, "ntems_height.tif"))
  cs <- terra::crs(terra::vect(casfriFile, query = sprintf("SELECT * FROM %s LIMIT 1", layer)))
  area <- terra::project(terra::as.polygons(terra::ext(grid30), crs = terra::crs(grid30)), cs)
  ## read only the columns needed (the flat file has 95); the geometry column must be named in the query
  geom <- terra::vect(casfriFile, what = "attributes", query = sprintf(
    "SELECT column_name FROM gpkg_geometry_columns WHERE table_name = '%s'", layer))$column_name
  pol <- terra::vect(casfriFile, layer = layer, filter = area, query = sprintf(
    "SELECT %s, lyr1_origin_lower, lyr1_origin_upper, stand_photo_year FROM %s", geom, layer))
  ## CASFRI codes missing values as negative numbers (-8887, -9997, ...)
  yr <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x < 1600 | x > 2030] <- NA; x }
  pol$origin <- (yr(pol$lyr1_origin_lower) + yr(pol$lyr1_origin_upper)) / 2
  pol$photo <- yr(pol$stand_photo_year)
  pol <- pol[!is.na(pol$origin), ]
  if (!nrow(pol)) {
    message(basename(outputPath), ": no CASFRI stand origins over the ELF")
    return(NULL)
  }
  pol <- terra::project(pol, grid30)
  r30 <- c(terra::rasterize(pol, grid30, field = "origin"), terra::rasterize(pol, grid30, field = "photo"))
  f <- round(terra::res(tmpl)[1] / terra::res(grid30)[1])
  agg <- terra::aggregate(r30, f, mean, na.rm = TRUE)
  cover <- terra::aggregate(!is.na(r30[[1]]), f, mean)
  res <- c(agg, cover)
  names(res) <- c("origin", "photo", "cover")
  res <- terra::resample(res, tmpl, method = "near")
  terra::writeRaster(res, out, overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
  out
}

## The CASFRI base ages scored: `C` CASFRI's origin everywhere it has one; `CR` only where its photo is 2010 or
## later (as VRI's `VR`): CASFRI's inventories are of many vintages, and an old one misses later stands. Both
## have holes, filled with SCANFI. In the held-out test a fire or harvest record resets any base, so a
## disturbance after an inventory's photo is counted whatever its vintage. Part of the steps' signatures.
.casfriBases <- c(C = "origin", CR = "origin where photo >= 2010")
.casfriBaseAges <- function(cg) list(C = cg[["origin"]], CR = terra::ifel(cg[["photo"]] >= 2010, cg[["origin"]], NA))

## How much of CASFRI over the ELF's forest has a photo year, and how old: one private row
.casfriPhotoCoverage <- function(cg, tmpl, file, E) {
  fo <- .forest(tmpl)
  o <- terra::values(cg[["origin"]], mat = FALSE)[fo]; ph <- terra::values(cg[["photo"]], mat = FALSE)[fo]
  has <- !is.na(o)
  q <- if (any(has & !is.na(ph))) stats::quantile(ph[has & !is.na(ph)], c(0.1, 0.5, 0.9), names = FALSE) else rep(NA, 3)
  d <- data.table::data.table(ELF = E, forestPixels = length(fo), withOrigin = sum(has),
                              shareWithPhoto = round(sum(!is.na(ph[has])) / max(1L, sum(has)), 3),
                              sharePhoto2010on = round(sum(ph[has] >= 2010, na.rm = TRUE) / max(1L, sum(has)), 3),
                              photoP10 = q[1], photoMedian = q[2], photoP90 = q[3], private = TRUE)
  data.table::fwrite(d, file)
  file
}
