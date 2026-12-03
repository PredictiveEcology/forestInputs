test_that(".lidarBCGrid reads one metric inside each tile zip and averages it onto the grid", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  ## one tile: a 20 m metrics stack of 2 x 4 cells (chm_avg, chm_p95) and a 1 m model to be ignored
  csm <- terra::rast(nrows = 2, ncols = 4, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153", nlyrs = 2)
  terra::values(csm) <- cbind(1:8, c(10, 20, 30, 40, 50, 60, 70, 80))
  names(csm) <- c("chm_avg", "chm_p95")
  terra::writeRaster(csm, file.path(d, "t1_csm_1.tif"))
  terra::writeRaster(csm[[1]], file.path(d, "t1_bem_chm_1.tif"))
  z <- file.path(d, "t1.zip")
  withr::with_dir(d, utils::zip(z, c("t1_csm_1.tif", "t1_bem_chm_1.tif"), flags = "-q"))
  tiles <- terra::as.polygons(terra::ext(csm), crs = "EPSG:3153")
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  out <- forestInputs:::.lidarBCGrid(z, 2024L, tiles, rtm, "chm_p95")
  expect_named(out, c("height", "year"))
  expect_equal(terra::values(out[["height"]], mat = FALSE), c(mean(c(10, 20, 50, 60)), mean(c(30, 40, 70, 80))))
  expect_equal(terra::values(out[["year"]], mat = FALSE), c(2024, 2024))
  expect_error(forestInputs:::.lidarBCGrid(z, 2024L, tiles, rtm, "chm_p99"), "no band")
})

test_that(".lidarBCGrid reads tile zips given with a \"~\" path", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  withr::local_envvar(HOME = d)
  csm <- terra::rast(nrows = 1, ncols = 1, xmin = 0, xmax = 20, ymin = 0, ymax = 20, crs = "EPSG:3153", vals = 5)
  names(csm) <- "chm_p95"
  terra::writeRaster(csm, file.path(d, "t1_csm_1.tif"))
  withr::with_dir(d, utils::zip("t1.zip", "t1_csm_1.tif", flags = "-q"))
  tiles <- terra::as.polygons(terra::ext(csm), crs = "EPSG:3153")
  out <- forestInputs:::.lidarBCGrid("~/t1.zip", 2024L, tiles, csm, "chm_p95")
  expect_equal(terra::values(out[["height"]], mat = FALSE), 5)
})

test_that("prepInputsLidarBC: two callers with their own destinationPath share each tile's download", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  skip_if_not_installed("fs")
  d <- withr::local_tempdir()
  fileUrl <- function(p) paste0("file://", normalizePath(p))
  ## a served folder: two tiles and the index
  srv <- file.path(d, "server"); dir.create(srv)
  for (k in 1:2) {
    csm <- terra::rast(nrows = 1, ncols = 2, xmin = (k - 1) * 40, xmax = k * 40, ymin = 0, ymax = 20,
                       crs = "EPSG:3153", vals = c(10, 30) * k)
    names(csm) <- "chm_p95"
    terra::writeRaster(csm, file.path(srv, sprintf("t%d_csm_1.tif", k)))
    withr::with_dir(srv, utils::zip(sprintf("t%d.zip", k), sprintf("t%d_csm_1.tif", k), flags = "-q"))
  }
  idx <- terra::vect(c("POLYGON ((0 0, 40 0, 40 20, 0 20, 0 0))", "POLYGON ((40 0, 80 0, 80 20, 40 20, 40 0))"),
                     crs = "EPSG:3153")
  idx$status <- "faib_complete"; idx$startdate <- c("20230701", "20240701")
  idx$objstore <- fileUrl(file.path(srv, c("t1.zip", "t2.zip")))
  terra::writeVector(idx, file.path(srv, "index.shp"))
  withr::with_dir(srv, utils::zip("index.zip", list.files(srv, "^index\\."), flags = "-q"))
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) fileUrl(file.path(srv, "index.zip")))

  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 20, crs = "EPSG:3153")
  shared <- file.path(d, "shared")
  a <- prepInputsLidarBC(rtm, file.path(d, "elfA"), destinationPathShared = shared, cachePath = file.path(d, "cacheA"))
  b <- prepInputsLidarBC(rtm, file.path(d, "elfB"), destinationPathShared = shared, cachePath = file.path(d, "cacheB"))
  expect_equal(terra::values(a[["height"]], mat = FALSE), c(20, 40))
  expect_equal(terra::values(a[["year"]], mat = FALSE), c(2023, 2024))
  expect_equal(terra::values(b, mat = FALSE), terra::values(a, mat = FALSE))
  ## one download per tile: both callers' files and the shared one are the same file
  for (z in c("t1.zip", "t2.zip")) {
    expect_true(all(file.exists(file.path(d, c("shared", "elfA", "elfB"), z))))
    expect_length(unique(fs::file_info(file.path(d, c("shared", "elfA", "elfB"), z))$inode), 1L)
  }
  expect_null(getOption("reproducible.destinationPathShared"))
})
