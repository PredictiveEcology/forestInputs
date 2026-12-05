## a tile zip as LidarBC serves it: a 20 m canopy structure metrics stack and a 1 m model to be ignored
.fakeTile <- function(dir, name, ext, p95) {
  csm <- terra::rast(nrows = 2, ncols = length(p95) / 2, extent = ext, crs = "EPSG:3153", nlyrs = 2)
  terra::values(csm) <- cbind(seq_along(p95), p95)
  names(csm) <- c("chm_avg", "chm_p95")
  terra::writeRaster(csm, file.path(dir, paste0(name, "_csm_1.tif")))
  terra::writeRaster(csm[[1]], file.path(dir, paste0(name, "_bem_chm_1.tif")))
  withr::with_dir(dir, utils::zip(paste0(name, ".zip"), paste0(name, c("_csm_1.tif", "_bem_chm_1.tif")),
                                  flags = "-q"))
  file.path(dir, paste0(name, ".zip"))
}

test_that(".lidarCSM reads one metric inside a tile zip, in memory, with the year as a layer", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  z <- .fakeTile(d, "t1", terra::ext(0, 80, 0, 40), c(10, 20, 30, 40, 50, 60, 70, 80))
  r <- forestInputs:::.lidarCSM(z, "chm_p95", 2024L)
  expect_named(r, c("height", "year"))
  expect_true(terra::inMemory(r)[1])
  expect_equal(terra::values(r[["height"]], mat = FALSE), c(10, 20, 30, 40, 50, 60, 70, 80))
  expect_equal(unique(terra::values(r[["year"]], mat = FALSE)), 2024)
  expect_error(forestInputs:::.lidarCSM(z, "chm_p99", 2024L), "no band")
  ## the zip is closed again: terra::toMemory() left it open, one more file per tile (Linux only: /proc)
  if (dir.exists("/proc/self/fd")) {
    nOpen <- function() length(list.files("/proc/self/fd"))
    before <- nOpen()
    for (i in 1:5) forestInputs:::.lidarCSM(z, "chm_p95", 2024L)
    expect_equal(nOpen(), before)
  }
  ## a "~" path: GDAL does not expand it inside /vsizip/
  withr::local_envvar(HOME = d)
  expect_equal(terra::values(forestInputs:::.lidarCSM("~/t1.zip", "chm_p95", 2024L)[["height"]], mat = FALSE)[1], 10)
})

.fakeServer <- function(d) {
  fileUrl <- function(p) paste0("file://", normalizePath(p))
  ## a served folder: two tiles on two map sheets, and the index
  srv <- file.path(d, "server"); dir.create(srv)
  .fakeTile(srv, "t1", terra::ext(0, 40, 0, 40), c(10, 30, 10, 30))
  .fakeTile(srv, "t2", terra::ext(40, 80, 0, 40), c(20, 60, 20, 60))
  idx <- terra::vect(c("POLYGON ((0 0, 40 0, 40 40, 0 40, 0 0))", "POLYGON ((40 0, 80 0, 80 40, 40 40, 40 0))"),
                     crs = "EPSG:3153")
  idx$map_tile <- c("092A001111", "092A002111")
  idx$status <- "faib_complete"; idx$startdate <- c("20230701", "20240701")
  idx$objstore <- fileUrl(file.path(srv, c("t1.zip", "t2.zip")))
  terra::writeVector(idx, file.path(srv, "index.shp"))
  withr::with_dir(srv, utils::zip("index.zip", list.files(srv, "^index\\."), flags = "-q"))
  fileUrl(file.path(srv, "index.zip"))
}

test_that("prepInputsLidarBC: each tile onto the grid; two callers with their own destinationPath share each download", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  skip_if_not_installed("fs")
  d <- withr::local_tempdir()
  indexUrl <- .fakeServer(d)
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)

  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  shared <- file.path(d, "shared")
  withr::local_options(reproducible.cachePath = file.path(d, "cache")) # the project's one cache
  a <- prepInputsLidarBC(rtm, file.path(d, "elfA"), destinationPathShared = shared, writeTo = file.path(d, "a.tif"))
  withr::local_envvar(HOME = d) # the second caller's folder as a "~" path
  b <- prepInputsLidarBC(rtm, "~/elfB", destinationPathShared = shared)
  expect_true(terra::compareGeom(a, rtm))
  expect_named(a, c("height", "year"))
  expect_equal(terra::values(a[["height"]], mat = FALSE), c(20, 40))
  expect_equal(terra::values(a[["year"]], mat = FALSE), c(2023, 2024))
  expect_equal(terra::sources(a), normalizePath(file.path(d, "a.tif")))
  expect_equal(terra::values(b, mat = FALSE), terra::values(a, mat = FALSE))
  ## one subfolder per map sheet; one download per tile: each caller's copy is the shared file
  for (k in 1:2) {
    z <- paste0("t", k, ".zip"); sheet <- c("092A001", "092A002")[k]
    f <- c(file.path(shared, z), file.path(d, c("elfA", "elfB"), sheet, z))
    expect_true(all(file.exists(f)))
    expect_length(unique(fs::file_info(f)$inode), 1L)
    expect_true(file.exists(file.path(d, "elfA", sheet, paste0("t", k, "_chm_p95_grid.tif"))))
  }
  expect_null(getOption("reproducible.destinationPathShared"))

  ## a rerun gets each piece back from the cache: no tile is read (or projected, or written) again
  local_mocked_bindings(.lidarCSM = function(...) stop("a tile was read again"))
  a2 <- prepInputsLidarBC(rtm, file.path(d, "elfA"), destinationPathShared = shared, writeTo = file.path(d, "a2.tif"))
  expect_equal(terra::values(a2, mat = FALSE), terra::values(a, mat = FALSE))
  expect_true(dir.exists(file.path(d, "cache")))
})

test_that("prepInputsLidarBC says so when no tile lies over the study area", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  indexUrl <- .fakeServer(d)
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  ## a study area with no cells inside the grid's rectangle, as in ELFs 12.3 and 13.2.1
  m <- terra::init(rtm, NA_real_)
  expect_message(h <- prepInputsLidarBC(rtm, file.path(d, "elf"), maskTo = m), "no tiles over the study area")
  expect_null(h)
})

test_that("prepInputsLidarBC with cores = 2 gives the same grid, in separate R processes", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  ## the workers load the installed forestInputs, which under devtools::load_all() is not this one
  skip_if(isNamespaceLoaded("pkgload") && pkgload::is_dev_package("forestInputs"))
  d <- withr::local_tempdir()
  indexUrl <- .fakeServer(d)
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  one <- prepInputsLidarBC(rtm, file.path(d, "one"), cores = 1L)
  ## as text, as a value from a queue can be: two R processes on this machine, not a host called "2"
  two <- prepInputsLidarBC(rtm, file.path(d, "two"), cores = "2")
  expect_equal(terra::values(two, mat = FALSE), terra::values(one, mat = FALSE))
  expect_equal(terra::values(two[["year"]], mat = FALSE), c(2023, 2024))
})

test_that(".lidarTilesOver drops tiles just outside a large grid that its outline in BC Albers takes in", {
  skip_if_not_installed("terra")
  ## ELF 14.1's 30 m grid (NTEMS, Canada Lambert conformal conic) and two real map tiles just below its bottom
  ## edge, from the LidarBC index: a straight-edged outline of the grid in BC Albers takes them in, and the
  ## grid could not be cut to them ("extents do not overlap")
  lcc <- "+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +datum=NAD83 +units=m +no_defs"
  rtm <- terra::rast(terra::ext(-2058060, -1543020, 7335060, 8094900), resolution = 30, crs = lcc)
  tiles <- terra::vect(c(
    paste("POLYGON ((1275322.93 822013.186, 1273625.157 821915.95, 1273545.948 823307.578, 1273547.299 823307.655,",
          "1273830.167 823323.764, 1274113.034 823339.89, 1274395.9 823356.032, 1274678.766 823372.19,",
          "1274961.63 823388.366, 1275243.246 823404.487, 1275322.93 822013.186))"),
    "POLYGON ((1281949.888 825189.966, 1280253.366 825090.397, 1280172.135 826482.88, 1281868.235 826581.222, 1281949.888 825189.966))",
    ## and one inside the grid, 20 km north of the first
    "POLYGON ((1275322.93 842013.186, 1273625.157 841915.95, 1273545.948 843307.578, 1275243.246 843404.487, 1275322.93 842013.186))"),
    crs = "EPSG:3153")
  kept <- forestInputs:::.lidarTilesOver(tiles, rtm)
  expect_equal(nrow(kept), 1L)
  expect_no_error(terra::crop(rtm, terra::project(terra::buffer(kept, 20), lcc), snap = "out"))
})

test_that(".lidarTilesOver with maskTo keeps only tiles over the study area's cells, not its rectangle", {
  skip_if_not_installed("terra")
  ## two tiles in a grid; the study area (non-NA cells of a 240 m template) covers only the first (ELF 12.3:
  ## every tile over its rectangle lay outside its cells)
  r <- terra::rast(terra::ext(0, 4800, 0, 2400), resolution = 240, crs = "EPSG:3153")
  tiles <- terra::vect(c("POLYGON ((300 300, 1200 300, 1200 1200, 300 1200, 300 300))",
                         "POLYGON ((3300 300, 4200 300, 4200 1200, 3300 1200, 3300 300))"), crs = "EPSG:3153")
  m <- terra::init(r, NA_real_); m[1:10, 1:10] <- 1                       # the western half
  expect_equal(nrow(forestInputs:::.lidarTilesOver(tiles, r)), 2L)
  kept <- forestInputs:::.lidarTilesOver(tiles, r, m)
  expect_equal(nrow(kept), 1L)
  expect_equal(unname(terra::ext(kept)[1]), 300)
  expect_equal(nrow(forestInputs:::.lidarTilesOver(tiles, r, terra::init(r, NA_real_))), 0L)
})

test_that(".lidarJobs holds no raster: each job can go to another R process without its files", {
  skip_if_not_installed("terra")
  tiles <- terra::vect(c("POLYGON ((0 0, 40 0, 40 40, 0 40, 0 0))", "POLYGON ((40 0, 80 0, 80 40, 40 40, 40 0))"),
                       crs = "EPSG:3153")
  tiles$map_tile <- c("092A001111", "092A002111"); tiles$startdate <- c("20230701", "20240701")
  tiles$objstore <- c("https://x/t1.zip", "https://x/t2.zip")
  ## the grid in a temporary file, as terra makes for a large one
  rtm <- terra::writeRaster(terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153",
                                        vals = 1:2), tempfile(fileext = ".tif"))
  jobs <- forestInputs:::.lidarJobs(tiles, rtm, tempdir(), NULL)
  expect_length(jobs, 2L)
  classes <- unlist(rapply(jobs, function(x) class(x)[1], how = "unlist"))
  expect_false(any(grepl("SpatRaster", classes)))
  ## the first tile with its 20 m margin reaches into the second 40 m cell
  expect_equal(unname(jobs[[1]]$to[[1]]), c(0, 80, 0, 40))
})

test_that("prepInputsLidarBC skips a tile whose data lie outside its map tile", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  indexUrl <- .fakeServer(d)
  ## t2's zip holds data 10 km away from its map tile, as LidarBC's 094A032231 does
  srv <- file.path(d, "server"); file.remove(file.path(srv, "t2.zip"), file.path(srv, "t2_csm_1.tif"), file.path(srv, "t2_bem_chm_1.tif"))
  .fakeTile(srv, "t2", terra::ext(10040, 10080, 0, 40), c(20, 60, 20, 60))
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)
  withr::local_options(reproducible.cachePath = file.path(d, "cache"))
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  expect_message(a <- prepInputsLidarBC(rtm, file.path(d, "elf")), "t2.zip skipped")
  expect_equal(terra::values(a[["height"]], mat = FALSE), c(20, NA))
  ## again with a shared folder, from which prepInputs() may read the zip without a copy in the caller's
  expect_message(b <- prepInputsLidarBC(rtm, file.path(d, "elfB"), destinationPathShared = file.path(d, "shared")),
                 "t2.zip skipped")
  expect_equal(terra::values(b[["height"]], mat = FALSE), c(20, NA))
})

test_that("prepInputsLidarBC skips a tile with no canopy structure metrics", {
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  indexUrl <- .fakeServer(d)
  ## t2's zip holds only the 1 m canopy height model, as LidarBC's 094H082412 does
  srv <- file.path(d, "server"); file.remove(file.path(srv, "t2.zip"))
  withr::with_dir(srv, utils::zip("t2.zip", "t2_bem_chm_1.tif", flags = "-q"))
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)
  withr::local_options(reproducible.cachePath = file.path(d, "cache"))
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  expect_message(a <- prepInputsLidarBC(rtm, file.path(d, "elf")), "t2.zip skipped: it has no canopy structure")
  expect_equal(terra::values(a[["height"]], mat = FALSE), c(20, NA))
})

test_that("prepInputsLidarBC's workers run the forestInputs of the caller, not one earlier on .libPaths()", {
  skip_on_cran()
  skip_if_not_installed("terra")
  skip_if_not_installed("withr")
  ## the workers load the installed forestInputs, which under devtools::load_all() is not this one
  skip_if(isNamespaceLoaded("pkgload") && pkgload::is_dev_package("forestInputs"))
  d <- withr::local_tempdir()
  ## an older forestInputs first on the workers' startup library path (R_LIBS), as in an experimentTmux() job,
  ## where the lidar workers ran the project library's older forestInputs
  src <- file.path(d, "forestInputs"); dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(c("Package: forestInputs", "Version: 0.0.0.1", "Title: Old", "Description: Old.", "License: GPL-3",
               "Authors@R: person('a', 'b', role = c('aut', 'cre'), email = 'a@b.c')"), file.path(src, "DESCRIPTION"))
  writeLines("export(.lidarSheet)", file.path(src, "NAMESPACE"))
  writeLines(".lidarSheet <- function(...) stop('the old forestInputs ran')", file.path(src, "R", "old.R"))
  old <- file.path(d, "oldLib"); dir.create(old)
  expect_equal(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", shQuote(old), shQuote(src)),
                       stdout = FALSE, stderr = FALSE), 0L)
  withr::local_envvar(R_LIBS = paste(c(old, .libPaths()), collapse = .Platform$path.sep))
  indexUrl <- .fakeServer(d)
  local_mocked_bindings(.input = function(name, field = "url", year = NULL) indexUrl)
  rtm <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 80, ymin = 0, ymax = 40, crs = "EPSG:3153")
  expect_message(two <- prepInputsLidarBC(rtm, file.path(d, "two"), cores = 2L),
                 paste0("workers; forestInputs from ", find.package("forestInputs")))
  expect_equal(terra::values(two[["height"]], mat = FALSE), c(20, 40))
})
