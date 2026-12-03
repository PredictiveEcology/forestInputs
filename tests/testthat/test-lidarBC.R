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
  two <- prepInputsLidarBC(rtm, file.path(d, "two"), cores = 2L)
  expect_equal(terra::values(two, mat = FALSE), terra::values(one, mat = FALSE))
  expect_equal(terra::values(two[["year"]], mat = FALSE), c(2023, 2024))
})
