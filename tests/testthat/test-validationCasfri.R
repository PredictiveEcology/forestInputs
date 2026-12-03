test_that("validationCasfriGrid() averages CASFRI origins to the template and leaves holes NA", {
  skip_if_not_installed("terra")
  crs <- "EPSG:3978"
  tmpl <- terra::rast(terra::ext(0, 480, 0, 240), resolution = 240, crs = crs, vals = 1)
  out <- withr::local_tempdir("casOut_"); out <- file.path(out, "9.9"); dir.create(out)
  priv <- withr::local_tempdir("casPriv_")
  terra::writeRaster(terra::rast(terra::ext(tmpl), resolution = 30, crs = crs, vals = 5),
                     file.path(out, "ntems_height.tif"))
  ## left pixel: half 1950-1960 (origin 1955), half missing (-8887); right pixel: no inventory
  pol <- terra::vect(c("POLYGON ((0 0, 120 0, 120 240, 0 240, 0 0))",
                       "POLYGON ((120 0, 240 0, 240 240, 120 240, 120 0))"), crs = crs)
  pol$lyr1_origin_lower <- c(1950L, -8887L); pol$lyr1_origin_upper <- c(1960L, -8887L)
  pol$stand_photo_year <- c(2010L, 2010L)
  gpkg <- file.path(withr::local_tempdir(), "cas.gpkg")
  terra::writeVector(pol, gpkg, layer = "cas_flat_all_layers_same_row")
  f <- validationCasfriGrid(tmpl, out, gpkg, priv)
  expect_identical(f, file.path(priv, "9.9", "casfri_origin.tif"))
  r <- terra::rast(f)
  expect_true(terra::compareGeom(r, tmpl, stopOnError = FALSE))
  expect_equal(terra::values(r[["origin"]], mat = FALSE), c(1955, NA))
  expect_equal(terra::values(r[["cover"]], mat = FALSE), c(0.5, 0))
  expect_equal(terra::values(r[["photo"]], mat = FALSE), c(2010, NA))
})
