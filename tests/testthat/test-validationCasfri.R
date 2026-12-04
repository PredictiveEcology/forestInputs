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

test_that("CASFRI of any vintage: reset by records after its photo (CJ), or used only from 2010 photos (CR)", {
  ## visit 1: photo 1990, fire 2005, visit 2015 -> CJ 10; visit 2: fire before the photo -> CJ = C;
  ## visit 3: no photo year -> no reset; visit 4: photo 2012 -> CR = C; visit 5: fire after the visit -> no reset
  vis <- data.table::data.table(i = 1:5, MEAS_YR = c(2015L, 2015L, 2015L, 2018L, 2010L),
                                cPhoto = c(1990, 2000, NA, 2012, 1990), C = c(80, 60, 70, 50, 40), S = 100)
  ev <- data.table::data.table(i = c(1L, 2L, 3L, 4L, 5L, 1L), year = c(2005L, 1995L, 2005L, 2000L, 2012L, 2006L),
                               frac = c(1, 1, 1, 1, 1, 0.25), src = c("C", "CH", "T", "P", "C", "C"))
  forestInputs:::.casfriVintageAges(vis, ev)
  expect_equal(vis$CJ, c(10, 60, 70, 50, 40))
  expect_equal(vis$CR, c(100, 100, 100, 50, 100))
})

test_that("CASFRI base ages for the held-out test: C everywhere, CR only from 2010 photos; photo coverage", {
  skip_if_not_installed("terra")
  tmpl <- terra::rast(terra::ext(0, 720, 0, 240), resolution = 240, crs = "EPSG:3978", vals = 1)
  cg <- c(terra::rast(tmpl, vals = c(1950, 1980, NA)), terra::rast(tmpl, vals = c(2015, NA, NA)))
  names(cg) <- c("origin", "photo")
  b <- forestInputs:::.casfriBaseAges(cg)
  expect_equal(terra::values(b$C, mat = FALSE), c(1950, 1980, NA))
  expect_equal(terra::values(b$CR, mat = FALSE), c(1950, NA, NA))
  f <- forestInputs:::.casfriPhotoCoverage(cg, tmpl, file.path(withr::local_tempdir(), "p.csv"), "9.9")
  d <- data.table::fread(f)
  expect_equal(c(d$withOrigin, d$shareWithPhoto, d$sharePhoto2010on), c(2, 0.5, 0.5))
  expect_true(d$private)
})
