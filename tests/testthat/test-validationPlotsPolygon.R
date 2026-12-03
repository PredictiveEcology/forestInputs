test_that(".scanfiByPolygon summarises SCANFI over each visit's VRI polygon", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  ## a 2 x 2 grid of 30 m cells: polygon 1 is the left column, polygon 2 the right
  ids <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 60, ymin = 0, ymax = 60, crs = "EPSG:3005",
                     vals = c(1, 2, 1, 2))
  age <- terra::rast(ids, vals = c(10, 40, 30, NA))
  tf <- forestInputs:::.input("scanfi_age_v2", "target_file", 2020)
  ## integer ages, as SCANFI's: polygon 1 has two ages (median a double), polygon 2 one (an integer)
  terra::writeRaster(age, file.path(d, tf), datatype = "INT2U")
  out <- forestInputs:::.scanfiByPolygon(ids, c(1, 2, 1, NA, 3), rep(2020L, 5), d)
  expect_equal(out$mean, c(20, 40, 20, NA, NA))
  expect_equal(out$median, c(20, 40, 20, NA, NA))
  expect_equal(out$max, c(30, 40, 30, NA, NA))
})
