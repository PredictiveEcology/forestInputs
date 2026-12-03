test_that("replaceAgeInFires() dates fires from a startTime after 2023", {
  ages <- terra::rast(nrows = 1, ncols = 3, vals = 100L)
  fires <- terra::rast(ages, vals = c(2010, 2020, NA))
  out <- replaceAgeInFires(ages, fires, startTime = 2025)
  expect_equal(terra::values(out, mat = FALSE), c(15, 5, 100))
})

test_that("replaceAgeInFires() dates fires from the latest fire when startTime is not a year", {
  ages <- terra::rast(nrows = 1, ncols = 3, vals = 100L)
  fires <- terra::rast(ages, vals = c(2010, 2020, NA))
  out <- suppressMessages(replaceAgeInFires(ages, fires, startTime = 0))
  expect_equal(terra::values(out, mat = FALSE), c(10, 0, 100))
})
