test_that("prepInputsLCC() takes its url, archive and target file from the inputs table, with a browser user agent", {
  got <- NULL
  local_mocked_bindings(prepInputs = function(...) {
    got <<- c(list(...), ua = getOption("reproducible.useragent"))
    terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  })
  withr::local_options(reproducible.useragent = NULL, reproducible.rasterRead = "terra::rast")
  for (y in c(2010, 2015)) {
    prepInputsLCC(year = y, destinationPath = tempdir())
    expect_identical(got$url, forestInputs:::.input("canada_lcc", year = y))
    expect_match(got$url, "^https://download-telecharger.services.geo.ca/")
    expect_identical(as.character(got$archive), paste0("CanadaLandcover", y, ".zip"))
    expect_identical(as.character(got$targetFile), paste0("CAN_LC_", y, "_CAL.tif"))
    expect_identical(got$ua, forestInputs:::.browserUserAgent)
  }
  expect_error(prepInputsLCC(year = 1999, destinationPath = tempdir()), "Other LCC covers")
})
