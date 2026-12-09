test_that("NRCan downloads get a browser user agent unless the user set one", {
  ua <- function() .withBrowserUserAgent(getOption("reproducible.useragent"))
  withr::local_options(reproducible.useragent = reproducible::reproducibleOptions()[["reproducible.useragent"]])
  expect_identical(ua(), forestInputs:::.browserUserAgent)
  withr::local_options(reproducible.useragent = NULL)
  expect_identical(ua(), forestInputs:::.browserUserAgent)
  expect_null(getOption("reproducible.useragent")) # restored afterwards
  withr::local_options(reproducible.useragent = "mine")
  expect_identical(ua(), "mine")
})
