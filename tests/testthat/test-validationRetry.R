test_that("each retry of a remote read uses a new URL, so GDAL does not reuse a cached bad header", {
  u <- "https://example.invalid/canlad_annual_2002.tif"
  expect_identical(forestInputs:::.retryURL(u, 1L), u)
  expect_identical(forestInputs:::.retryURL(u, 2L), paste0(u, "?try=2"))
  expect_identical(forestInputs:::.retryURL(paste0(u, "?a=1"), 3L), paste0(u, "?a=1&try=3"))
  urls <- vapply(1:4, function(k) forestInputs:::.retryURL(u, k), "")
  expect_false(anyDuplicated(urls) > 0)
})
