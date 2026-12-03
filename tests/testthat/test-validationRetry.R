test_that("each retry of a remote read uses a new URL, so GDAL does not reuse a cached bad header", {
  u <- "https://example.invalid/canlad_annual_2002.tif"
  expect_identical(forestInputs:::.retryURL(u, 1L), u)
  expect_identical(forestInputs:::.retryURL(u, 2L), paste0(u, "?try=2"))
  expect_identical(forestInputs:::.retryURL(paste0(u, "?a=1"), 3L), paste0(u, "?a=1&try=3"))
  urls <- vapply(1:4, function(k) forestInputs:::.retryURL(u, k), "")
  expect_false(anyDuplicated(urls) > 0)
})

test_that("strategyTable() handles an ELF with no plot or species results", {
  ## an ELF outside BC: holdout evidence only, plotAges a one-row note, species NULL (as 11.3 gave)
  r <- list(ELF = "11.3", ecozone = "11", holdoutScores = NULL, holdoutZones = NULL, holdoutProvinces = NULL,
            plotAges = data.table::data.table(ELF = "11.3", plots = "PSP", visits = 0L, note = "no VRI"),
            species = NULL, speciesByZone = NULL, inputs = NULL)
  expect_no_error(st <- strategyTable(list(r)))
  expect_false(any(st$quantity %in% "species" & st$n > 0, na.rm = TRUE))
})
