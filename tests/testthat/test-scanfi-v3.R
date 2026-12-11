test_that("scanfiV3ToCanadaLCC covers codes 1-20 and 255, exactly once each", {
  expect_identical(sort(scanfiV3ToCanadaLCC$scanfiV3), sort(c(1:20, 255L)))
  expect_false(any(duplicated(scanfiV3ToCanadaLCC$scanfiV3)))

  ## burn scars (4) keep their own code, not a Canada LCC code
  expect_identical(scanfiV3ToCanadaLCC$lcc[scanfiV3ToCanadaLCC$scanfiV3 == 4], 60)
  expect_true(is.na(scanfiV3ToCanadaLCC$lcc[scanfiV3ToCanadaLCC$scanfiV3 == 255]))
  expect_identical(scanfiV3ToCanadaLCC$lcc[scanfiV3ToCanadaLCC$scanfiV3 %in% c(7, 8)], c(50, 50))
  expect_identical(scanfiV3ToCanadaLCC$lcc[scanfiV3ToCanadaLCC$scanfiV3 %in% 17:19], c(0, 0, 0))
})

test_that(".applySCANFIv3Crosswalk() recodes a synthetic v3 raster to Canada LCC codes", {
  r <- terra::rast(nrows = 1, ncols = 21, xmin = 0, xmax = 21000, ymin = 0, ymax = 1000,
                   crs = "EPSG:3979")
  terra::values(r) <- c(1:20, 255L)

  out <- forestInputs:::.applySCANFIv3Crosswalk(r)

  expect_identical(
    as.vector(terra::values(out)),
    c(20, 30, 33, 60, 40, 100, 50, 50, 220, 230,
      210, 210, 210, 210, 210, 210, 0, 0, 0, 31, NA)
  )
})

test_that("scanfiV3Years are the years of the inputs table's row, and .scanfiV3Url() builds each year's url", {
  yrs <- as.integer(strsplit(inputsTable("scanfi_lcc_v3")$year, "-")[[1]])
  expect_identical(scanfiV3Years, yrs[1]:yrs[2])
  expect_identical(
    forestInputs:::.scanfiV3Url(2020),
    paste0("https://download-telecharger.services.geo.ca/pub/nrcan_rncan/Forests_Foret/",
           "SCANFI/v3/cog_SCANFI_landcover_2020_v3_20260528.tif")
  )
  expect_error(forestInputs:::.scanfiV3Url(1900), "does not exist")
  expect_error(prepInputsSCANFIv3LCC(year = 1900), "does not exist")
})

test_that("prepInputsSCANFIv3LCC() reads the year's file with a browser user agent and recodes it", {
  v3 <- terra::rast(nrows = 2, ncols = 3, xmin = 0, xmax = 90, ymin = 0, ymax = 60,
                    crs = "EPSG:3979", vals = c(1L, 2L, 4L, 8L, 9L, 17L))
  got <- NULL
  local_mocked_bindings(prepInputs = function(...) {
    got <<- c(list(...), ua = getOption("reproducible.useragent"))
    v3
  })
  withr::local_options(reproducible.useragent = NULL)
  out <- prepInputsSCANFIv3LCC(year = 2020, cropTo = v3, destinationPath = tempdir())
  expect_identical(got$url, forestInputs:::.scanfiV3Url(2020))
  expect_identical(got$targetFile, "cog_SCANFI_landcover_2020_v3_20260528.tif")
  expect_identical(got$ua, forestInputs:::.browserUserAgent)
  expect_true(all(c("cropTo", "destinationPath") %in% names(got)))
  expect_identical(as.vector(terra::values(out, mat = FALSE)), c(20, 30, 60, 50, 220, 0))
})

test_that(".isSCANFIv3AccessError() recognizes https access failures but not other errors", {
  expect_true(forestInputs:::.isSCANFIv3AccessError(simpleError("HTTP response code said 403")))
  expect_true(forestInputs:::.isSCANFIv3AccessError(simpleError("curl error: Could not open connection")))
  expect_true(forestInputs:::.isSCANFIv3AccessError(simpleError("Operation timed out")))

  expect_false(forestInputs:::.isSCANFIv3AccessError(simpleError("subscript out of bounds")))
  expect_false(forestInputs:::.isSCANFIv3AccessError(simpleError("non-numeric argument")))
})

test_that(".withSCANFIv3Access explains an access failure, names the new host and keeps the original error", {
  err <- tryCatch(
    forestInputs:::.withSCANFIv3Access(
      stop(simpleError("HTTP response code said 403")),
      what = "the SCANFI v3 land cover map",
      dataYear = 2020
    ),
    error = function(e) conditionMessage(e)
  )
  flat <- gsub("[[:space:]]+", " ", err)

  expect_match(flat, "Could not download the SCANFI v3 land cover map (V3 2020)", fixed = TRUE)
  expect_match(flat, "download-telecharger.services.geo.ca", fixed = TRUE)
  expect_match(flat, "browser user agent", fixed = TRUE)
  expect_match(flat, "HTTP response code said 403", fixed = TRUE)
  expect_false(grepl("ftp.maps.canada.ca", flat, fixed = TRUE))
})

test_that(".withSCANFIv3Access says there is no connection when the server cannot be reached", {
  msg <- function(e) tryCatch(
    forestInputs:::.withSCANFIv3Access(stop(e), what = "the SCANFI v3 land cover map", dataYear = 2020),
    error = function(e) gsub("[[:space:]]+", " ", conditionMessage(e))
  )

  for (original in c("curl error: Could not resolve host: download-telecharger.services.geo.ca",
                     "Failed to connect to download-telecharger.services.geo.ca port 443: Connection refused")) {
    flat <- msg(simpleError(original))
    expect_match(flat, "no internet connection", fixed = TRUE)
    expect_match(flat, "machine with internet", fixed = TRUE)
    expect_false(grepl("retry later|under load", flat))
    expect_match(flat, original, fixed = TRUE)
  }

  flat <- msg(simpleError("HTTP response code said 403"))
  expect_match(flat, "retry later", fixed = TRUE)
  expect_false(grepl("no internet connection", flat, fixed = TRUE))
})

test_that(".withSCANFIv3Access leaves unrelated errors alone", {
  err <- tryCatch(
    forestInputs:::.withSCANFIv3Access(stop("something else broke"), what = "the SCANFI v3 land cover map"),
    error = function(e) conditionMessage(e)
  )
  expect_identical(err, "something else broke")
})

## header-only checks of the NRCan host: a range request of one byte, never a whole file
nrcanStatus <- function(url, userAgent) {
  h <- curl::new_handle(useragent = userAgent, range = "0-0", nobody = FALSE)
  curl::curl_fetch_memory(url, handle = h)$status_code
}

test_that("NRCan's host serves a SCANFI v3 year, the Canada land cover and the kNN layers only with a browser user agent", {
  skip_on_cran()
  skip_if_offline("download-telecharger.services.geo.ca")
  skip_if_not_installed("curl")

  ua <- withBrowserUserAgent(getOption("reproducible.useragent"))
  urls <- c(forestInputs:::.scanfiV3Url(1985), forestInputs:::.scanfiV3Url(2025),
            forestInputs:::.input("canada_lcc", year = 2010),
            forestInputs:::.input("knn_biomass", year = 2011))
  for (u in urls) {
    expect_true(nrcanStatus(u, ua) %in% c(200L, 206L), info = u)
  }
  expect_identical(nrcanStatus(urls[1], "https://github.com/PredictiveEcology/reproducible"), 403L)
})

test_that("urlFileNames() lists a kNN folder with the browser user agent, and is NULL for a folder that is not there", {
  skip_on_cran()
  skip_if_offline("download-telecharger.services.geo.ca")

  files <- urlFileNames(forestInputs:::.input("knn_species", year = 2011))
  expect_true("NFI_MODIS250m_2011_kNN_Species_Pice_Mar_v1.tif" %in% files)
  expect_null(urlFileNames("https://download-telecharger.services.geo.ca/pub/nrcan_rncan/no_such_folder/"))
})
