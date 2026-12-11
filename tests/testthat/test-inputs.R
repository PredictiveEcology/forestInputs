test_that("the default URLs read from the inputs table are those the functions used before", {
  nrcan <- "https://download-telecharger.services.geo.ca/pub/nrcan_rncan/Forests_Foret"
  f <- formals(prepInputsDisturbanceYear)
  expect_identical(eval(f$nfdbURL), "https://cwfis.cfs.nrcan.gc.ca/downloads/nfdb/fire_poly/current_version/NFDB_poly.zip")
  expect_identical(eval(f$nbacURL), "https://cwfis.cfs.nrcan.gc.ca/downloads/nbac/NBAC_1972to2025_20260513_shp.zip")
  expect_identical(eval(f$canladURL), paste0(nrcan, "/canlad_including_insect_defoliation/v1.1/TS_FinalFilter_20260508"))
  expect_identical(eval(f$canladFile), "canlad_annual_%d_v1_1_20260508.tif")
  expect_identical(eval(f$preCanladURL), paste0(nrcan, "/canada_disturbances_1965to1984/v2"))
  expect_identical(eval(f$preCanladFiles), c(year = "preCanlad_disturbanceYear_v2_20251126.tif",
                                             type = "preCanlad_disturbanceType_v2_20251126.tif"))
  expect_identical(eval(f$ntemsURL), "https://opendata.nfis.org/downloads/forest_change")
  expect_identical(eval(f$ntemsFiles), c(fire = "CA_Forest_Fire_1985-2022", harvest = "CA_Forest_Harvest_1985-2022"))
  expect_identical(eval(formals(prepInputsStandAgeMap)$fireURL), eval(f$nfdbURL))
  expect_identical(forestInputs:::.input("knn_age", year = 2011),
                   paste0(nrcan, "/canada-forests-attributes_attributs-forests-canada/2011-attributes_attributs-2011/",
                          "NFI_MODIS250m_2011_kNN_Structure_Stand_Age_v1.tif"))
  expect_identical(forestInputs:::.input("scanfi_age_v2", year = 2020),
                   "https://drive.google.com/file/d/1nXPS3bpFUESYieNfXO25OKlZJEgqtRnD")
})

test_that("the inputs table has the hsaCEtool columns, and one row per name and year", {
  tab <- inputsTable()
  expect_true(all(c("name", "title", "theme", "url", "path", "target_file", "archive", "access",
                    "provider", "terms", "notes", "year", "mirror") %in% names(tab)))
  expect_false(anyDuplicated(tab[, c("name", "year")]) > 0)
  expect_true(all(tab$access %in% c("public", "restricted")))
  expect_true(all(!is.na(tab$url) | !is.na(tab$path)))
})

test_that("each SCANFI age row's mirror is the mirror's copy of its Drive file", {
  m <- utils::read.csv(system.file("extdata", "arbutus_manifest_SCANFI_v2.csv", package = "forestInputs"))
  a <- inputsTable("scanfi_age_v2")
  expect_equal(nrow(a), 9L)
  expect_identical(m$url[match(sub(".*/", "", a$url), m$id)], a$mirror)
})

test_that("an unknown name or year is an error, not a silent NULL", {
  expect_error(inputsTable("nope"), "Not in the inputs table")
  expect_error(forestInputs:::.input("scanfi_age_v2", year = 1999), "0 rows")
  expect_error(prepInputsStandAgeMap(dataSource = "SCANFI", dataVersion = "V2", dataYear = 1999,
                                     destinationPath = tempdir(), fireURL = NA), "available for 1985")
})

test_that("no input comes from NRCan's old FTP host, which stopped answering in 2026-12", {
  tab <- inputsTable()
  expect_false(any(grepl("ftp.maps.canada.ca", c(tab$url, tab$mirror, tab$path), fixed = TRUE)))
  ## every NRCan file is on the host that needs a browser user agent
  nrcan <- tab[grepl("nrcan_rncan/", tab$url, fixed = TRUE)]
  expect_gt(nrow(nrcan), 0L)
  expect_true(all(startsWith(nrcan$url, "https://download-telecharger.services.geo.ca/pub/nrcan_rncan/")))
  ## and no R file or help page names the old host either
  files <- c(list.files(testthat::test_path("..", "..", "R"), full.names = TRUE),
             list.files(testthat::test_path("..", "..", "man"), full.names = TRUE))
  skip_if(length(files) == 0L, "source files are not installed")
  expect_false(any(vapply(files, function(f) any(grepl("ftp.maps.canada.ca", readLines(f, warn = FALSE), fixed = TRUE)),
                          logical(1))))
})

test_that("the sources moved from LandR are in the table, one row per year", {
  expect_identical(forestInputs:::.input("scanfi_lcc_v3"),
                   paste0("https://download-telecharger.services.geo.ca/pub/nrcan_rncan/Forests_Foret/SCANFI/v3/",
                          "cog_SCANFI_landcover_%d_v3_20260528.tif"))
  expect_identical(inputsTable("canada_lcc")$year, c("2005", "2010", "2015"))
  expect_identical(forestInputs:::.input("canada_lcc", "archive", year = 2010), "CanadaLandcover2010.zip")
  expect_identical(inputsTable("knn_species")$year, c("2001", "2011"))
  expect_identical(inputsTable("knn_biomass")$year, c("2001", "2011"))
  expect_true(all(endsWith(inputsTable("knn_species")$url, "/")))
})
