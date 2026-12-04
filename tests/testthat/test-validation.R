## validateStandInputs() and its steps on small made-up landscapes; no downloads (the check of the inputs'
## published versions is replaced by a stub).
noRemote <- function(url) list(status = 200L, lastModified = "Tue, 01 Dec 2026 00:00:00 GMT", size = "1")

## a 240 m template (2 x 2 pixels, all forest) and its 30 m grid
tiny <- function() {
  tmpl <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 480, ymin = 0, ymax = 480, crs = "EPSG:3978", vals = 50)
  list(tmpl = tmpl, fine = terra::rast(terra::ext(tmpl), resolution = 30, crs = terra::crs(tmpl)))
}

test_that("each rule changes one period's fire rule; the default is prepInputsDisturbanceYear()'s", {
  ## pixel 1: NFDB 1960; 2: NFDB and NBAC 1990; 3: CanLaD fire 1995; 4: CanLaD fire 2000 and NTEMS 2001 (one fire,
  ## dated 2001 by NTEMS as in disturbancesByYear()); 5: NFDB 1978 and NBAC 1979; 6: CanLaD harvest 2005; 7: Pre-CanLaD fire 1966, NFDB 1967
  ev <- data.table::data.table(
    i =    c(1L,    2L,    2L,    3L,    4L,    4L,    5L,    5L,    6L,    7L,    7L),
    year = c(1960L, 1990L, 1990L, 1995L, 2001L, 2001L, 1978L, 1979L, 2005L, 1966L, 1967L),
    frac = c(1,     1,     1,     0.6,   0.75,  0.8,   1,     1,     0.6,   0.9,   1),
    src =  c("N",   "N",   "B",   "C",   "C",   "T",   "N",   "B",   "CH",  "P",   "N"))
  last <- function(rule, f = 0.5) forestInputs:::.lastYear(forestInputs:::.ruleEvents(ev, rule, f, 2022L), 7L, 2022L)
  expect_identical(last("final"), c(1960L, 1990L, 1995L, 2001L, NA, 2005L, 1966L))
  expect_identical(last("y1985:C|T"), c(1960L, NA, 1995L, 2001L, NA, 2005L, 1966L))     # no NFDB-NBAC agreement
  expect_identical(last("y1985:T"), c(1960L, NA, NA, 2001L, NA, 2005L, 1966L))          # NTEMS fires alone
  expect_identical(last("y1985:C&T"), c(1960L, NA, NA, 2001L, NA, 2005L, 1966L))        # both, within a year
  expect_identical(last("y1985:none"), c(1960L, NA, NA, NA, NA, 2005L, 1966L))          # harvest still counts
  expect_identical(last("y1950:P"), c(NA, 1990L, 1995L, 2001L, NA, 2005L, 1966L))       # 1950-1971: Pre-CanLaD alone
  expect_identical(last("y1950:P&N"), c(NA, 1990L, 1995L, 2001L, NA, 2005L, 1966L))
  expect_identical(last("y1950:N"), c(1960L, 1990L, 1995L, 2001L, NA, 2005L, 1967L))
  expect_identical(last("y1972:N"), c(1960L, 1990L, 1995L, 2001L, 1978L, 2005L, 1966L)) # 1972-1984: NFDB alone
  expect_identical(last("y1972:P|N&B"), c(1960L, 1990L, 1995L, 2001L, 1978L, 2005L, 1966L)) # agree within a year
  expect_identical(last("final", 0.8), c(1960L, 1990L, NA, 2001L, NA, NA, 1966L))           # raster records need a share >= f (NTEMS alone)
  rt <- forestInputs:::.ruleTable()
  expect_identical(rt[rule == "y1985:C&T|N&B", fireRule], "(CanLaD and NTEMS) or (NFDB and NBAC)")
  expect_identical(unique(rt$period), c("all", "1950-1971", "1972-1984", "1985 on"))
})

test_that("validationEvents gives each source's share of each pixel, and the polygon years", {
  td <- withr::local_tempdir()
  x <- tiny()
  w <- function(v, nm) terra::writeRaster(terra::rast(x$fine, vals = as.vector(t(v))), file.path(td, paste0(nm, ".tif")))
  m <- function() matrix(0L, 16, 16)
  py <- m(); py[1:8, 1:4] <- 1970L; py[9:16, 9:16] <- 999L          # pixel 1 half, pixel 4 all (unknown year)
  pt <- m(); pt[1:8, 1:4] <- 2L; pt[9:16, 9:16] <- 3L
  w(py, "precanlad_year"); w(pt, "precanlad_type")
  c85 <- m(); c85[1:8, 9:16] <- 1L; c85[9:12, 1:8] <- 2L                # pixel 2 all fire, pixel 3 half harvest
  w(c85, "canlad_1985"); w(m(), "canlad_1986")
  nf <- m(); nf[1:2, 9:16] <- 1990L; w(nf, "ntems_fire")
  w(m(), "ntems_harvest")
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  f <- validationEvents(x$tmpl, td, td, nfdbURL = NULL, nbacURL = NULL)
  ev <- readRDS(f)
  data.table::setkey(ev, src, i, year)
  expect_equal(as.list(ev[src == "P", list(i, year, frac)]), list(i = 1L, year = 1970L, frac = 0.5))
  expect_equal(as.list(ev[src == "PH", list(i, year, frac)]), list(i = 4L, year = 1955L, frac = 1))
  expect_equal(as.list(ev[src == "C", list(i, year, frac)]), list(i = 2L, year = 1985L, frac = 1))
  expect_equal(as.list(ev[src == "CH", list(i, year, frac)]), list(i = 3L, year = 1985L, frac = 0.5))
  expect_equal(as.list(ev[src == "T", list(i, year, frac)]), list(i = 2L, year = 1990L, frac = 0.25))
  expect_true(file.exists(file.path(td, "inputs_events.csv")))
})

## a 30 km landscape: 9 blocks of 10 km, three zones, heights that grow with time since a fire
landscape <- function(td) {
  tmpl <- terra::rast(nrows = 125, ncols = 125, xmin = 0, xmax = 30000, ymin = 0, ymax = 30000, crs = "EPSG:3978", vals = 50)
  n <- terra::ncell(tmpl)
  set.seed(11)
  burnt <- sort(sample(n, n %/% 3)); yr <- sample(1960:2015, length(burnt), replace = TRUE)
  ev <- rbind(data.table::data.table(i = burnt, year = yr, frac = 1, src = "C"),
              data.table::data.table(i = burnt[yr < 1985], year = yr[yr < 1985], frac = 1, src = "P"))
  ev <- ev[!(src == "C" & year < 1985)]
  saveRDS(ev, file.path(td, "events.rds"))
  age <- rep(120, n); age[burnt] <- 2022 - yr
  h <- pmin(35, age * 0.4) + stats::rnorm(n, 0, 2)
  fine <- terra::disagg(terra::rast(tmpl, vals = h), 8)
  terra::writeRaster(fine, file.path(td, "ntems_height.tif"))
  sa <- terra::disagg(terra::rast(tmpl, vals = pmax(1, 118 + stats::rnorm(n, 0, 20))), 8)
  zones <- terra::rast(tmpl, vals = rep(1:3, length.out = n))
  levels(zones) <- data.frame(ID = 1:3, ecoregion = c("BC_ESSF", "BC_IDF", "BC_ICH"))
  list(tmpl = tmpl, scanfi = sa, zones = zones)
}

test_that("validationHoldout scores every rule on held-out blocks, by scheme, zone and province", {
  td <- file.path(withr::local_tempdir(), "9.9")
  dir.create(td)
  x <- landscape(td)
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  out <- validationHoldout(x$tmpl, td, x$zones, scanfiAge2020 = x$scanfi, nBoot = 20L)
  sc <- data.table::fread(out[["scores"]])
  expect_setequal(sc$rule, names(forestInputs:::.validationRules))
  expect_setequal(sc$scheme, c("regional", "national"))
  expect_true(all(sc$vriEv == "off" & sc$base == "S"))      # no VRI: national data only
  expect_equal(sc[rule == "final", diffVsBase], c(0, 0))
  zs <- data.table::fread(out[["zones"]])
  expect_setequal(zs$zone, c("BC_ESSF", "BC_IDF", "BC_ICH"))
  ps <- data.table::fread(out[["provinces"]])
  expect_identical(unique(ps$province), "all")
  expect_true(all(sc$ELF == "9.9"))
  ## the made-up heights grow with time since a CanLaD (1985 on) or Pre-CanLaD fire: no rule beats the default,
  ## a rule that keeps those fires ties it, one that drops them loses
  expect_true(all(sc$diffVsBase > -1e-6))
  expect_true(all(abs(sc[rule %in% c("y1985:C|T", "y1985:C|T|N", "y1950:P", "y1972:P|N"), diffVsBase]) < 1e-6))
  expect_true(all(sc[rule %in% c("y1985:none", "y1985:T", "y1972:none", "y1950:N"), diffVsBase] > 0))
})

test_that("validationHoldout gives no tables, not an error, when fewer than two blocks have forest and a height", {
  td <- file.path(withr::local_tempdir(), "9.9")
  dir.create(td)
  x <- landscape(td)
  ## a height (e.g. lidar) in one 10 km block only (ELF 12.3: none over its forest)
  h <- terra::rast(file.path(td, "ntems_height.tif"))
  h[terra::xFromCell(h, seq_len(terra::ncell(h))) > 9000 | terra::yFromCell(h, seq_len(terra::ncell(h))) < 21000] <- NA
  terra::writeRaster(h, file.path(td, "oneBlock.tif"))
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  expect_message(out <- validationHoldout(x$tmpl, td, x$zones, scanfiAge2020 = x$scanfi, nBoot = 5L,
                                          heightFile = file.path(td, "oneBlock.tif")), "no held-out test")
  expect_null(out)
})

test_that("validateStandInputs skips a step whose inputs have not changed", {
  root <- withr::local_tempdir()
  td <- file.path(root, "9.9"); dir.create(td)
  x <- landscape(td)
  terra::writeRaster(x$scanfi, file.path(root, forestInputs:::.input("scanfi_age_v2", "target_file", 2020)))
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  r1 <- validateStandInputs("9.9", x$tmpl, x$zones, td, destinationPath = root, steps = "holdout")
  expect_message(r2 <- validateStandInputs("9.9", x$tmpl, x$zones, td, destinationPath = root, steps = "holdout"),
                 "holdout up to date")
  expect_identical(r1$holdoutScores, r2$holdoutScores)
  expect_identical(r1$ecozone, "9")
  expect_error(validateStandInputs("9.8", x$tmpl, x$zones, td, destinationPath = root), "must end in")
})

test_that("the lidar step scores lidar height and NTEMS on the same pixels, once", {
  root <- withr::local_tempdir()
  td <- file.path(root, "9.9"); dir.create(td)
  x <- landscape(td)
  terra::writeRaster(x$scanfi, file.path(root, forestInputs:::.input("scanfi_age_v2", "target_file", 2020)))
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  ## "lidar" over the left third of the landscape: the NTEMS height plus noise, flown in 2024
  calls <- 0L
  testthat::local_mocked_bindings(prepInputsLidarBC = function(rasterToMatch, destinationPath, ..., writeTo) {
    calls <<- calls + 1L
    h <- terra::rast(rasterToMatch)
    v <- terra::values(h, mat = FALSE) + stats::rnorm(terra::ncell(h), 0, 1)
    v[terra::xFromCell(h, seq_len(terra::ncell(h))) > 10000] <- NA
    h <- terra::setValues(h, v)
    out <- c(h, terra::init(h, 2024L)); names(out) <- c("height", "year")
    terra::writeRaster(terra::mask(out, h), writeTo, overwrite = TRUE)
  })
  run <- function() validateStandInputs("9.9", x$tmpl, x$zones, td, destinationPath = root, steps = "lidarHoldout",
                                        lidarPath = file.path(root, "lidar"))
  run()
  expect_equal(calls, 1L)
  lid <- data.table::fread(file.path(td, "lidarbc", "holdout_scores.csv"))
  nts <- data.table::fread(file.path(td, "lidarbc", "ntemsSamePixels", "holdout_scores.csv"))
  ## the same held-out pixels for both heights, a third of the landscape's
  expect_equal(lid[rule == "final" & scheme == "national", pixels], nts[rule == "final" & scheme == "national", pixels])
  expect_lt(nts[rule == "final" & scheme == "national", pixels], terra::ncell(x$tmpl) / 2)
  ## a rerun with nothing changed does nothing
  expect_message(run(), "lidarHoldout up to date")
  expect_equal(calls, 1L)
})

## made-up results of two ELFs sharing a zone
fakeResults <- function(E, d1, n1) {
  hz <- data.table::data.table(rule = c("final", "y1985:C|T", "y1950:P", "y1950:N"), vriEv = "off", base = "S", province = "all",
                               zone = "BC_ESSF", pixels = n1, blocks = 10L, rmse = 6 + c(0, d1), diff = c(0, d1),
                               lo = c(0, d1 - 0.01), hi = c(0, d1 + 0.01), ELF = E)
  hp <- data.table::data.table(province = "British Columbia", rule = c("final", "y1985:C|T", "y1950:P", "y1950:N"), pixels = n1,
                               blocks = 10L, rmse = 6 + c(0, d1), diff = c(0, d1), lo = c(0, d1 - 0.01), hi = c(0, d1 + 0.01), ELF = E)
  pa <- data.table::data.table(ELF = E, plots = c("PSP", "PSP", "PSP", "all", "all"), strategy = c("S", "V", "VR", "S", "V"),
                               visits = c(100L, 100L, 100L, 40L, 40L), MAE = c(40, 30, 35, 50, 30),
                               diffMAE = c(0, -10, -5, 0, -20), lo = c(0, -12, -7, 0, -25), hi = c(0, -8, -3, 0, -15),
                               zone = c(NA, NA, NA, "BC_ESSF", "BC_ESSF"))
  sp <- data.table::data.table(ELF = E, plots = "all", n = 50L, measure = "Leading genus", SCANFI2025 = 0.5,
                               VRI2025 = 0.6, diff = 0.1, lo = 0.05, hi = 0.15)
  inputs <- data.table::data.table(step = c("records", "plots"), name = c("canlad", "bc_plots_psp"), year = c("1985-2025", NA),
                                   url = c(sprintf(forestInputs:::.input("canlad"), 2023L), paste0(forestInputs:::.input("bc_plots_psp"), "faib_header.csv")),
                                   status = "200", remoteModified = "Tue, 01 Dec 2026 00:00:00 GMT", localModified = NA,
                                   checked = "2026-12-02")
  list(ELF = E, ecozone = "14", holdoutScores = NULL, holdoutZones = hz, holdoutProvinces = hp, plotAges = pa,
       species = sp, speciesByZone = NULL, inputs = inputs)
}

test_that("strategyTable picks a winner per region, pools ELFs, and keeps a default row where nothing was tested", {
  st <- strategyTable(list(fakeResults("14.3", c(0.04, -0.03, -0.02), 1000L), fakeResults("14.1", c(0.01, -0.04, -0.03), 3000L)))
  rr <- st[strategy == "regionalBest" & zone == "BC_ESSF" & quantity == "fireRule 1950-1971"]
  expect_identical(rr$choice, "P")
  expect_equal(rr$diffVsDefault, round((-0.03 * 1000 + -0.04 * 3000) / 4000, 3))
  expect_identical(rr$n, 4000L)
  expect_identical(rr$ELF, "14.1;14.3")
  expect_identical(rr$province, "BC")
  ## each period is its own choice: 1985 on has only the default and C|T (worse), so the default stays
  expect_identical(st[strategy == "regionalBest" & zone == "BC_ESSF" & quantity == "fireRule 1985 on"]$choice, "C|T|N&B")
  expect_identical(unique(st[strategy == "nationalBest" & startsWith(quantity, "fireRule")]$zone), "ecozone 14")
  expect_identical(st[strategy == "regionalBest" & zone == "BC_ESSF" & quantity == "baseAge"]$choice, "V")
  expect_identical(st[strategy == "regionalBest" & zone == "*" & quantity == "baseAge"]$choice, "V")
  expect_identical(st[strategy == "regionalBest" & zone == "*" & quantity == "species"]$choice, "VRI")
  sz <- st[strategy == "regionalBest" & zone == "BC_ESSF" & quantity == "species"]
  expect_identical(c(sz$choice, as.character(sz$n)), c("SCANFI", "0"))   # no plots in the zone: the default, n = 0
  expect_true(all(c("inputs", "runDate", "forestInputs", "lo", "hi", "scoreDefault") %in% names(st)))
  bad <- fakeResults("14.3", c(0, 0, 0), 10L); bad$holdoutZones[, private := TRUE]
  expect_error(strategyTable(list(bad)), "private")
})

test_that("validationStale names the ELFs and steps whose inputs changed", {
  st <- strategyTable(list(fakeResults("14.3", c(0.04, -0.03, -0.02), 1000L)))
  testthat::local_mocked_bindings(.remoteVersion = noRemote)
  expect_identical(nrow(validationStale(st)), 0L)
  testthat::local_mocked_bindings(.remoteVersion = function(url)
    if (grepl("faib", url)) list(status = 200L, lastModified = "Mon, 01 Mar 2027 00:00:00 GMT", size = "1") else noRemote(url))
  s <- validationStale(st)
  expect_identical(s$ELF, "14.3")
  expect_match(s$reason, "changed since the run")
  expect_identical(s$redo, "plots, inventory")
})

test_that("the species crosswalk is LandR's, with the spruces lumped and unknown codes unknown", {
  skip_if_not_installed("LandR")
  xw <- forestInputs:::.sppCrosswalk()
  expect_false(anyDuplicated(xw[, c("source", "code")]) > 0)
  expect_identical(xw[source == "BC" & code %in% c("SX", "SW", "SE"), unique(model_species)], "Pice_eng_gla")
  expect_identical(xw[source == "SCANFI" & code == "PICE_ENG_GLA", model_species], "Pice_eng_gla")
  expect_identical(xw[source == "BC" & code == "PL", model_species], "Pinu_con")
  expect_identical(xw[source == "SCANFI" & code == "prcB_other", model_species], "Unk")
})

test_that("the network GDAL settings are undone, so local rasters keep their categories", {
  td <- withr::local_tempdir()
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  levels(r) <- data.frame(ID = 1:4, label = c("a", "b", "c", "d"))
  f <- file.path(td, "cats.tif"); terra::writeRaster(r, f)
  old <- forestInputs:::.gdalNet()
  forestInputs:::.gdalRestore(old)
  expect_true(terra::is.factor(terra::rast(f)))
  expect_identical(forestInputs:::.labelsAt(f, terra::rast(f), 1:4), c("a", "b", "c", "d"))
})
