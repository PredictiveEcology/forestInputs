#' Create `standAgeMap`
#'
#' Create the `standAgeMap` raster containing age estimates for `pixelCohortData`.
#' A separate [reproducible::prepInputs()] call will source Canadian National Fire Data Base
#' data to update ages of recently burned pixels. To suppress this, pass NULL/NA `fireURL`

#' @template rasterToMatch
#' @param dataSource Character. One of KNN, NTEMS, or SCANFI.
#'   Defaults to SCANFI for `dataYear` 2020.
#'   Also available:
#'   - KNN for `dataYear` 2011; 2001
#' When `dataSource = "SCANFI"`:
#' - For `dataYear = 2020`, the SCANFI stand age map for 2020 is used directly.
#' - For `dataYear != 2020`, the 2020 SCANFI map is **back-adjusted** to the requested
#'   `dataYear` using NTEMS fire and harvest disturbance layers (1985–2020) and the
#'   2001 kNN stand age map.
#'   Disturbed pixels are assigned ages based on year of disturbance and kNN-based
#'   estimates where applicable, while undisturbed areas are aged by subtracting
#'   the difference between `dataYear` and 2020. Negative ages are set to zero.
#'   This process fills missing or inconsistent SCANFI values and records pixel IDs
#'   that were imputed or adjusted.
#' A separate [reproducible::prepInputs()] call can be used to source Canadian
#' National Fire Database (NFDB) fire polygons, allowing further stand age correction
#' for burned areas. To suppress this, set `fireURL = NULL` or `fireURL = NA`.
#' @param dataYear Numeric. Year for which data is obtained. Can be 2001 or 2011 for KNN, 2020 for SCANFI V1,
#'   or 1985-2025 (5 year intervals) for SCANFI V2.
#' @param dataVersion Character. SCANFI product version for data. Default is currently V2. V1 also available.
#' @param ageURL URL for age map download. Will be supplied based on `dataSource` and `dataYear`
#' @param ageFun passed to 'fun' arg of [reproducible::prepInputs()] of stand age map
#' @param maskWithRTM passed to [reproducible::prepInputs()] of stand age map
#' @param method passed to [reproducible::prepInputs()] for reprojecting the stand age map
#' @param datatype passed to [reproducible::prepInputs()] of stand age map
#' @param writeTo passed to [reproducible::prepInputs()] of stand age map
#' @param firePerimeters fire raster layer fire year values.
#' @param fireURL url to download fire polygons used to update age map. If NULL or NA age
#'   imputation is bypassed. Requires passing `rasterToMatch`. Only used if `firePerimeters`
#'   is missing. Fires after `dataYear` are ignored (see `latestYear` in [prepInputsFireYear()]).
#' @param fireFun passed to [reproducible::prepInputs()] of fire data. Only used if `firePerimeters`
#'   is missing.
#' @param fireField field used to rasterize fire polys. Only used if `firePerimeters`
#'   is missing.
#' @template destinationPath
#' @param ... additional arguments passed to [reproducible::prepInputs()]
#'
#' @return a raster layer stand age map corrected for fires, with an attribute vector of pixel IDs
#'  for which ages were corrected. If no corrections were applied the attribute vector is `integer(0)`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' library(reproducible)
#' ## a small area of boreal forest in northern Alberta
#' ras2match <- terra::rast(terra::ext(-116.2, -116, 58.5, 58.6), res = 0.0025,
#'                          crs = "EPSG:4326", vals = 1)
#' tempDir <- file.path(tempdir(), "ex_prepInputsStandAgeMap")
#'
#' ## NOT USING FIRE PERIMETERS TO CORRECT STAND AGE
#' ## rasterToMatch does not need to be provided, but can be for masking/cropping.
#' standAge <- prepInputsStandAgeMap(
#'   destinationPath = tempDir,
#'   rasterToMatch = ras2match,
#'   fireURL = NA
#' ) ## or NULL
#' attr(standAge, "imputedPixID")
#'
#' ## USING FIRE PERIMETERS TO CORRECT STAND AGE
#' ## ideally, get the firePerimenters layer first
#' firePerimeters <- Cache(prepInputsFireYear,
#'   url = paste0(
#'     "https://cwfis.cfs.nrcan.gc.ca/downloads",
#'     "/nfdb/fire_poly/current_version/NFDB_poly.zip"
#'   ),
#'   destinationPath = tempDir,
#'   rasterToMatch = ras2match
#' )
#'
#' ## Example adjusting SCANFI to 2000 using NTEMS and kNN
#' standAge2000 <- prepInputsStandAgeMap(
#'   destinationPath = tempdir(),
#'   dataSource = "SCANFI",
#'   dataYear = 2000,
#'   rasterToMatch = ras2match
#' )
#' attr(standAge2000, "imputedPixID")
#' }
prepInputsStandAgeMap <- function(
    rasterToMatch = NULL,
    dataSource = "SCANFI",
    dataYear = 2020,
    dataVersion = "V2",
    ageURL = NULL,
    ageFun = "terra::rast",
    maskWithRTM = TRUE,
    method = "bilinear",
    datatype = "INT2U",
    destinationPath = NULL,
    writeTo = NULL,
    firePerimeters = NULL,
    fireURL = inputsUrl("nfdb"),
    fireFun = "terra::vect",
    fireField = "YEAR",
    ...
) {

  dots <- list(...)
  if (is.null(writeTo) && !is.null(dots$filename2)) {
    writeTo <- dots$filename2
  }

  #track pixels that are imputed
  allImputedPixels <- integer(0)

  if (dataSource == "SCANFI") {
    if (dataVersion == "V1") {
      #SCANFI V1 has only one dataYear so age is adjusted using NTEMS disturbance layers
      if (is.null(ageURL)) {
        ageURL <- inputsUrl("scanfi_age_v1")
      }

      standAgeMap <- .withSCANFIAccess(
        prepInputs(
          url = ageURL,
          destinationPath = destinationPath,
          datatype = datatype,
          method = method,
          fun = ageFun,
          to = rasterToMatch,
          ...
        ) |> Cache(.functionName = "prepInputs_ageMapFromSCANFI"),
        what = "the SCANFI stand age map",
        dataYear = dataYear,
        dataVersion = dataVersion,
        urlArg = "ageURL",
        url = ageURL,
        alternatives = c("KNN", "NTEMS")
      )

      if (dataYear != "2020") {
        #use NTEMS to identify disturbances (harvest and fire) that occurred between dataYear and 2020
        #example pixel disturbed in 2002 with dataYear 2000 - use kNN 2001 estimate minus one - if negative, set to 0
        #example pixel disturbed in 1995 with dataYear 2000 -> set stand age to dataYear - YOD = 5
        #example pixel undisturbed with dataYear 2000 -> subtract 20 from SCANFI estimate - if negative, set to 0
        #example pixel disturbed in 2001 with dataYear 2000 - kNN will not have correct age, so set standAge to 16
        #As the largest observed disturbance occurred in 2001 and the time series begins in 1985,
        # the minimum age in 2000 would be 2000 - 1985 + 1
        message(
          "SCANFI data is currently available for 2020 only - age will be adjusted to ",
          dataYear,
          " using various data sources"
        )
        # Download and align NTEMS fire and harvest disturbance layers
        fire_NTEMS <- prepInputs(
          url = inputsUrl("ntems_fire_2020"),
          destinationPath = destinationPath,
          to = standAgeMap,
          method = "near"
        )  |> Cache(.functionName = "prepInputs_CA_ForestFire1985to2020")
        harvest_NTEMS <- prepInputs(
          url = inputsUrl("ntems_harvest_2020"),
          destinationPath = destinationPath,
          to = standAgeMap,
          method = "near"
        ) |> Cache(.functionName = "prepInputs_CA_Harvest1985to2020")
        NAflag(fire_NTEMS) <- 0
        NAflag(harvest_NTEMS) <- 0

        baseKNN <- withBrowserUserAgent(prepInputs(
          url = inputsUrl("knn_age", year = 2001),
          destinationPath = destinationPath,
          to = standAgeMap,
          method = "near"
        ))
        newVals <- data.table::data.table(
          fireYear = as.vector(fire_NTEMS),
          harvestYear = as.vector(harvest_NTEMS),
          pixelID = 1:ncell(standAgeMap)
        )
        newVals <- newVals[
          !is.na(fireYear) | !is.na(harvestYear),
          .(distYear = min(fireYear, harvestYear, na.rm = TRUE)),
          .(pixelID)
        ]
        kNN_AgeAdj <- dataYear - 2001 #if dataYear is 2000, subtract one - if 2010, add nine

        newVals[distYear >= dataYear, newAge := baseKNN[pixelID] + kNN_AgeAdj]
        newVals[distYear < dataYear, newAge := dataYear - distYear]
        newVals[, SCANFIage := standAgeMap[pixelID]]
        if (dataYear == 2000) {
          newVals[distYear == 2001, newAge := 16] #assume these stands were at least 16 (1985 start date of TS)
        }
        #final safety catches - likely disagreement over what is forest
        newVals <- newVals[c(!is.na(newAge) & !is.na(SCANFIage))] #ie kNN and SCANFI agree non-forest
        SCANFI_AgeAdj <- dataYear - 2020
        newStandAgeMap <- standAgeMap + SCANFI_AgeAdj
        newStandAgeMap[newVals$pixelID] <- newVals$newAge
        #some zeroes remain -
        newStandAgeMap[newStandAgeMap < 0] <- 0
        standAgeMap <- newStandAgeMap
        allImputedPixels <- c(newVals$pixelID)
        rm(newStandAgeMap, baseKNN, harvest_NTEMS, fire_NTEMS)
      }
      #if baseYear is 2020, proceed with 2020 standAgeMap
    }
    if (dataVersion == "V2") {
      if (is.null(ageURL)) {
        v2years <- inputsTable("scanfi_age_v2")$year
        if (!as.character(dataYear) %in% v2years) {
          stop("SCANFI V2 data is currently available for ", paste(v2years, collapse = ", "), " only")
        }
        ageURL <- inputsUrl("scanfi_age_v2", year = dataYear)
      }

      standAgeMap <- .withSCANFIAccess(
        prepInputs(
          url = ageURL,
          destinationPath = destinationPath,
          datatype = datatype,
          method = method,
          fun = ageFun,
          to = rasterToMatch,
          ...
        ) |> Cache(.functionName = "prepInputs_ageMapFromSCANFI"),
        what = "the SCANFI stand age map",
        dataYear = dataYear,
        dataVersion = dataVersion,
        urlArg = "ageURL",
        url = ageURL,
        alternatives = c("KNN", "NTEMS")
      )

    }
  }
  else {
    if (is.null(ageURL)) {
      if (dataSource == "KNN") {
        if (!as.character(dataYear) %in% inputsTable("knn_age")$year) {
          stop("KNN data is available for 2001 or 2011 only")
        }
        ageURL <- inputsUrl("knn_age", year = dataYear)
      } else {
        stop("unrecognized dataSource")
      }
    }

    if (is.null(rasterToMatch)) {
      maskWithRTM <- FALSE
    }

    standAgeMap <- withBrowserUserAgent(Cache(
      prepInputs,
      ...,
      maskWithRTM = maskWithRTM,
      method = method,
      datatype = datatype,
      destinationPath = destinationPath,
      url = ageURL,
      rasterToMatch = rasterToMatch
    ))
  }

  #get NFDB fires
  getFires <- if (
    is.null(firePerimeters) && (isFALSE(is.null(fireURL)) && isFALSE(is.na(fireURL)))
  ) {
    TRUE
  } else {
    FALSE
  }

  if (is(standAgeMap, "SpatRaster")) {
    standAgeMap <- as.int(standAgeMap + 0.5)
    # vals <- as.vector(standAgeMap[])
  } else {
    vals <- standAgeMap[]
    standAgeMap[] <- asInteger(vals)
  }


  if (getFires) {
    if (isFALSE(is.null(rasterToMatch))) {
      firePerimeters <- Cache(
        prepInputsFireYear,
        ...,
        url = fireURL,
        fun = fireFun,
        fireField = fireField,
        destinationPath = destinationPath,
        rasterToMatch = rasterToMatch,
        latestYear = as.numeric(dataYear)
      )
    } else {
      message(
        "No 'rasterToMatch' or 'firePerimeters' supplied; ages will NOT be adjusted using fire data."
      )
    }
  }

  if (isFALSE(is.null(firePerimeters))) {
    standAgeMap <- replaceAgeInFires(standAgeMap, firePerimeters, startTime = dataYear)
    imputedPixID <- attr(standAgeMap, "imputedPixID")
    #From SCANFI
    allImputedPixels <- unique(c(allImputedPixels, imputedPixID))
  }

  if (!is.null(writeTo)) {
    standAgeMap <- writeTo(standAgeMap, writeTo, ...)
  }

  attr(standAgeMap, "imputedPixID") <- allImputedPixels
  return(standAgeMap)
}

#' Create a raster of fire perimeters
#'
#' @param ... Additional arguments passed to [reproducible::prepInputs()]
#' @template rasterToMatch
#' @param fireField field used to rasterize fire polys
#' @param earliestYear the earliest fire date to allow
#' @param latestYear the latest fire date to allow. Fires after this year are dropped before
#'   rasterizing, so each pixel holds its latest fire year at or before `latestYear` (a pixel
#'   burned in 1980 and 2015 holds 1980 for `latestYear = 1990`). Default `Inf`: no limit, each
#'   pixel holds its most recent fire.
#' @param urlPre1972 URL of an archive of fires before 1972 to read as well. Since its 2025
#'   release the Canadian National Fire Database (NFDB) ships those fires in a separate archive,
#'   `NFDB_poly_pre1972.zip`, beside `NFDB_poly.zip`. The default uses that archive when `url` is
#'   CWFIS's current-version `NFDB_poly.zip` and `earliestYear` is before 1972, and `NULL`
#'   otherwise. It is read only when the records from `url` hold no fire before 1972, as a
#'   local copy of an older release under the same URL does. `NULL` reads `url` only.
#'
#' @return a `SpatRaster` layer of fire perimeters with fire year values.
#'
#' @export
#'
#' @examplesIf !isTRUE(as.logical(Sys.getenv("CI"))) && requireNamespace("withr", quietly = TRUE)
#' ## NOTE: runs locally, skipped on CI -- downloads NFDB_poly.zip from
#' ## cwfis.cfs.nrcan.gc.ca (same predicate as testthat::skip_on_ci())
#' withr::local_options(list(
#'   reproducible.useTerra = TRUE,
#'   reproducible.rasterRead = "terra::rast"
#' ))
#'
#' ## a small area of boreal forest in northern Alberta
#' ras2match <- terra::rast(terra::ext(-116.2, -116, 58.5, 58.6), res = 0.0025,
#'                          crs = "EPSG:4326", vals = 1)
#'
#' firePerimeters <- prepInputsFireYear(
#'   url = paste0(
#'     "https://cwfis.cfs.nrcan.gc.ca/downloads/",
#'     "nfdb/fire_poly/current_version/NFDB_poly.zip"
#'   ),
#'   destinationPath = file.path(tempdir(), "ex_prepInputsFireYear"),
#'   rasterToMatch = ras2match,
#'   earliestYear = 1950
#' )
#'
#' if (interactive()) {
#'   terra::plot(firePerimeters)
#' }
#'
#' withr::deferred_run()
#'
prepInputsFireYear <- function(..., rasterToMatch, fireField = "YEAR", earliestYear = 1950,
                              latestYear = Inf,
                              urlPre1972 = .nfdbPre1972URL(list(...)$url, earliestYear)) {
  if (!inherits(rasterToMatch, "SpatRaster")) {
    rasterToMatch <- terra::rast(rasterToMatch)
  }
  rd <- .readFirePolys(..., rasterToMatch = rasterToMatch, fireField = fireField,
                       latestYear = latestYear, urlPre1972 = urlPre1972)
  allFires <- rd$fires

  ## If no valid polygons, return empty raster
  if (nrow(allFires) == 0) {
    return(rast(rasterToMatch, vals = NA))
  }

  if (!terra::same.crs(allFires, rasterToMatch)) {
    allFires <- terra::project(allFires, rasterToMatch)
  }
  ## fun = max to take the most recent fire year
  fireRas <- terra::rasterize(allFires, rasterToMatch, field = fireField, fun = max)
  v <- terra::values(fireRas, mat = FALSE)
  fireRas[!is.na(v) & v < earliestYear] <- NA

  ## This may potentially result in dots intended for postProcess being lost.
  do.call(postProcess, append(list(x = fireRas), rd$postProcessArgs))
}

## The fire polygons of prepInputsFireYear(), read, cropped to rasterToMatch, valid, and at or before latestYear
## (not yet rasterized). Also used by prepInputsDisturbanceYear(), which needs each year's polygons.
## Returns list(fires = SpatVector, fun, postProcessArgs).
.readFirePolys <- function(..., rasterToMatch, fireField = "YEAR", latestYear = Inf, urlPre1972 = NULL) {
  dots <- list(...)
  fun <- if (is.null(dots$fun)) "terra::vect" else dots$fun
  dots$fun <- NULL # need to do this or else it will pass double to the prepInputs

  ## invalid NFDB polygons will cause Rstudio to crash during postProcess as of 8/21/2024
  ## removing invalid polygons is far faster than fixing the 0.1% of data
  ## projectTo must be rasterToMatch due to terra rasterize, but don't project yet because of NFDB
  postProcessArgs <- dots[names(dots) %in% c("to", "projectTo", "studyArea", "maskTo")]
  if (length(postProcessArgs) == 0) {
    postProcessArgs$cropTo <- rasterToMatch
    postProcessArgs$projectTo <- rasterToMatch
    postProcessArgs$maskTo <- rasterToMatch
  }
  postProcessArgs$projectTo <- rasterToMatch
  ## crop to the grid, not to a polygon's bounding box (studyArea/to/maskTo then only mask):
  ## callers such as replaceAgeInFires() index rasters on rasterToMatch with the result.
  ## The legacy `studyArea` crops to itself even when cropTo is given, so it is passed as maskTo.
  if (!is.null(postProcessArgs$studyArea)) {
    if (is.null(postProcessArgs$maskTo)) postProcessArgs$maskTo <- postProcessArgs$studyArea
    postProcessArgs$studyArea <- NULL
  }
  postProcessArgs$cropTo <- rasterToMatch

  preProcessArgs <- dots[!names(dots) %in% c(names(postProcessArgs), "studyArea")]
  ## you can crop without worrying about geometry
  preProcessArgs$cropTo <- rasterToMatch

  ## Load polygons
  files <- do.call(preProcess, append(list(fun = fun), preProcessArgs))
  files2 <- files$checkSums[result %in% "OK"]$actualFile
  shpFiles <- grep(files2, pattern = ".shp$", value = TRUE)

  preProcessArgs2 <- preProcessArgs
  preProcessArgs2$url <- NULL

  ## There are at least 2 .shp files now (as of Dec 2, 2025). Each layer also reports whether it holds
  ## any fire before 1972, checked on the whole layer, before it is cropped to the study area.
  readFires <- function(shps) {
    Map(shp = shps, function(shp) {
      preProcessArgs2$targetFile = file.path(preProcessArgs2$destinationPath, shp)
      shp1 <- terra::vect(preProcessArgs2$targetFile)
      preProcessArgs2$targetFile <- NULL
      years <- suppressWarnings(as.numeric(shp1[[fireField]][[1]]))
      list(
        fires = do.call(postProcess, append(list(x = shp1), preProcessArgs2)),
        pre1972 = any(years > 0 & years < 1972, na.rm = TRUE)
      )
    })
  }
  lots <- readFires(shpFiles)

  ## Since the 2025 NFDB release the fires before 1972 are in a separate archive beside
  ## NFDB_poly.zip; without it a raster from the current version silently starts in 1972. A local
  ## copy of an older release kept under the same URL already holds them, so the archive is read
  ## only when none of the records read so far are from before 1972.
  if (length(urlPre1972)) {
    if (any(vapply(lots, `[[`, logical(1), "pre1972"))) {
      message("The fire records already include fires before 1972; not reading ", urlPre1972)
    } else {
      message("Also reading the fires before 1972 from ", urlPre1972)
      preProcessArgsPre <- preProcessArgs
      preProcessArgsPre[c("targetFile", "archive", "alsoExtract")] <- NULL
      preProcessArgsPre$url <- urlPre1972
      filesPre <- do.call(preProcess, append(list(fun = fun), preProcessArgsPre))
      filesPre2 <- filesPre$checkSums[result %in% "OK"]$actualFile
      lots <- c(lots, readFires(setdiff(grep(filesPre2, pattern = ".shp$", value = TRUE), shpFiles)))
    }
  }
  lots <- lapply(lots, `[[`, "fires")

  allFires <- lots[[1]]

  if (length(lots) > 1) {
    for (i in 2:length(lots)) {
      allFires <- rbind(allFires, lots[[i]])
    }
  }

  # allFires <- do.call(prepInputs, append(list(fun = fun), preProcessArgs))

  ## the reason this isn't combined into one function is due to geometry issues in NFDB
  allFires <- allFires[terra::is.valid(allFires), ] ## drop invalid geometries

  ## a year stored as text ("1995") is read as the year; as.factor() gave factor codes 1..k
  yr <- as.data.frame(allFires)[[fireField]]
  if (!is.numeric(yr)) {
    warning("Chosen fireField will be coerced to numeric")
    allFires[[fireField]] <- suppressWarnings(as.numeric(as.character(yr)))
  }

  ## rasterize(fun = max) keeps only the latest fire per pixel, which would hide an earlier fire
  ## from a caller whose data year is before it: drop the later fires first.
  if (is.finite(latestYear)) {
    allFires <- allFires[as.data.frame(allFires)[[fireField]] <= latestYear, ]
  }

  list(fires = allFires, fun = fun, postProcessArgs = postProcessArgs)
}

## The CWFIS archive of fires before 1972 that sits beside `url`, when `url` is the current-version
## NFDB_poly.zip and `earliestYear` asks for those years; NULL otherwise.
.nfdbPre1972URL <- function(url, earliestYear) {
  if (length(url) != 1L || is.na(url) || !isTRUE(earliestYear < 1972)) {
    return(NULL)
  }
  if (!grepl("fire_poly/current_version/NFDB_poly\\.zip$", url)) {
    return(NULL)
  }
  sub("NFDB_poly\\.zip$", "NFDB_poly_pre1972.zip", url)
}

#' Replace stand age with time since last fire
#'
#' @param standAgeMap a raster layer stand age map
#' @param firePerimeters a `SpatRaster` of fire years on the grid of `standAgeMap`,
#'   e.g., from [prepInputsFireYear()]
#' @template startTime
#'
#' @return a raster layer stand age map corrected for fires, with an attribute vector of pixel IDs
#'  for which ages were corrected. If no corrections were applied the attribute vector is `integer(0)`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' ## a small area of boreal forest in northern Alberta
#' ras2match <- terra::rast(terra::ext(-116.2, -116, 58.5, 58.6), res = 0.0025,
#'                          crs = "EPSG:4326", vals = 1)
#' tempDir <- file.path(tempdir(), "ex_replaceAgeInFires")
#'
#' standAge <- prepInputsStandAgeMap(
#'   destinationPath = tempDir,
#'   rasterToMatch = ras2match,
#'   fireURL = NA
#' ) ## or NULL
#' attr(standAge, "imputedPixID")
#'
#' firePerimeters <- reproducible::Cache(prepInputsFireYear,
#'   url = paste0(
#'     "https://cwfis.cfs.nrcan.gc.ca/downloads",
#'     "/nfdb/fire_poly/current_version/NFDB_poly.zip"
#'   ),
#'   destinationPath = tempDir,
#'   rasterToMatch = ras2match
#' )
#' standAge <- replaceAgeInFires(standAge, firePerimeters)
#' attr(standAge, "imputedPixID")
#' }
replaceAgeInFires <- function(standAgeMap, firePerimeters, startTime) {
  if (missing(startTime)) {
    startTime <- 0
  }
  ## a startTime before 1950 is taken to be a simulation time (e.g. 0), not a year
  if (startTime < 1950) {
    message("'startTime' is missing or earlier than 1950, ")
    message("  --> The most recent fire year will be used.")
    startTime <- max(firePerimeters[], na.rm = TRUE)
  }

  toChange <- !is.na(as.vector(firePerimeters[])) &
    as.vector(firePerimeters[]) <= asInteger(startTime)
  standAgeMap[] <- asInteger(as.vector(standAgeMap[]))
  standAgeMap[toChange] <- asInteger(startTime) - asInteger(firePerimeters[][toChange])
  imputedPixID <- which(toChange)

  attr(standAgeMap, "imputedPixID") <- imputedPixID
  return(standAgeMap)
}

## Round to the nearest integer, halves up.
asInteger <- function(x) {
  as.integer(floor(x + 0.5))
}
