#' Test stand-age and species inputs against independent data, for one ELF
#'
#' Stand age and species can come from national maps (SCANFI, with disturbance records resetting age)
#' or regional data (BC VRI). Which is better differs by region, so it is tested region by region and
#' the winners go in a table that two named strategies read: `"nationalBest"` (one rule per province
#' or territory and ecozone, national data only) and `"regionalBest"` (one rule per province and local
#' zone: BC BEC zone, Alberta natural subregion, else ecodistrict; may use regional data such as BC
#' VRI). `validateStandInputs()` runs the tests for one ELF (ecological study area); [strategyTable()]
#' combines ELFs into that table.
#'
#' Each step writes its results under `outputPath` and is skipped on a later call when its outputs exist
#' and its inputs (the files of earlier steps, the arguments, the input URLs) have not changed, so a run
#' that stops can be started again. `redo = TRUE` reruns the steps asked for. A step that has nothing to
#' test (no ground plots, no VRI, no CASFRI) writes nothing or a row with `visits = 0` and the run goes on.
#' The steps:
#'
#' * `records`: [validationRecords()]
#' * `events`: [validationEvents()]
#' * `holdout`: [validationHoldout()]
#' * `plots`: [validationPlots()] (BC only: the plots are BC's)
#' * `inventory`: [validationInventory()] (CASFRI; private)
#' * `inventoryHoldout`: [validationCasfriGrid()] then [validationHoldout()] with CASFRI as base age `C`
#'   (CASFRI where it has a stand origin, SCANFI in its holes; private)
#' * `lidarHoldout`: [prepInputsLidarBC()] then [validationHoldout()] with BC's lidar canopy height
#'   (`lidarbc_height.tif`) in place of NTEMS height, for the year most of the lidar was flown; tables in
#'   `outputPath/lidarbc/`; and NTEMS height scored on the same pixels (`lidarbc/ntemsSamePixels/`), so the
#'   two compare like with like. Only where `lidarPath` is given and lidar tiles overlap the ELF.
#'
#' The disturbance rules: `final` (the rule of [prepInputsDisturbanceYear()]), and rules that each change
#' which fire records count in one period (1950-1971, 1972-1984, 1985 on), keeping the default in the
#' others: each record alone, none, and their combinations (see [validationHoldout()]). Base ages: `S` SCANFI, `V` VRI, `VR` VRI where its
#' photo is 2010 or later, else SCANFI; `C` CASFRI (private step).
#'
#' @param elf the ELF's name, e.g. `"14.3"`.
#' @param templateRaster the ELF's 240 m SCANFI biomass map of 1985 (a `SpatRaster` or file): its grid
#'   is the pixel grid, and pixels with biomass above 0 are the forest tested.
#' @param zones local zones on the template grid: a categorical `SpatRaster` (or file) with labels such
#'   as `"BC_ESSF"`, `"AB_Central Mixedwood"` or `"ED123"`, as PredictiveEcology/localEcozones makes.
#' @param outputPath the folder for this ELF's results; its last folder name is used as the ELF's name
#'   in the tables.
#' @param destinationPath where national inputs are found or downloaded (NFDB, NBAC, SCANFI ages).
#' @param steps which steps to run.
#' @param provinces provinces on the template grid (categorical `SpatRaster` or file, e.g. GADM names),
#'   the units of the national scheme; `NULL`: the whole ELF is one unit.
#' @param ecozone the ELF's ecozone (default: the part of `elf` before the first dot).
#' @param ntemsPath where the national NTEMS rasters are found or downloaded.
#' @param vriSource BC VRI (the R1 GeoDatabase zip, or its URL), used where `zones` has BC zones;
#'   `NULL` for none.
#' @param plotsPath folder of BC's ground plot compilations (`psp/`, `non_psp/`), downloaded if missing;
#'   `NULL` to skip the plot step.
#' @param casfriFile the private CASFRI flat GeoPackage; `NULL` to skip the inventory step.
#' @param privatePath where CASFRI results go (never under `outputPath`).
#' @param lidarPath this ELF's folder for BC's lidar tile index, tiles and their gridded pieces (cached in
#'   `reproducible.cachePath`); `NULL` to skip the lidar step.
#' @param lidarShared a folder shared by ELFs, where each lidar tile is downloaded once and hard-linked
#'   into each ELF's `lidarPath` (see [prepInputsLidarBC()]); `NULL` for none.
#' @param lidarCores lidar map sheets processed at once (see [prepInputsLidarBC()]).
#' @param redo rerun the steps even when their outputs are up to date.
#' @param canladYears the CanLaD years cropped.
#' @param nfdbURL,nbacURL the NFDB and NBAC polygon archives.
#' @param earliestYear,latestYear the first and last years of the records; ages are for `latestYear`.
#' @param scanfiAge2020 SCANFI v2 median age 2020 (national file or `SpatRaster`): the base age where no
#'   event reset the stand.
#' @param scanfiAgePath folder of the national SCANFI v2 age maps (downloaded there if missing).
#' @param fs the share thresholds tried for the raster records.
#' @param nBoot bootstrap resamples.
#' @param layer the CASFRI layer.
#'
#' @return `validateStandInputs()`: a list (also saved as `results.rds` in `outputPath`) of the ELF, its
#'   ecozone and the result tables, for [strategyTable()]. Private CASFRI results are not in it.
#' @export
validateStandInputs <- function(elf, templateRaster, zones, outputPath, destinationPath,
                                steps = c("records", "events", "holdout", "plots", "inventory", "inventoryHoldout",
                                          "lidarHoldout"),
                                provinces = NULL, ecozone = sub("\\..*$", "", elf), ntemsPath = destinationPath,
                                vriSource = NULL, plotsPath = NULL, casfriFile = NULL, privatePath = NULL,
                                lidarPath = NULL, lidarShared = NULL, lidarCores = 1L,
                                redo = FALSE) {
  steps <- match.arg(steps, several.ok = TRUE)
  if (!identical(basename(outputPath), elf)) stop("outputPath must end in the ELF's name (", elf, ")")
  .mkdir(outputPath)
  tmpl <- .asRast(templateRaster)
  zr <- .asRast(zones)
  bc <- any(startsWith(as.character(.labelsAt(zr, tmpl, .forest(tmpl))), "BC_"), na.rm = TRUE)
  vri <- if (bc) vriSource
  if (!is.null(casfriFile) && !is.null(privatePath) &&
      startsWith(normalizePath(privatePath, mustWork = FALSE), normalizePath(outputPath, mustWork = FALSE)))
    stop("privatePath must not be inside outputPath: CASFRI results stay private")
  info <- function(f) { f <- f[file.exists(f)]; if (length(f)) unname(as.list(file.info(f)[, c("size", "mtime")])) }
  run <- function(step, sig, fun, doneDir = outputPath) {
    if (!step %in% steps) return(invisible())
    doneF <- file.path(doneDir, paste0(".done_", step, ".rds"))
    sig <- reproducible::.robustDigest(sig)
    if (!isTRUE(redo) && .stepUpToDate(doneF, sig)) {
      message(elf, ": ", step, " up to date")
      return(invisible(readRDS(doneF)$files))
    }
    message(elf, ": ", step, " ...")
    files <- fun()
    saveRDS(list(sig = sig, files = files), doneF)
    invisible(files)
  }
  tmplSig <- if (is.character(templateRaster)) info(templateRaster) else reproducible::.robustDigest(tmpl)
  recFiles <- function() { f <- list.files(outputPath, "^(canlad_\\d+|precanlad_\\w+|ntems_\\w+)\\.tif$|^vri_.*", full.names = TRUE); info(f) }
  run("records", list(tmplSig, inputsTable(c("canlad", "precanlad_year", "precanlad_type", "ntems_fire",
                                             "ntems_harvest", "ntems_height", "vri_r1")), vri),
      function() validationRecords(tmpl, outputPath, ntemsPath, vriSource = vri))
  run("events", list(tmplSig, recFiles(), .input("nfdb"), .input("nbac")),
      function() validationEvents(tmpl, outputPath, destinationPath))
  scanfi2020 <- .localInput("scanfi_age_v2", destinationPath, 2020L)
  run("holdout", list(tmplSig, info(file.path(outputPath, "events.rds")), recFiles(),
                      reproducible::.robustDigest(zr), if (!is.null(provinces)) reproducible::.robustDigest(.asRast(provinces)),
                      info(scanfi2020), .validationRules),
      function() validationHoldout(tmpl, outputPath, zr, provinces, scanfi2020))
  if (!is.null(plotsPath))
    run("plots", list(tmplSig, info(file.path(outputPath, "events.rds")), recFiles(), reproducible::.robustDigest(zr),
                      info(list.files(plotsPath, "\\.csv$", recursive = TRUE, full.names = TRUE))),
        function() validationPlots(tmpl, outputPath, zr, plotsPath, destinationPath))
  if (!is.null(casfriFile) && !is.null(privatePath))
    run("inventory", list(info(file.path(outputPath, c("plotAges_visits.csv", "events.rds"))), info(casfriFile),
                          .casfriBases),
        function() validationInventory(outputPath, casfriFile, privatePath, plotsPath))
  if (!is.null(casfriFile) && !is.null(privatePath)) {
    pd <- file.path(privatePath, elf)
    .mkdir(pd)
    run("inventoryHoldout", list(tmplSig, info(file.path(outputPath, c("events.rds", "ntems_height.tif"))),
                                 reproducible::.robustDigest(zr), info(scanfi2020), info(casfriFile), .validationRules,
                                 .casfriBases),
        function() {
          g <- validationCasfriGrid(tmpl, outputPath, casfriFile, privatePath)
          if (is.null(g)) return(NULL)
          cg <- terra::rast(g)
          f <- validationHoldout(tmpl, outputPath, zr, provinces, scanfi2020,
                                 bases = .casfriBaseAges(cg), writePath = pd)
          c(g, f, .casfriPhotoCoverage(cg, tmpl, file.path(pd, "casfri_photoYears.csv"), elf))
        }, doneDir = pd)
  }
  ## the tables the lidar step makes: part of its signature, so a step that should make more reruns once
  lidarOut <- c("lidarbc", "lidarbc/ntemsSamePixels")
  if (!is.null(lidarPath))
    run("lidarHoldout", list(tmplSig, info(file.path(outputPath, c("events.rds", "ntems_height.tif"))), recFiles(),
                             reproducible::.robustDigest(zr), info(scanfi2020), .input("lidarbc_forest_index"), lidarOut,
                             .validationRules),
        function() {
          g <- file.path(outputPath, "lidarbc_height.tif")
          h <- prepInputsLidarBC(file.path(outputPath, "ntems_height.tif"), lidarPath,
                                 destinationPathShared = lidarShared, cores = lidarCores, writeTo = g,
                                 maskTo = tmpl)
          if (is.null(h)) return(NULL)
          yrs <- terra::freq(h[["year"]])
          Y <- as.integer(yrs$value[which.max(yrs$count)])
          message(elf, ": lidar flown ", paste(yrs$value, collapse = ", "), "; ages for ", Y)
          f <- validationHoldout(tmpl, outputPath, zr, provinces, scanfi2020, latestYear = Y,
                                 heightFile = g, writePath = file.path(outputPath, lidarOut[1]))
          if (is.null(f)) return(NULL)
          ## NTEMS height on the same pixels, so the two heights judge the base ages on the same ground
          nt <- terra::mask(terra::rast(file.path(outputPath, "ntems_height.tif")), h[["height"]],
                            filename = file.path(outputPath, "lidarbc", "ntems_on_lidar.tif"), overwrite = TRUE,
                            wopt = list(gdal = "COMPRESS=DEFLATE"))
          f <- c(f, terra::sources(nt), validationHoldout(tmpl, outputPath, zr, provinces, scanfi2020,
                                                          heightFile = terra::sources(nt),
                                                          writePath = file.path(outputPath, lidarOut[2])))
          .writeInputsUsed(file.path(outputPath, "lidarbc"), "lidarHoldout", "lidarbc_forest_index",
                           local = list(lidarbc_forest_index = lidarPath))
          c(g, f, file.path(outputPath, "lidarbc", "inputs_lidarHoldout.csv"))
        })
  res <- .collectResults(outputPath, elf, ecozone)
  saveRDS(res, file.path(outputPath, "results.rds"))
  res
}

## Is a step's done-file current? A step that wrote nothing (plots outside BC) records files = NULL.
.stepUpToDate <- function(doneF, sig) {
  if (!file.exists(doneF)) return(FALSE)
  d <- readRDS(doneF)
  identical(d$sig, sig) && all(file.exists(as.character(d$files)))
}

## The public result tables of one ELF's folder (missing ones NULL)
.collectResults <- function(outputPath, elf, ecozone) {
  rd <- function(f) { f <- file.path(outputPath, f); if (file.exists(f) && file.size(f) > 0) data.table::fread(f) }
  inp <- list.files(outputPath, "^inputs_\\w+\\.csv$", full.names = TRUE)
  list(ELF = elf, ecozone = as.character(ecozone),
       holdoutScores = rd("holdout_scores.csv"), holdoutZones = rd("holdout_zones.csv"),
       holdoutProvinces = rd("holdout_provinces.csv"), plotAges = rd("plotAges_scores.csv"),
       species = rd("plotSpecies_summary.csv"), speciesByZone = rd("plotSpecies_byZone.csv"),
       inputs = if (length(inp)) data.table::rbindlist(lapply(inp, data.table::fread, colClasses = "character"), fill = TRUE))
}

## ---- helpers ----------------------------------------------------------------------------------------------

.asRast <- function(x) if (inherits(x, "SpatRaster")) x else terra::rast(x)
.mkdir <- function(d) dir.create(d, recursive = TRUE, showWarnings = FALSE)
.yr <- function(x) as.integer(format(as.Date(x), "%Y"))

## forest pixels of the template: biomass above 0
.forest <- function(tmpl) { v <- terra::values(tmpl, mat = FALSE); which(!is.na(v) & v > 0) }

.need <- function(pkg, why, github = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("The package ", pkg, " is needed ", why, ". Install it with ",
         if (is.null(github)) paste0("install.packages(\"", pkg, "\")") else paste0("remotes::install_github(\"", github, "\")"),
         call. = FALSE)
}

## labels of a categorical raster at the forest pixels fo of tmpl
.labelsAt <- function(r, tmpl, fo) {
  r <- .asRast(r)
  if (!terra::compareGeom(r, tmpl, stopOnError = FALSE)) r <- terra::resample(r, tmpl, method = "near")
  v <- terra::values(r, mat = FALSE)[fo]
  lv <- terra::levels(r)[[1]]
  if (is.data.frame(lv) && nrow(lv)) as.character(lv[[2]][match(v, lv[[1]])]) else as.character(v)
}

## GDAL settings for reading rasters over the network; returns the previous values for .gdalRestore(). They
## are global to the R session, and GDAL_DISABLE_READDIR_ON_OPEN also stops local rasters' .aux.xml (their
## categories) being read, so callers restore them when done.
.gdalNet <- function() {
  set <- c(GDAL_HTTP_MAX_RETRY = "5", GDAL_HTTP_MULTIRANGE = "YES", CPL_VSIL_CURL_CHUNK_SIZE = "4194304",
           GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR")
  old <- stats::setNames(vapply(names(set), function(k) {
    v <- terra::getGDALconfig(k); if (length(v) && nzchar(v)) v else "" }, ""), names(set))
  for (k in names(set)) terra::setGDALconfig(k, set[[k]])
  invisible(old)
}
.gdalRestore <- function(old) for (k in names(old)) terra::setGDALconfig(k, old[[k]])

## The URL to read on try k. NRCan's server sometimes returns an incomplete header (an empty CRS or origin);
## GDAL caches it per URL, so a plain retry reads the same bad header again (CanLaD 1986, 1996 and 2002 failed
## all four tries with "extents do not overlap" in the first all-ELF run). A query string the server ignores
## makes each retry a new URL to GDAL.
.retryURL <- function(url, k) if (k > 1L) paste0(url, if (grepl("?", url, fixed = TRUE)) "&" else "?", "try=", k) else url

## The template's window of a remote raster, on the remote raster's own grid (as gdal_translate -projwin),
## written to out. A failed read leaves no file; four tries, each from a fresh header (.retryURL()).
.cropRemote <- function(url, tmpl, out, tries = 4L) {
  if (file.exists(out)) return(out)
  old <- .gdalNet()
  on.exit(.gdalRestore(old), add = TRUE)
  part <- paste0(out, ".part.tif")
  for (k in seq_len(tries)) {
    ok <- tryCatch({
      r <- terra::rast(paste0("/vsicurl/", .retryURL(url, k)))
      e <- terra::ext(tmpl)
      ## a source whose CRS text differs (CanLaD 1991's does) but cannot be projected to is taken to be on the
      ## template's CRS, as gdal_translate -projwin does
      if (!terra::same.crs(r, tmpl))
        e <- tryCatch(terra::project(e, terra::crs(tmpl), terra::crs(r)), error = function(err) e)
      terra::crop(r, e, snap = "near", filename = part, overwrite = TRUE, datatype = terra::datatype(r)[1],
                  gdal = "COMPRESS=DEFLATE")
      file.rename(part, out)
    }, error = function(e) { message("reading ", url, " failed: ", conditionMessage(e)); FALSE })
    unlink(part)
    if (isTRUE(ok)) return(out)
    Sys.sleep(20)
  }
  stop("Could not read ", url, call. = FALSE)
}

## A national input's local file in path (target_file of its inputsTable() row), downloaded there first when
## missing (the public mirror when there is one).
.localInput <- function(name, path, year = NULL) {
  tf <- .input(name, "target_file", year)
  f <- file.path(path, tf)
  if (!file.exists(f)) {
    mirror <- .input(name, "mirror", year)
    url <- if (!is.na(mirror)) mirror else .input(name, "url", year)
    arch <- .input(name, "archive", year)
    reproducible::preProcess(url = url, targetFile = tf, archive = if (!is.na(arch)) arch,
                             destinationPath = path)
  }
  f
}

## Is what is published at url now? Status, Last-Modified and size from a one-byte GET (some servers refuse
## HEAD). A redirect to a "not found" page counts as 404.
.remoteVersion <- function(url) {
  none <- list(status = NA_integer_, lastModified = NA_character_, size = NA_character_)
  if (is.na(url) || grepl("drive\\.google\\.com", url)) return(none)
  if (requireNamespace("curl", quietly = TRUE)) {
    h <- curl::new_handle(range = "0-0", followlocation = TRUE, timeout = 60)
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (is.null(r)) return(none)
    hd <- curl::parse_headers_list(r$headers)
    st <- if (grepl("notfound", r$url, ignore.case = TRUE)) 404L else as.integer(r$status_code)
    size <- if (!is.null(hd[["content-range"]])) sub(".*/", "", hd[["content-range"]]) else NA_character_
    list(status = st, lastModified = if (is.null(hd[["last-modified"]])) NA_character_ else hd[["last-modified"]], size = size)
  } else {
    h <- tryCatch(curlGetHeaders(url), error = function(e) NULL)
    if (is.null(h)) return(none)
    lm <- grep("^last-modified:", h, ignore.case = TRUE, value = TRUE)
    list(status = attr(h, "status"), lastModified = if (length(lm)) trimws(sub("^[^:]*:", "", lm[length(lm)])) else NA_character_,
         size = NA_character_)
  }
}

## Record the inputs a step used (inputs_<step>.csv): name, year, the URL checked (for a %d pattern the last
## year used; for %s the first species), its Last-Modified at run time, and the local copy's time.
.writeInputsUsed <- function(outputPath, step, names, years = list(), local = list(), urls = list()) {
  rows <- data.table::rbindlist(lapply(names, function(nm) {
    tab <- inputsTable(nm)
    if (!is.null(years[[nm]]) && !grepl("%d", tab$url[1])) tab <- tab[tab$year %in% as.character(years[[nm]])]
    data.table::rbindlist(lapply(seq_len(nrow(tab)), function(k) {
      u <- if (!is.null(urls[[nm]])) urls[[nm]] else tab$url[k]
      if (!is.na(tab$mirror[k]) && grepl("drive\\.google\\.com", u)) u <- tab$mirror[k]
      if (grepl("%d", u)) u <- sprintf(u, max(years[[nm]]))
      if (grepl("%s", u)) u <- sprintf(u, "ABIE_LAS")
      if (grepl("/$", u) && !is.na(tab$target_file[k])) u <- paste0(u, tab$target_file[k])
      lf <- NA_character_
      if (!is.null(local[[nm]]) && is.character(local[[nm]])) {
        cand <- c(local[[nm]], file.path(local[[nm]], c(tab$archive[k], basename(u), tab$target_file[k])))
        cand <- cand[!is.na(cand) & file.exists(cand) & !dir.exists(cand)]
        if (length(cand)) lf <- format(file.info(cand[1])$mtime, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      }
      rv <- .remoteVersion(u)
      data.table::data.table(step = step, name = nm, year = tab$year[k], url = u, status = rv$status,
                             remoteModified = rv$lastModified, localModified = lf,
                             checked = format(Sys.time(), "%Y-%m-%d"))
    }))
  }))
  data.table::fwrite(rows, file.path(outputPath, paste0("inputs_", step, ".csv")))
  invisible(rows)
}

.provAbbrev <- stats::setNames(
  c("BC", "AB", "SK", "MB", "ON", "QC", "QC", "NB", "NS", "PE", "NL", "YT", "NT", "NU"),
  c("British Columbia", "Alberta", "Saskatchewan", "Manitoba", "Ontario", "Qu\u00e9bec", "Quebec", "New Brunswick",
    "Nova Scotia", "Prince Edward Island", "Newfoundland and Labrador", "Yukon", "Northwest Territories", "Nunavut"))
.abbrev <- function(p) { a <- .provAbbrev[p]; ifelse(is.na(a), p, a) }

utils::globalVariables(c(
  "A1", "A2", "B", "BA_HA_L", "BA_HA_LS", "BC_ALBERS_X", "BC_ALBERS_Y", "BC_forestry", "BEC", "BEC_ZONE",
  "C", "CASFRI", "CLSTR_ID", "EARLIEST_NONLOGGING_DIST_DATE", "EARLIEST_NONLOGGING_DIST_TYPE", "ELF", "FEATURE_ID", "FID",
  "HARVEST_DATE", "ID", "LandR", "MEAS_YR", "PROJECTED_DATE", "PROJ_AGE_1", "PROJ_AGE_ADJ", "REFERENCE_YEAR", "S", "S1km",
  "SAMPLE_SITE_PURPOSE_TYPE_CODE", "SCANFI", "SCANFI2025_okS", "SITE_IDENTIFIER", "SPECIES", "UTIL", "V", "V1km",
  "VRI2025_okS", "X", "Y", "Yv", "base", "blk", "c_photo", "cas_id", "cClass", "CJ", "CR", "jc", "cl", "cls", "code", "cPhoto", "distT", "distY",
  "distYr", "diff", "ev_final", "fid", "frac", "group", "h", "harv", "harvYr", "hit", "hi", "i", "i.BC_ALBERS_X",
  "i.BC_ALBERS_Y", "i.BEC", "i.SPECIES", "i.X", "i.Y", "i.distT", "i.distY", "i.harv", "i.measAge", "i.origin",
  "i.p", "i.photo", "id.y", "inputs", "j240year", "j30year", "k", "kind", "l30year", "layer", "lo", "m",
  "mapYr", "measAge", "model_species", "n", "name", "oLo", "oUp", "origin", "p", "per", "photo", "pixelSrc",
  "pixels", "plotHit", "plotLeadG", "plotLeadS", "plots", "pos", "posGrp", "predA1", "predA2", "private", "projYr",
  "prov", "province", "quantity", "region", "reset", "rmse", "row", "rule", "s0", "s1", "scheme", "score",
  "scanfiAt", "set", "share", "source", "sp", "src", "step", "strategy", "t", "type", "url", "vriEv", "vriOrigin", "w",
  "wcc", "x.year", "y", "yb", "year", "zone", "choice", "visits", "measure", "SCANFI2025", "VRI2025", "diffMAE",
  "MAE", "default", "test", "metric", "better", "zoneType", "status", "remoteModified", "localModified", "reason",
  "redo", "n0", "w0", "ELFs", ".EACHI", "ecozone", "J30", "VR", "AGE_TOT1", "AGET_TLSO", "ba", "cc",
  "entry", "forestInputs", ".I", "lyr1_origin_lower", "lyr1_origin_upper", "runDate", "stand_photo_year"
))
