## Stand-age and species validation for every ELF, and the table of winning choices (strategies.csv) that the
## "regionalBest" and "nationalBest" strategies read. One ELF per worker; each ELF's steps are skipped when
## their outputs are up to date, so the script can be run again after a stop, or after validationStale()
## names ELFs to redo.
##
## Usage: Rscript global_standInputsValidation.R. To change a setting, define its dot first, e.g.
##   .elfs <- c("14.1", "14.3"); .steps <- "lidarHoldout"; source("global_standInputsValidation.R")
## (expt_standInputsValidation.R does this for each run). Folders come from setupProject()'s `paths`:
## results in outputPath (one folder per ELF), ELF templates in inputPath, and one cache, cachePath
## (reproducible.cachePath). packagePath is the libraries this R session was started with, so setupProject()
## leaves them as they are: a run's own library of forestInputs stays first.
## Local zones come from PredictiveEcology/localEcozones at commit 0e6afb3 (R/localEcozones.R, downloaded once),
## called as elf/zones.R called it; provinces from the same GADM file it uses.
## CASFRI results are private: they go under ~/mntFast/data/casfri/standInputsValidation/<ELF>/ only.
suppressMessages({library(forestInputs); library(data.table); library(terra)})
proj <- SpaDES.project::setupProject(
  defaultDots = list(
    .elfs = character(),                                # ELFs to run; none: every ELF with a template
    .steps = eval(formals(validateStandInputs)$steps), # steps of validateStandInputs() to run
    .workers = 4L,                                      # ELFs run at once
    .lidarShared = "~/mntFast/data/lidarbc/lidarbc_tiles", # BC lidar tiles, downloaded once for all ELFs
    .lidarCores = 1L                                    # lidar map sheets at once, within each ELF
  ),
  .elfs = .elfs, .steps = .steps, .workers = .workers, .lidarShared = .lidarShared, .lidarCores = .lidarCores,
  paths = list(projectPath = "~/mntFast/outputs/standInputsValidation",
               outputPath = "~/mntFast/outputs/standInputsValidation",
               inputPath = "~/mntFast/inputs",              # <ELF>/biomass_<ELF>_1985_SCANFI.tif
               cachePath = "~/mntFast/outputs/standInputsValidation/cache",
               packagePath = .libPaths()),
  packages = NULL, updateRprofile = FALSE, setLinuxBinaryRepo = FALSE
)
## the data, by kind (not setupProject() paths)
paths <- lapply(list(
  inputs = proj$paths$inputPath,
  national = "~/mntFast/inputs/4.3",                 # NFDB, NBAC, SCANFI v2 ages (downloaded there if missing)
  ntems = "~/mntFast/data/ntems",
  vri = "~/mntFast/data/vri/VEG_COMP_LYR_R1_POLY_2025.gdb.zip",
  plots = "~/mntFast/data/bcGroundPlots",
  casfri = "~/mntFast/data/casfri/CASFRI-flat-latest-inv-internal-1.2.0/CASFRI-internal-flat-1.2.0.gpkg",
  private = "~/mntFast/data/casfri/standInputsValidation",
  zonesData = "~/mntFast/data/localEcozones",
  out = proj$paths$outputPath
), path.expand)
template <- function(E) file.path(paths$inputs, E, sprintf("biomass_%s_1985_SCANFI.tif", E))
elfs <- proj$.elfs
if (!length(elfs)) {
  elfs <- list.dirs(paths$inputs, full.names = FALSE, recursive = FALSE)
  elfs <- elfs[file.exists(template(elfs))]
}
cat(length(elfs), "ELFs:", elfs, "\n")

## localEcozones at 0e6afb3, unchanged
le <- file.path(paths$out, "localEcozones_0e6afb3.R")
if (!file.exists(le))
  utils::download.file("https://raw.githubusercontent.com/PredictiveEcology/localEcozones/0e6afb3/R/localEcozones.R",
                       le, quiet = TRUE)

zonesFor <- function(E, d) {
  zf <- file.path(d, "localZones.tif"); pf <- file.path(d, "provinces.tif")
  tmpl <- rast(template(E))
  if (!file.exists(zf)) {
    env <- new.env(); sys.source(le, env)
    v <- env$localEcozones(tmpl, destinationPath = paths$zonesData, bcLevel = "ZONE")
    writeRaster(rasterize(vect(v), tmpl, field = "ecoregion"), zf, overwrite = TRUE)
  }
  if (!file.exists(pf)) {
    pv <- project(geodata::gadm("CAN", level = 1, path = paths$zonesData), crs(tmpl))
    writeRaster(rasterize(pv, tmpl, field = "NAME_1"), pf, overwrite = TRUE)
  }
  list(zones = zf, provinces = pf)
}

runOne <- function(E) {
  d <- file.path(paths$out, E)
  dir.create(d, showWarnings = FALSE)
  log <- file(file.path(d, "validation.log"), open = "at")
  sink(log, type = "message"); sink(log, type = "output")
  on.exit({ sink(type = "message"); sink(type = "output"); close(log) })
  t0 <- Sys.time()
  message("---- ", E, " started ", format(t0))
  res <- tryCatch({
    z <- zonesFor(E, d)
    validateStandInputs(E, template(E), z$zones, d, destinationPath = paths$national,
                        provinces = z$provinces, ntemsPath = paths$ntems, vriSource = paths$vri,
                        plotsPath = paths$plots, casfriFile = paths$casfri, privatePath = paths$private,
                        lidarPath = file.path(paths$inputs, E, "lidarbc"),
                        lidarShared = path.expand(proj$.lidarShared), lidarCores = proj$.lidarCores,
                        steps = proj$.steps)
  }, error = function(e) { message("ERROR ", E, ": ", conditionMessage(e)); NULL })
  message("---- ", E, " finished in ", format(round(Sys.time() - t0, 1)))
  if (is.null(res)) E else NULL
}

failed <- unlist(parallel::mclapply(elfs, runOne, mc.cores = proj$.workers, mc.preschedule = FALSE))
if (length(failed)) cat("failed (see <ELF>/validation.log):", failed, "\n")

done <- file.path(paths$out, list.dirs(paths$out, full.names = FALSE, recursive = FALSE))
done <- done[file.exists(file.path(done, "results.rds"))]
st <- strategyTable(done)
fwrite(st, file.path(paths$out, "strategies.csv"))
cat("strategies.csv:", nrow(st), "rows from", length(done), "ELFs\n")
