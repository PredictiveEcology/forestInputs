## Stand-age and species validation of one ELF (.task = "elf"), or the table of winning choices (strategies.csv)
## that the "regionalBest" and "nationalBest" strategies read, from every ELF done so far (.task = "table").
## Each ELF's steps are skipped when their outputs are up to date, so a job can be run again after a stop, or
## after validationStale() names ELFs to redo.
##
## Jobs come from expt_standInputsValidation.R (SpaDES.project::experimentTmux()), which sets each job's dots and
## sources this file. Alone: .ELF <- "14.3"; source("global_standInputsValidation.R").
## Folders come from setupProject()'s `paths`: results in outputPath (one folder per ELF), ELF templates in
## inputPath, and the project's one cache, cachePath (reproducible.cachePath).
## Local zones come from PredictiveEcology/localEcozones at commit 0e6afb3 (R/localEcozones.R, downloaded once),
## called as elf/zones.R called it; provinces from the same GADM file it uses.
## CASFRI results are private: they go under ~/mntFast/data/casfri/standInputsValidation/<ELF>/ only.
if (!exists("getOrUpdatePkg"))
  source("https://raw.githubusercontent.com/PredictiveEcology/pemisc/refs/heads/development/R/getOrUpdatePkg.R")
getOrUpdatePkg(c("Require", "SpaDES.project"), c("2.1.1", "1.2.0.9034")) # only install/update if required

proj <- SpaDES.project::setupProject(
  defaultDots = list(
    .task = "elf",                                      # "elf": validate .ELF; "table": rebuild strategies.csv
    .ELF = NA_character_,                               # the ELF of an "elf" job
    .steps = NA_character_,                             # steps of validateStandInputs(), comma-separated; NA: all
    .lidarShared = "~/mntFast/data/lidarbc/lidarbc_tiles", # BC lidar tiles, downloaded once for all ELFs
    .lidarCores = 1L                                    # lidar map sheets at once (R processes), in the job
  ),
  .task = .task, .ELF = .ELF, .steps = .steps, .lidarShared = .lidarShared, .lidarCores = .lidarCores,
  paths = list(projectPath = "~/mntFast/outputs/standInputsValidation",
               outputPath = "~/mntFast/outputs/standInputsValidation",
               inputPath = "~/mntFast/inputs",              # <ELF>/biomass_<ELF>_1985_SCANFI.tif
               cachePath = "~/mntFast/outputs/standInputsValidation/cache"),
  ## before `packages`: the expt's preRunSetupProject(upTo = "require") evaluates the arguments only up to
  ## `require`, and a .Rprofile written in projectPath pins every R process started there (the lidar
  ## workers included) to the project library, without the run's dev library
  updateRprofile = FALSE,
  ## minimum versions only: raised when the code needs a newer one (expt_standInputsValidation.R installs them,
  ## preRunSetupProject())
  packages = c("PredictiveEcology/forestInputs@validation (>= 0.0.1.9014)", # 9014: CASFRI vintage; lidar tiles without metrics
               "PredictiveEcology/reproducible@development (>= 3.2.1.9092)",
               "httr2", # reproducible downloads with retries through it; without it, one try (lidar tiles failed)
               "PredictiveEcology/LandR@development", # the inventory step's species crosswalk (sppEquivalencies_CA)
               "JWTurn/hsaCEtool", "nanoparquet", "geodata", "data.table", "terra"),
  require = c("forestInputs", "data.table", "terra")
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

if (identical(proj$.task, "table")) {
  done <- file.path(paths$out, list.dirs(paths$out, full.names = FALSE, recursive = FALSE))
  done <- done[file.exists(file.path(done, "results.rds"))]
  st <- strategyTable(done)
  fwrite(st, file.path(paths$out, "strategies.csv"))
  message("strategies.csv: ", nrow(st), " rows from ", length(done), " ELFs")
} else {
  E <- proj$.ELF
  if (is.na(E) || !file.exists(template(E))) stop("no template for ELF ", E, ": ", template(E))

  ## localEcozones at 0e6afb3, unchanged
  le <- file.path(paths$out, "localEcozones_0e6afb3.R")
  if (!file.exists(le))
    utils::download.file("https://raw.githubusercontent.com/PredictiveEcology/localEcozones/0e6afb3/R/localEcozones.R",
                         le, quiet = TRUE)
  d <- file.path(paths$out, E)
  dir.create(d, showWarnings = FALSE)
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

  log <- file(file.path(d, "validation.log"), open = "at")
  sink(log, type = "message"); sink(log, type = "output")
  t0 <- Sys.time()
  message("---- ", E, " started ", format(t0))
  steps <- if (all(is.na(proj$.steps))) eval(formals(validateStandInputs)$steps) else
    trimws(unlist(strsplit(proj$.steps, ",")))
  res <- tryCatch(
    validateStandInputs(E, template(E), zf, d, destinationPath = paths$national,
                        provinces = pf, ntemsPath = paths$ntems, vriSource = paths$vri,
                        plotsPath = paths$plots, casfriFile = paths$casfri, privatePath = paths$private,
                        lidarPath = file.path(paths$inputs, E, "lidarbc"),
                        lidarShared = path.expand(proj$.lidarShared), lidarCores = proj$.lidarCores,
                        steps = steps),
    error = function(e) e)
  message("---- ", E, " finished in ", format(round(Sys.time() - t0, 1)))
  sink(type = "message"); sink(type = "output"); close(log)
  ## the job fails (the queue marks it ERROR) if the ELF did; the details are in <ELF>/validation.log
  if (inherits(res, "error")) stop(E, ": ", conditionMessage(res), " (see ", file.path(d, "validation.log"), ")")
}
