## Every run of the stand-input validation, oldest first: the record of what was run, and how to run a campaign.
## A campaign is a queue of jobs for SpaDES.project::experimentTmux(): one job per ELF (.task = "elf", group "elf"),
## then one that rebuilds strategies.csv once every ELF job has ended (.task = "table", group "table"). Each job
## sets its dots and sources global_standInputsValidation.R, the one global script.
##
## Packages: the global script states minimum versions; `.devPackages` here are the ones kept up to date. Each
## launch builds a new dev library from them (<project library>_dev/<id>) before any worker starts, and every
## worker runs on it, so an install never touches a library a running job uses.
##
## Run a campaign, inside tmux (workers are new panes of the current window):
##   .campaign <- "lidarBC_14f"; source("expt_standInputsValidation.R")
## Add a campaign for a new run; do not edit one that has run.
## SpaDES.project and Require, before anything uses them
if (!exists("getOrUpdatePkg"))
  source("https://raw.githubusercontent.com/PredictiveEcology/pemisc/refs/heads/development/R/getOrUpdatePkg.R")
getOrUpdatePkg(c("Require", "SpaDES.project"), c("2.1.1", "1.2.0.9034")) # only install/update if required

.global <- "~/GitHub/worktrees/forestInputs-validation/inst/scripts/global_standInputsValidation.R"
.out <- "~/mntFast/outputs/standInputsValidation" # the global script's outputPath
.devPackages <- c("PredictiveEcology/forestInputs@validation (HEAD)",
                  "PredictiveEcology/reproducible@development (HEAD)") # >= #693: CHECKSUMS.txt lock

## Runs before experimentTmux (2026-12-02 and 03): each installed one forestInputs commit into its own library
## (~/mntFast/outputs/standInputsValidation/libs/<commit>) and ran the global script of that commit.
##   allELFs_20261202   697ec58  every ELF: held-out height test, BC ground plots, CASFRI plots (private)
##   allELFs_20261203   6198c61  every ELF: resume fix; CASFRI as base age C in the held-out test (private)
##   polygonPlots       76710e8  BC plot test with SCANFI over each plot's VRI polygon; the 15 ELFs with VRI
##   lidarBC_14         3fb6559  14.3, 14.1 lidar held-out test; stopped (one shared destinationPath)
##   lidarBC_14b        d0787fc  each ELF its own folder, tiles shared once; 14.3 done (all tiles projected at
##                               once: 15 GB, 49 min); stopped during 14.1
##   lidarBC_14c        c31e62d  one prepInputs() per tile onto the grid; 14.1 failed (tiles outside the grid)
##   lidarBC_14d        7c6375e  14.1, 8 workers: failed after 9,362 of 9,511 tiles (shared CHECKSUMS.txt
##                               rewritten at once by several workers; reproducible#693)
##   lidarBC_14e        7c6375e  14.1's remaining tiles on one worker
.campaigns <- list(
  ## 2026-12-03: the first campaign on experimentTmux: 14.3 and 14.1's lidar held-out test (up to date unless
  ## lidarBC_14e did not finish), then strategies.csv
  ## stopped after 30 min: the queue held .lidarCores as text, which makePSOCKcluster() took for a host name
  lidarBC_14f = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: lidarBC_14f again. 14.3 done (15 min, tile cache filled); 14.1 failed in 116 of 190 map
  ## sheets: a tile's grid template passed to a worker was a file name in a temporary folder it could not find
  lidarBC_14g = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: jobs carry extents, not rasters. 14.3 should be up to date; 14.1 reuses its cached sheets
  ## 14.3 up to date (0.4 s); 14.1 failed in every sheet: a .Rprofile that preRunSetupProject() had written in
  ## projectPath (updateRprofile came after `require`) pinned the lidar workers to the project library and its
  ## older forestInputs
  lidarBC_14h = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: .Rprofile removed, updateRprofile = FALSE before `packages`
  ## 14.3 up to date; 14.1 failed again in 116 sheets ("[mask] file does not exist", on a worker's temporary
  ## file; not reproduced outside the campaign). Run outside it, 189 of 190 sheets then completed and were
  ## cached; the last failed on tile 094A032231, whose data lie about 14 km from its map tile
  lidarBC_14i = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: a tile whose data lie outside its map tile is skipped
  ## 14.3 up to date; 14.1 (4 min, 189 sheets from the cache) failed on 094A032231 again: the check looked for
  ## the zip in the sheet's folder, and prepInputs() had read it from the shared folder only
  lidarBC_14j = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: the check finds the zip through preProcess()
  ## 14.1 failed on "[crop] extents do not overlap" in one worker, without the skip message; the same code
  ## run outside the campaign skipped 094A032231 and completed the sheet, so every sheet is now cached
  lidarBC_14k = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: the same, every 14.1 tile cached
  ## the same failure: inside the campaign the cached tiles are recomputed, or the workers run other code
  lidarBC_14l = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: a tile's error names the tile
  ## the error had no tile name: the lidar workers do not run this launch's forestInputs
  lidarBC_14m = list(elfs = "14.1", dots = list(.steps = "lidarHoldout", .lidarCores = 4L), workers = 1L),
  ## 2026-12-03: the lidar step says where its workers load forestInputs from
  ## the workers loaded forestInputs from the project library: the function sent to them carried the
  ## forestInputs namespace, which they loaded on receipt, before .libPaths() was set
  lidarBC_14n = list(elfs = "14.1", dots = list(.steps = "lidarHoldout", .lidarCores = 4L), workers = 1L),
  ## 2026-12-03: functions sent to the workers made in the global environment
  ## done: 14.3 up to date, 14.1 11.7 min (all tiles from the cache, bad tile 094A032231 skipped), table
  lidarBC_14o = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-03: the same again, to show that a rerun does nothing
  ## done: whole launch 40 s, both ELFs "lidarHoldout up to date"
  lidarBC_14p = list(elfs = c("14.3", "14.1"), dots = list(.steps = "lidarHoldout", .lidarCores = 4L),
                     workers = 2L),
  ## 2026-12-04: the lidar held-out test for every ELF with BC's VRI (14.3 and 14.1 up to date); an ELF with no
  ## lidar tile skips the step
  lidarBC_allBC = list(elfs = c("14.3", "14.1", "14.2", "14.4", "13.1", "13.2.1", "13.2.2", "12.3", "12.1_2",
                                "10.2.1", "10.3.1_2", "9.1.1", "9.1.2", "9.2.1", "4.3"),
                       dots = list(.steps = "lidarHoldout", .lidarCores = 6L), workers = 4L),
  ## stopped after 45 min to run rulesByPeriod instead: done 14.3, 14.1, 12.1_2, 10.2.1, 10.3.1_2; 14.4 failed on a
  ## tile download (no httr2: one try); 12.3 and 13.2.1 failed in the held-out fit (no forest under their lidar)
  ## 2026-12-04: the fire rules scored source by source, one period at a time (23 rules), for every ELF: held-out
  ## NTEMS height, then BC's lidar (BC ELFs first: their tile downloads take longest)
  rulesByPeriod = list(
    elfs = c("14.3", "14.1", "14.2", "14.4", "13.1", "13.2.1", "13.2.2", "12.3", "12.1_2", "10.2.1", "10.3.1_2",
             "9.1.1", "9.1.2", "9.2.1", "4.3", "10.2.2", "11.1_2", "11.3", "11.4", "12.4", "15.1", "15.2.1",
             "15.2.2", "3.1.1_2", "4.1", "4.2.1", "4.2.2", "5.1.1", "5.1.2", "5.1.3", "5.2.1", "5.2.2", "5.3.1",
             "5.3.2", "6.1.1", "6.1.2", "6.1.3", "6.2.1", "6.2.2", "6.2.3", "6.3.1", "6.3.2", "6.4", "6.5",
             "6.6.1", "6.6.2", "7.1", "8.1_2", "9.2.2", "9.2.3", "9.3"),
    dots = list(.steps = "holdout,lidarHoldout", .lidarCores = 6L), workers = 12L),
  ## mega ran out of memory at 15:39 and hung (reset 16:30): 6 BC ELFs in the lidar step (6 cores each) and 6
  ## large ELFs (4.2.1-5.2.1) in the holdout at once, with other work on mega. 18 ELFs done; 4.3's lidar step
  ## failed on tiles with no canopy structure metrics (fixed in 3e9ca64)
  ## 2026-12-04: rulesByPeriod again, half as many jobs and lidar cores; done ELFs are up to date
  rulesByPeriod_b = list(
    elfs = c("14.3", "14.1", "14.2", "14.4", "13.1", "13.2.1", "13.2.2", "12.3", "12.1_2", "10.2.1", "10.3.1_2",
             "9.1.1", "9.1.2", "9.2.1", "4.3", "10.2.2", "11.1_2", "11.3", "11.4", "12.4", "15.1", "15.2.1",
             "15.2.2", "3.1.1_2", "4.1", "4.2.1", "4.2.2", "5.1.1", "5.1.2", "5.1.3", "5.2.1", "5.2.2", "5.3.1",
             "5.3.2", "6.1.1", "6.1.2", "6.1.3", "6.2.1", "6.2.2", "6.2.3", "6.3.1", "6.3.2", "6.4", "6.5",
             "6.6.1", "6.6.2", "7.1", "8.1_2", "9.2.2", "9.2.3", "9.3"),
    dots = list(.steps = "holdout,lidarHoldout", .lidarCores = 3L), workers = 6L),
  ## done 04:03 (5.5 h): 50 ELFs; 9.2.1 stopped at 00:03 to free memory (4 BC lidar jobs at once took 816 GB: each
  ## job's 3 lidar workers used 150-270 GB). 9.1.1's lidar (7,589 tiles) took 5.4 h
  ## 2026-12-04, after rulesByPeriod_b: CASFRI (private) with its vintage: on the plots, CASFRI reset by Landsat
  ## records after its photo (CJ) and only from 2010 photos (CR), by years from photo to visit; in the held-out
  ## height test, CR beside C, the new fire rules, and the share of CASFRI with a photo year. lidarHoldout again: up
  ## to date where rulesByPeriod did it; redone where a lidar tile had no canopy structure metrics (4.3)
  casfriVintage = list(
    elfs = c("14.3", "14.1", "14.2", "14.4", "13.1", "13.2.1", "13.2.2", "12.3", "12.1_2", "10.2.1", "10.3.1_2",
             "9.1.1", "9.1.2", "9.2.1", "4.3", "10.2.2", "11.1_2", "11.3", "11.4", "12.4", "15.1", "15.2.1",
             "15.2.2", "3.1.1_2", "4.1", "4.2.1", "4.2.2", "5.1.1", "5.1.2", "5.1.3", "5.2.1", "5.2.2", "5.3.1",
             "5.3.2", "6.1.1", "6.1.2", "6.1.3", "6.2.1", "6.2.2", "6.2.3", "6.3.1", "6.3.2", "6.4", "6.5",
             "6.6.1", "6.6.2", "7.1", "8.1_2", "9.2.2", "9.2.3", "9.3"),
    dots = list(.steps = "inventory,inventoryHoldout,lidarHoldout", .lidarCores = 3L), workers = 6L),
  ## 2026-12-05 04:05, stopped at 04:20: the inventory step failed in 14 ELFs, LandR (its species crosswalk) not
  ## in the project library
  ## 2026-12-05: casfriVintage again, LandR added to the global script's packages
  casfriVintage_b = list(
    elfs = c("14.3", "14.1", "14.2", "14.4", "13.1", "13.2.1", "13.2.2", "12.3", "12.1_2", "10.2.1", "10.3.1_2",
             "9.1.1", "9.1.2", "9.2.1", "4.3", "10.2.2", "11.1_2", "11.3", "11.4", "12.4", "15.1", "15.2.1",
             "15.2.2", "3.1.1_2", "4.1", "4.2.1", "4.2.2", "5.1.1", "5.1.2", "5.1.3", "5.2.1", "5.2.2", "5.3.1",
             "5.3.2", "6.1.1", "6.1.2", "6.1.3", "6.2.1", "6.2.2", "6.2.3", "6.3.1", "6.3.2", "6.4", "6.5",
             "6.6.1", "6.6.2", "7.1", "8.1_2", "9.2.2", "9.2.3", "9.3"),
    dots = list(.steps = "inventory,inventoryHoldout,lidarHoldout", .lidarCores = 3L), workers = 6L),
  ## 2026-12-05: casfriVintage_b done (52 DONE). 12.3 and 13.2.1 had a lidarHoldout marker but no lidar tables,
  ## so the step was rerun here. Done 08:15, again no tables: no LidarBC tile lies over either ELF's cells (only
  ## over its rectangle), so none is right. prepInputsLidarBC() now says so.
  lidarRedo = list(elfs = c("13.2.1", "12.3"),
                   dots = list(.steps = "lidarHoldout", .lidarCores = 3L), workers = 2L)
)

if (!exists(".campaign", inherits = FALSE) || !.campaign %in% names(.campaigns))
  stop("set .campaign to one of: ", paste(names(.campaigns), collapse = ", "))
cmp <- .campaigns[[.campaign]]

## install the packages once, here, so the workers only read the library
outs <- SpaDES.project::preRunSetupProject(file = path.expand(.global), upTo = "require") # paths, packages, require

## one value per queue cell: a vector (e.g. several steps) as one comma-separated string; a single value keeps
## its type (a number stays a number)
dots <- as.data.frame(lapply(cmp$dots, function(x) if (length(x) > 1L) paste(x, collapse = ",") else x))
df <- rbind(
  data.frame(.task = "elf", .ELF = cmp$elfs, dots, .group = "elf", .after = "", .afterType = "afterok"),
  data.frame(.task = "table", .ELF = NA_character_, dots, .group = "table", .after = "elf", .afterType = "afterany"))
if (!nzchar(Sys.getenv("TMUX"))) stop("Run expt_standInputsValidation.R inside tmux")
dir.create(file.path(path.expand(.out), "queues"), showWarnings = FALSE)
SpaDES.project::experimentTmux(
  df = df,
  devPackages = .devPackages,
  global_path = path.expand(.global),
  n_workers = cmp$workers,
  queue_path = file.path(path.expand(.out), "queues", paste0(.campaign, ".rds")),
  on_error = "continue",
  delay_before_source = 10
)
