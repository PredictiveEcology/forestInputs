## Every run of the stand-input validation, oldest first: the record of what was run, and how to run it again.
## Each group sets the dots of global_standInputsValidation.R (the one global script; see its defaultDots) and
## names the forestInputs commit it runs. A run installs that commit into its own library, never into one a
## running job uses, and runs the global script's copy from that library, so later edits cannot reach it.
##
## Run a group (in tmux, or in the background; the log is <.out>/<group>.log):
##   .group <- "lidarBC_14"; source("expt_standInputsValidation.R")
## Add a group for a new run; do not edit a group that has run.
.repo <- "~/GitHub/worktrees/forestInputs-validation"   # git checkout of forestInputs holding the commits below
.libs <- "~/mntFast/outputs/standInputsValidation/libs"  # one library per commit, kept
## the other packages: hsaCEtool, nanoparquet and the like (deps_20261203), then the project library
.depLibs <- c("~/mntFast/outputs/standInputsValidation/libs/deps_20261203", "~/GitHub/FireSenseTesting_optionB/lib")

groups <- list(
  ## 2026-12-02: every ELF; held-out height test, BC ground plots, CASFRI plots (private)
  allELFs_20261202 = list(commit = "697ec58"),
  ## 2026-12-03: every ELF again: the resume fix, and CASFRI as base age C in the held-out test (private)
  allELFs_20261203 = list(commit = "6198c61"),
  ## 2026-12-03: BC plot test with SCANFI summarised over each plot's VRI polygon (mean, median, max), the 15 ELFs
  ## with VRI. Run from an uncommitted tree (before this file) whose plot code is commit 76710e8's
  polygonPlots_20261203 = list(commit = "76710e8",
                               .elfs = c("10.2.1", "10.3.1_2", "12.1_2", "12.3", "13.1", "13.2.1", "13.2.2", "14.1",
                                         "14.2", "14.3", "14.4", "4.3", "9.1.1", "9.1.2", "9.2.1"),
                               .steps = c("records", "events", "holdout", "plots", "inventory", "inventoryHoldout"),
                               .workers = 3L),
  ## 2026-12-03: BC lidar (LidarBC, 20 m 95th percentile height) as the held-out height, in place of NTEMS 2022
  ## one ELF at a time: both write the same tile folder and its CHECKSUMS.txt
  lidarBC_14 = list(commit = "3fb6559", .elfs = c("14.3", "14.1"), .steps = "lidarHoldout", .workers = 1L),
  ## 2026-12-03: lidarBC_14 again, each ELF downloading into its own folder (~/mntFast/inputs/<ELF>/lidarbc) with
  ## the tiles shared once (.lidarShared, prepInputs' lock on each), and the grid under Cache(). Replaces
  ## lidarBC_14, which was stopped during 14.3 (one shared destinationPath, one ELF at a time)
  lidarBC_14b = list(commit = "d0787fc", .elfs = c("14.3", "14.1"), .steps = "lidarHoldout", .workers = 2L),
  ## 2026-12-03: lidarBC_14b again, each tile reduced to the 30 m grid as it comes (one prepInputs() call per
  ## tile), map sheets on 4 workers per ELF. Replaces lidarBC_14b, stopped while 14.3 projected all its tiles
  ## at once (15 GB, over 1.5 h) and 14.1 had 1,878 of 9,438 tiles
  ## 14.3 was "up to date": lidarBC_14b had finished it (commit d0787fc, all tiles projected at once; its grid
  ## matches the per-tile one to 0.004 m on average). 14.1 failed: tiles just outside the grid were selected
  lidarBC_14c = list(commit = "c31e62d", .elfs = c("14.3", "14.1"), .steps = "lidarHoldout", .workers = 2L,
                     .lidarCores = 4L),
  ## 2026-12-03: 14.1 with the tiles selected in the grid's own projection
  ## 14.1 stopped after 9,362 of 9,511 tiles: 3 workers failed reading the shared CHECKSUMS.txt, which
  ## several workers rewrote at once, losing rows (reproducible#693)
  lidarBC_14d = list(commit = "7c6375e", .elfs = "14.1", .steps = "lidarHoldout", .workers = 1L, .lidarCores = 8L),
  ## 2026-12-03: 14.1's remaining tiles on one worker, until reproducible#693 is in the dependencies
  lidarBC_14e = list(commit = "7c6375e", .elfs = "14.1", .steps = "lidarHoldout", .workers = 1L, .lidarCores = 1L)
)

if (!exists(".group", inherits = FALSE) || !.group %in% names(groups))
  stop("set .group to one of: ", paste(names(groups), collapse = ", "))
g <- groups[[.group]]
if (is.na(g$commit)) stop("group ", .group, " has no commit yet")
lib <- path.expand(file.path(.libs, g$commit))
if (!dir.exists(file.path(lib, "forestInputs"))) {
  src <- tempfile("forestInputs_"); dir.create(src); dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  arch <- tempfile(fileext = ".tar")
  stopifnot(system2("git", c("-C", path.expand(.repo), "archive", "-o", arch, g$commit)) == 0L)
  utils::untar(arch, exdir = src)
  ## R CMD INSTALL finds the dependencies only through R_LIBS
  stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(src)),
                    env = paste0("R_LIBS=", paste(c(lib, path.expand(.depLibs)), collapse = ":"))) == 0L)
}
dots <- g[setdiff(names(g), "commit")]
code <- c(sprintf(".libPaths(c(%s))", paste(deparse(c(lib, path.expand(.depLibs))), collapse = "")),
          vapply(names(dots), function(nm) paste(nm, "<-", paste(deparse(dots[[nm]]), collapse = "")), ""),
          sprintf("source(%s)", deparse(file.path(lib, "forestInputs", "scripts", "global_standInputsValidation.R"))))
out <- path.expand(if (!is.null(dots$.out)) dots$.out else "~/mntFast/outputs/standInputsValidation")
message("group ", .group, ": forestInputs ", g$commit, "; log ", file.path(out, paste0(.group, ".log")))
system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(paste(code, collapse = "; "))),
        stdout = file.path(out, paste0(.group, ".log")), stderr = file.path(out, paste0(.group, ".log")))
