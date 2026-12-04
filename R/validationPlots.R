## The plot steps of validateStandInputs(): BC ground plots (stand age and species) and CASFRI (private).

## The FAIB ground plot compilations (psp/ and non_psp/ under plotsPath), downloaded from inputsTable() when a
## file is missing.
.plotFile <- function(plotsPath, set, f) {
  p <- file.path(plotsPath, set, f)
  if (!file.exists(p)) {
    url <- .input(if (set == "psp") "bc_plots_psp" else "bc_plots_nonpsp")
    .mkdir(dirname(p))
    utils::download.file(paste0(url, f), p, mode = "wb", quiet = TRUE)
  }
  p
}

## Each plot visit's leading species (most live basal area, lowest utilisation level) and its site trees' mean
## total age (PSP AGE_TOT1, other plots AGET_TLSO), for the CLSTR_IDs in ids.
.plotLeadAge <- function(plotsPath, ids = NULL) {
  rd <- function(set, f) data.table::fread(.plotFile(plotsPath, set, f))
  lead <- rbind(rd("psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_L)],
                rd("non_psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_LS)])
  if (!is.null(ids)) lead <- lead[CLSTR_ID %in% ids]
  lead <- lead[nzchar(SPECIES) & !is.na(ba)][, .SD[UTIL == min(UTIL)], by = CLSTR_ID][order(-ba)][, .SD[1], by = CLSTR_ID]
  age <- rbind(rd("psp", "faib_compiled_spcsmries_siteage.csv")[, .(CLSTR_ID, SPECIES, measAge = AGE_TOT1)],
               rd("non_psp", "faib_compiled_spcsmries_siteage.csv")[, .(CLSTR_ID, SPECIES, measAge = AGET_TLSO)])
  lead[age, on = c("CLSTR_ID", "SPECIES"), measAge := i.measAge]
  lead[, .(CLSTR_ID, SPECIES, measAge)]
}

## Score predictions against measured ages: MAE, bias, share within 10 years, and the difference in MAE from
## a reference column with a 95% interval from nBoot resamples of sites. Only visits where every column has
## a value.
.scoreAges <- function(d, cols, ref, lab, E, nBoot = 200L) {
  d <- d[stats::complete.cases(d[, c(cols, ref, "measAge"), with = FALSE])]
  if (!nrow(d)) return(NULL)
  s <- d$SITE_IDENTIFIER; idx <- split(seq_along(s), s); us <- names(idx)
  bsamp <- replicate(nBoot, unlist(idx[sample(us, replace = TRUE)], use.names = FALSE), simplify = FALSE)
  e0 <- d[[ref]] - d$measAge
  data.table::rbindlist(lapply(cols, function(k) {
    e <- d[[k]] - d$measAge
    bs <- vapply(bsamp, function(w) mean(abs(e[w])) - mean(abs(e0[w])), 0)
    data.table::data.table(ELF = E, plots = lab, strategy = k, visits = length(e), sites = length(us),
                           MAE = mean(abs(e)), bias = mean(e), within10 = mean(abs(e) <= 10), ref = ref,
                           diffMAE = mean(abs(e)) - mean(abs(e0)), lo = stats::quantile(bs, 0.025, names = FALSE),
                           hi = stats::quantile(bs, 0.975, names = FALSE))
  }))
}

.round2 <- function(x, num = c("MAE", "bias", "within10", "diffMAE", "lo", "hi")) {
  if (is.null(x) || !nrow(x)) return(x)
  num <- intersect(num, names(x)); x[, (num) := lapply(.SD, round, 2), .SDcols = num][]
}

#' @describeIn validateStandInputs base stand age and tree species against BC's ground plots (Forest
#'   Analysis and Inventory Branch compilations, in `plotsPath/psp` and `plotsPath/non_psp`, downloaded
#'   there if missing), where the ELF has plots and VRI. Ages: the leading species' measured site-tree
#'   age at plots with exact coordinates (permanent sample plots, PSP, the independent test; and VRI
#'   phase 2 samples, used to adjust VRI) against SCANFI (`S`, latest map at or before the visit, aged
#'   on), VRI (`V`) and VRI where its photo is 2010 or later (`VR`), each alone and reset by the
#'   `final` and `pb1950` rules (`plotAges_scores.csv`); VRI reset only by Landsat records after the VRI
#'   photo, at the plot's 30 m cell or 240 m pixel, by years from photo to visit, and on grid plots
#'   (1 km coordinates, FAIB's own VRI overlay) (`plotAges_resets.csv`, `plotAges_byPhoto.csv`,
#'   `plotAges_grid.csv`); why resets miss (`plotAges_resetCauses.csv`). Species: each plot's latest
#'   visit from 2005, live basal-area shares against VRI 2025 (Julie Turner's
#'   `vri_polygon_values()`, unchanged) and SCANFI v2 2025 crown closure by species: leading genus and
#'   species, overlap, Bray-Curtis similarity, detection and share error by species, and VRI ages of
#'   the listed species (`plotSpecies_*.csv`). Species codes map to LandR names with
#'   `LandR::sppEquivalencies_CA` (`BC_forestry`, `SCANFI` columns); white, Engelmann and hybrid spruce
#'   are one class (VRI's `SX` and SCANFI's `PICE_ENG_GLA` cannot be split); codes LandR cannot map
#'   count as unknown and are listed in `plotSpecies_unmapped.csv`. Returns the paths written, or
#'   `NULL` (with a one-row `plotAges_scores.csv` of `visits = 0`) where there are no plots or no VRI.
#' @export
validationPlots <- function(templateRaster, outputPath, zones, plotsPath, scanfiAgePath, latestYear = 2022L,
                            nBoot = 200L) {
  tmpl <- .asRast(templateRaster)
  fo <- .forest(tmpl)
  E <- basename(outputPath)
  out <- function(nm) file.path(outputPath, paste0(nm, ".csv"))
  release <- as.integer(.input("vri_r1", "year"))
  idf <- file.path(outputPath, sprintf("vri_%d_id.tif", release))
  none <- function(why) {
    message(E, ": no plot test (", why, ")")
    data.table::fwrite(data.table::data.table(ELF = E, plots = "PSP", visits = 0L, note = why), out("plotAges_scores"))
    NULL
  }
  if (!file.exists(idf)) return(none("no VRI"))
  .need("nanoparquet", "to read the VRI attribute table")
  fidx <- match(seq_len(terra::ncell(tmpl)), fo)
  rd <- function(set, f) data.table::fread(.plotFile(plotsPath, set, f))
  hdrAll <- rbind(rd("psp", "faib_header.csv")[, .(SITE_IDENTIFIER, X = BC_ALBERS_X, Y = BC_ALBERS_Y, BEC = BEC_ZONE, set = "psp")],
                  rd("non_psp", "faib_header.csv")[, .(SITE_IDENTIFIER, X = BC_ALBERS_X, Y = BC_ALBERS_Y, BEC = BEC_ZONE, set = "non_psp")])
  visAll <- rbind(rd("psp", "faib_sample_byvisit.csv")[, .(SITE_IDENTIFIER, CLSTR_ID, MEAS_YR, type = SAMPLE_SITE_PURPOSE_TYPE_CODE, set = "psp")],
                  rd("non_psp", "faib_sample_byvisit.csv")[, .(SITE_IDENTIFIER, CLSTR_ID, MEAS_YR, type = SAMPLE_SITE_PURPOSE_TYPE_CODE, set = "non_psp")])
  visAll[set == "psp", type := "PSP"]
  exact <- c("PSP", "B", "D", "O", "Q", "T", "Z")
  r30 <- terra::rast(idf)
  tab <- data.table::as.data.table(nanoparquet::read_parquet(sub("_id\\.tif$", "_polygons.parquet", idf)))
  tab[, origin := .yr(PROJECTED_DATE) - as.integer(PROJ_AGE_1)]
  at30 <- function(d) terra::crds(terra::project(terra::vect(d, geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(r30)))
  zoneAt <- function(d) as.character(terra::extract(.asRast(zones), terra::project(terra::vect(d, geom = c("X", "Y"), crs = "EPSG:3005"),
                                                                       terra::crs(.asRast(zones))), ID = FALSE)[[1]])

  ## ---- ages: exact-coordinate plots on forest pixels, 1985-2024 ---------------------------------------
  vis <- visAll[type %in% exact & MEAS_YR >= 1985 & MEAS_YR <= 2024]
  la <- .plotLeadAge(plotsPath, vis$CLSTR_ID)
  vis[la, on = "CLSTR_ID", `:=`(SPECIES = i.SPECIES, measAge = i.measAge)]
  vis[hdrAll, on = c("SITE_IDENTIFIER", "set"), `:=`(X = i.X, Y = i.Y, BEC = i.BEC)]
  vis <- vis[!is.na(measAge) & measAge > 0 & !is.na(X)]
  if (!nrow(vis)) return(none("no plots"))
  vis[, i := fidx[terra::cellFromXY(tmpl, terra::crds(terra::project(terra::vect(vis, geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(tmpl))))]]
  vis <- vis[!is.na(i)]
  if (!nrow(vis)) return(none("no plots on forest pixels"))
  p30 <- at30(vis)
  vis[, `:=`(cell30 = terra::cellFromXY(r30, p30), FEATURE_ID = terra::extract(r30, p30)[[1]])]
  m <- match(vis$FEATURE_ID, tab$FEATURE_ID)
  vis[, `:=`(vriOrigin = tab$origin[m], photo = as.integer(tab$REFERENCE_YEAR[m]), zone = zoneAt(vis))]
  mapYrs <- c(seq(1985L, 2020L, 5L), 2025L)
  vis[, mapYr := mapYrs[findInterval(MEAS_YR, mapYrs)]]
  scanfiAt <- function(d, yrs, fun = NULL) {
    v <- rep(NA_real_, nrow(d))
    for (s in unique(yrs)) {
      r <- terra::rast(.localInput("scanfi_age_v2", scanfiAgePath, s)); w <- which(yrs == s)
      g <- terra::project(terra::vect(d[w], geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(r))
      v[w] <- if (is.null(fun)) terra::extract(r, terra::crds(g))[[1]] else
        terra::extract(r, .squares(d[w], terra::crs(r)), fun = fun, na.rm = TRUE, ID = FALSE)[[1]]
    }
    v
  }
  vis[, scanfiAt := scanfiAt(vis, mapYr)]
  vis[, `:=`(S = scanfiAt + (MEAS_YR - mapYr), V = MEAS_YR - vriOrigin)]
  ## SCANFI summarised over the plot's VRI polygon, so both maps are compared at the polygon VRI is
  ## scored at; this also tolerates error in the plot coordinates
  pa <- .scanfiByPolygon(r30, vis$FEATURE_ID, vis$mapYr, scanfiAgePath)
  vis[, `:=`(Spm = pa$mean + (MEAS_YR - mapYr), Spmed = pa$median + (MEAS_YR - mapYr),
             Spmax = pa$max + (MEAS_YR - mapYr))]
  vis[, VR := data.table::fifelse(!is.na(V) & photo >= 2010, V, S)]
  ev <- readRDS(file.path(outputPath, "events.rds"))
  ## each visit's last rule disturbance at its pixel at or before its year (the query table is built outside
  ## d[], whose own column `i` would otherwise be taken for the visits' pixel)
  q <- data.table::data.table(i = vis$i, Y = vis$MEAS_YR)
  ## pb1950: Pre-CanLaD alone in 1950-1971
  for (r in c("final", "pb1950")) {
    d <- unique(.ruleEvents(ev, c(final = "final", pb1950 = "y1950:P")[[r]], 0.5, latestYear)[i %in% vis$i])
    last <- d[q, on = .(i, year <= Y), .(last = max(x.year)), by = .EACHI]$last
    vis[, (paste0("ev_", r)) := last]
  }
  vis <- vis[!is.na(S) & !is.na(V) & !(vriOrigin > MEAS_YR)]
  if (any(is.na(vis$Spm))) message(E, ": ", sum(is.na(vis$Spm)), " plot visits dropped: no SCANFI age in their VRI polygon")
  vis <- vis[!is.na(Spm)]
  if (!nrow(vis)) return(none("no plots with SCANFI and VRI ages"))
  vis[, set := data.table::fifelse(type == "PSP", "PSP", "VRI phase 2")]
  for (r in c("final", "pb1950")) for (b in c("S", "V", "VR", "Spm", "Spmed", "Spmax")) {
    e <- vis[[paste0("ev_", r)]]
    vis[, (paste0(b, "_", r)) := data.table::fifelse(!is.na(e), MEAS_YR - e, get(b))]
  }
  strat <- c(outer(c("S", "V", "VR", "Spm", "Spmed", "Spmax"), c("", "_final", "_pb1950"), paste0))
  set.seed(5)
  grp <- list(PSP = which(vis$set == "PSP"), `VRI phase 2` = which(vis$set != "PSP"),
              `PSP, measured age <= 60` = which(vis$set == "PSP" & vis$measAge <= 60))
  sc <- data.table::rbindlist(lapply(names(grp), function(g) .scoreAges(vis[grp[[g]]], strat, "S", g, E, nBoot)))
  zs <- data.table::rbindlist(lapply(split(seq_len(nrow(vis)), vis$zone), function(w)
    if (length(w) >= 30) .scoreAges(vis[w], strat, "S", "all", E, nBoot)[, zone := vis$zone[w[1]]]), fill = TRUE)
  sc <- .round2(rbind(sc, zs, fill = TRUE))
  data.table::fwrite(vis, out("plotAges_visits")); data.table::fwrite(sc, out("plotAges_scores"))

  ## ---- VRI reset by Landsat records after its photo (30 m cell, 240 m pixel), by photo age ------------
  set.seed(5)
  cv <- function(nm) terra::extract(terra::rast(file.path(outputPath, paste0(nm, ".tif"))), vis$cell30)[[1]]
  nr <- nrow(vis)
  cy <- sort(as.integer(sub("canlad_(\\d+)\\.tif", "\\1", list.files(outputPath, "^canlad_\\d+\\.tif$"))))
  rec <- data.table::rbindlist(c(
    lapply(cy, function(y) { v <- cv(paste0("canlad_", y))
      data.table::data.table(row = seq_len(nr), year = y, src = data.table::fifelse(v %in% 1L, "CanLaD fire",
        data.table::fifelse(v %in% c(2L, 5L), "CanLaD harvest", NA_character_))) }),
    list(data.table::data.table(row = seq_len(nr), year = cv("ntems_fire"), src = "NTEMS fire"),
         data.table::data.table(row = seq_len(nr), year = cv("ntems_harvest"), src = "NTEMS harvest"),
         { py <- cv("precanlad_year"); pt <- cv("precanlad_type")
           data.table::data.table(row = seq_len(nr), year = data.table::fifelse(py %in% 999L, 1955L, as.integer(py)),
             src = data.table::fifelse(pt %in% 2L, "Pre-CanLaD fire", data.table::fifelse(pt %in% 3L, "Pre-CanLaD harvest", NA_character_))) })))
  rec <- rec[!is.na(src) & !is.na(year) & year > 0L]
  rec[, `:=`(photo = vis$photo[row], Y = vis$MEAS_YR[row])]
  l30 <- rec[year <= Y][order(-year)][, .SD[1], by = row]
  vis[l30$row, `:=`(l30year = l30$year)]
  rec <- rec[!is.na(photo) & year > photo & year <= Y]
  j30 <- rec[order(-year)][, .SD[1], by = row]
  vis[j30$row, j30year := j30$year]
  e5 <- unique(ev[src %in% c("P", "PH", "C", "CH", "T", "TH") & frac >= 0.5 & i %in% vis$i, .(i, year)])
  q2 <- vis[, .(row = .I, i, photo, Y = MEAS_YR)]
  m2 <- e5[q2, on = "i", allow.cartesian = TRUE, nomatch = 0][!is.na(photo) & year > photo & year <= Y, .(y = max(year)), by = row]
  vis[m2$row, j240year := m2$y]
  for (nm in c("l30year", "j30year", "j240year")) if (!nm %in% names(vis)) vis[, (nm) := NA_integer_]
  vis[, `:=`(J30 = data.table::fifelse(is.na(j30year), V, MEAS_YR - j30year),
             L30 = data.table::fifelse(is.na(l30year), V, MEAS_YR - l30year),
             J240 = data.table::fifelse(is.na(j240year), V, MEAS_YR - j240year))]
  st1 <- c("S", "V", "VR", "V_final", "V_pb1950", "J30", "J240", "L30")
  t1 <- data.table::rbindlist(lapply(c("PSP", "VRI phase 2"), function(s) .scoreAges(vis[set == s], st1, "S", s, E, nBoot)))
  t1c <- data.table::rbindlist(lapply(c("PSP", "VRI phase 2"), function(s) data.table::rbindlist(lapply(c("J30", "J240", "L30", "V_final", "V_pb1950"), function(k) {
    d <- vis[set == s & get(k) != V]
    if (nrow(d) < 3) return(data.table::data.table(ELF = E, plots = s, strategy = k, visits = nrow(d)))
    .scoreAges(d, c("V", k, "S"), "V", paste(s, "| visits", k, "changes"), E, nBoot) }), fill = TRUE)), fill = TRUE)
  data.table::fwrite(.round2(rbind(t1, t1c, fill = TRUE)), out("plotAges_resets"))
  vis[, c_photo := cut(MEAS_YR - photo, c(-Inf, -1, 5, 10, 20, Inf), c("<0 (visit before photo)", "0-5", "6-10", "11-20", ">20"))]
  t2 <- data.table::rbindlist(lapply(c("PSP", "VRI phase 2"), function(s) data.table::rbindlist(lapply(levels(vis$c_photo), function(k) {
    x <- .scoreAges(vis[set == s & c_photo == k], c("S", "V", "J30"), "S", s, E, nBoot); if (!is.null(x)) x[, class := k]; x }))))
  data.table::fwrite(.round2(t2), out("plotAges_byPhoto"))

  ## ---- grid plots (CMI M, NFI F, YSM Y; 1 km coordinates): FAIB's PROJ_AGE_ADJ vs SCANFI 1 km mean ----
  g <- rd("non_psp", "faib_sample_byvisit.csv")[SAMPLE_SITE_PURPOSE_TYPE_CODE %in% c("M", "F", "Y", "L") & MEAS_YR >= 1985 & MEAS_YR <= 2024,
         .(SITE_IDENTIFIER, CLSTR_ID, MEAS_YR, type = SAMPLE_SITE_PURPOSE_TYPE_CODE, FEATURE_ID, V = as.numeric(PROJ_AGE_ADJ))]
  g[rd("non_psp", "faib_header.csv"), on = "SITE_IDENTIFIER", `:=`(X = i.BC_ALBERS_X, Y = i.BC_ALBERS_Y)]
  g[.plotLeadAge(plotsPath, g$CLSTR_ID), on = "CLSTR_ID", measAge := i.measAge]
  g <- g[!is.na(X) & X > 0]
  if (nrow(g)) g <- g[!is.na(terra::extract(tmpl, terra::crds(terra::project(terra::vect(g, geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(tmpl))))[[1]])]
  g <- g[!is.na(measAge) & measAge > 0]
  t3 <- NULL
  if (nrow(g)) {
    gy <- mapYrs[-length(mapYrs)][findInterval(g$MEAS_YR, mapYrs[-length(mapYrs)])]
    g[, `:=`(S1km = scanfiAt(g, gy, fun = mean) + (MEAS_YR - gy), Spt = scanfiAt(g, gy) + (MEAS_YR - gy))]
    vc <- data.table::as.data.table(terra::extract(r30, .squares(g, terra::crs(r30))))
    data.table::setnames(vc, 2, "fid")
    vc[, origin := tab$origin[match(fid, tab$FEATURE_ID)]][, Yv := g$MEAS_YR[ID]]
    vm <- vc[!is.na(origin) & origin <= Yv, .(m = mean(Yv - origin)), by = ID]; g[vm$ID, V1km := vm$m]
    if (!"V1km" %in% names(g)) g[, V1km := NA_real_]
    g <- g[!is.na(V) & V >= 0 & !is.na(S1km)]
    if (nrow(g)) {
      t3 <- rbind(.scoreAges(g, c("S1km", "Spt", "V"), "S1km", "grid (M F Y)", E, nBoot),
                  data.table::rbindlist(lapply(sort(unique(g$type)), function(k) .scoreAges(g[type == k], c("S1km", "V"), "S1km", paste("grid type", k), E, nBoot))),
                  .scoreAges(g[!is.na(V1km)], c("S1km", "V1km", "V"), "S1km", "grid, control: VRI 1 km mean", E, nBoot))
    }
  }
  psp <- vis[set == "PSP", .(SITE_IDENTIFIER, MEAS_YR, X, Y, measAge, S, V)]
  py5 <- mapYrs[-length(mapYrs)][findInterval(psp$MEAS_YR, mapYrs[-length(mapYrs)])]
  psp[, S1km := scanfiAt(psp, py5, fun = mean) + (MEAS_YR - py5)]
  t3 <- rbind(t3, .scoreAges(psp[!is.na(S1km)], c("S", "S1km", "V"), "S", "PSP control: SCANFI point vs 1 km mean", E, nBoot))
  data.table::fwrite(.round2(t3), out("plotAges_grid"))

  ## ---- why resets miss: records over the pixel and at the plot's own cell within a year of the reset -------
  v <- vis[!is.na(ev_final)]
  if (nrow(v)) {
    v[, `:=`(t = ev_final, reset = MEAS_YR - ev_final)]
    fl <- ev[i %in% v$i & (src %in% c("N", "B") | frac >= 0.5)]
    mm <- fl[v[, .(row = .I, i, t)], on = .(i), allow.cartesian = TRUE, nomatch = 0][abs(year - t) <= 1L]
    srcs <- mm[, .(pixelSrc = paste(sort(unique(src)), collapse = "+")), by = row]
    v[srcs$row, pixelSrc := srcs$pixelSrc]; v[is.na(pixelSrc), pixelSrc := "none within a year"]
    v[, kind := data.table::fifelse(grepl("CH|TH|PH", pixelSrc) & !grepl("(^|\\+)(C|T|P|N|B)(\\+|$)", pixelSrc), "harvest",
                data.table::fifelse(grepl("CH|TH|PH", pixelSrc), "fire and harvest", "fire"))]
    ## the plot's own 30 m cell within a year of the reset (polygons: over the pixel centre, from the events table)
    cell <- data.table::rbindlist(list(
      data.table::rbindlist(lapply(cy, function(y)
        data.table::data.table(row = seq_len(nr), year = y, hit = cv(paste0("canlad_", y)) %in% c(1L, 2L, 5L)))),
      data.table::data.table(row = seq_len(nr), year = cv("ntems_fire"), hit = TRUE),
      data.table::data.table(row = seq_len(nr), year = cv("ntems_harvest"), hit = TRUE),
      { py <- cv("precanlad_year"); pt <- cv("precanlad_type")
        data.table::data.table(row = seq_len(nr), year = data.table::fifelse(py %in% 999L, 1955L, as.integer(py)),
                               hit = pt %in% c(2L, 3L)) }))
    cell <- cell[hit & !is.na(year) & year > 0, .(row, y = year)]
    poly <- ev[src %in% c("N", "B") & i %in% v$i, .(i, y = year)]
    vr <- vis[, .(row = .I, i, t = ev_final)][!is.na(t)]
    hit <- c(cell[vr, on = "row", nomatch = 0][abs(y - t) <= 1L]$row,
             poly[vr, on = "i", allow.cartesian = TRUE, nomatch = 0][abs(y - t) <= 1L]$row)
    v[, plotHit := vr$row %in% hit]
    summ <- function(x) x[, .(visits = .N, measAge = round(stats::median(measAge)), resetAge = round(stats::median(reset)),
      MAE_reset = round(mean(abs(reset - measAge)), 1), MAE_V = round(mean(abs(V - measAge)), 1), MAE_S = round(mean(abs(S - measAge)), 1),
      within10 = round(mean(abs(reset - measAge) <= 10), 2))]
    rc <- rbind(v[, summ(.SD), by = .(set, plotHit)][, by := "set"], v[, summ(.SD), by = .(kind, plotHit)][, by := "kind"],
                v[, summ(.SD), by = .(period = cut(t, c(1949, 1971, 1984, 2024), c("1950-71", "1972-84", "1985+")), plotHit)][, by := "period"],
                fill = TRUE)[, ELF := E]
    data.table::fwrite(rc, out("plotAges_resetCauses"))
  }

  ## ---- species: each site's latest visit from 2005, exact coordinates, in a local zone ---------------------
  sp <- .plotSpecies(E, visAll[type %in% exact], hdrAll, plotsPath, tab, r30, zoneAt, outputPath, nBoot)
  .writeInputsUsed(outputPath, "plots", c("bc_plots_psp", "bc_plots_nonpsp", "scanfi_age_v2", "scanfi_species_v2", "vri_r1"),
                   years = list(scanfi_age_v2 = mapYrs),
                   local = list(bc_plots_psp = file.path(plotsPath, "psp"), bc_plots_nonpsp = file.path(plotsPath, "non_psp"),
                                scanfi_age_v2 = scanfiAgePath))
  c(file.path(outputPath, c("plotAges_visits.csv", "plotAges_scores.csv")), sp)
}

## 1 km squares centred on the (rounded) plot coordinates, in crs
## SCANFI age (the map of each visit's year) summarised over the 30 m cells of each visit's VRI polygon:
## a data.table of mean, median and max, one row per visit, NA where the polygon has no SCANFI age.
.scanfiByPolygon <- function(idRast, ids, yrs, scanfiAgePath) {
  out <- data.table::data.table(mean = rep(NA_real_, length(ids)), median = NA_real_, max = NA_real_)
  u <- unique(stats::na.omit(ids))
  if (!length(u)) return(out)
  cl <- terra::cells(idRast, u)[[1]]
  cells <- data.table::data.table(id = terra::extract(idRast, cl)[[1]], cell = cl)
  for (s in unique(yrs[!is.na(ids)])) {
    r <- terra::rast(.localInput("scanfi_age_v2", scanfiAgePath, s))
    xy <- terra::project(terra::xyFromCell(idRast, cells$cell), terra::crs(idRast), terra::crs(r))
    ## as.numeric: SCANFI ages are integers, and median() of an even count gives a double
    a <- cells[, list(id, age = as.numeric(terra::extract(r, xy)[[1]]))][!is.na(age)][
      , list(mean = mean(age), median = stats::median(age), max = max(age)), by = id]
    w <- which(yrs == s)
    m <- match(ids[w], a$id)
    out[w, `:=`(mean = a$mean[m], median = a$median[m], max = a$max[m])]
  }
  out
}

.squares <- function(d, crs) {
  v <- terra::vect(lapply(seq_len(nrow(d)), function(k)
    terra::as.polygons(terra::ext(d$X[k] - 500, d$X[k] + 500, d$Y[k] - 500, d$Y[k] + 500), crs = "EPSG:3005")))
  terra::project(v, crs)
}

## Species crosswalk from LandR::sppEquivalencies_CA: BC codes (BC_forestry, upper case) and SCANFI layer codes
## to LandR names. White, Engelmann and hybrid spruce are one class (Pice_eng_gla). Codes LandR does not name
## become "Unk" (no genus); the two SCANFI "other" layers too.
.sppCrosswalk <- function() {
  .need("LandR", "for the species crosswalk (LandR::sppEquivalencies_CA)")
  e <- new.env()
  utils::data("sppEquivalencies_CA", package = "LandR", envir = e)
  s <- data.table::as.data.table(e$sppEquivalencies_CA)
  lump <- function(x) data.table::fifelse(x %in% c("Pice_gla", "Pice_eng"), "Pice_eng_gla", x)
  blank <- function(x) is.na(x) | !nzchar(x)
  bc <- unique(s[!blank(BC_forestry), .(source = "BC", code = toupper(BC_forestry), model_species = LandR)])
  bc[blank(model_species), model_species := "Unk"]
  bc <- bc[, .(model_species = model_species[1]), by = .(source, code)]
  sc <- unique(s[!blank(SCANFI), .(source = "SCANFI", code = SCANFI, model_species = LandR)])
  sc <- rbind(sc, data.table::data.table(source = "SCANFI", code = c("prcB_other", "prcC_other"), model_species = "Unk"))
  xw <- rbind(bc, sc)
  xw[, model_species := lump(model_species)][]
}

.plotSpecies <- function(E, visEx, hdrAll, plotsPath, tab, r30, zoneAt, outputPath, nBoot) {
  .need("hsaCEtool", "for the VRI species shares (vri_polygon_values())", github = "JWTurn/hsaCEtool")
  out <- function(x, nm) { f <- file.path(outputPath, paste0("plotSpecies_", nm, ".csv")); data.table::fwrite(x, f); f }
  rd <- function(set, f) data.table::fread(.plotFile(plotsPath, set, f))
  xwAll <- .sppCrosswalk()
  vis <- visEx[order(-MEAS_YR)][, .SD[1], by = .(SITE_IDENTIFIER, set)][MEAS_YR >= 2005]
  vis[hdrAll, on = c("SITE_IDENTIFIER", "set"), `:=`(X = i.X, Y = i.Y)]
  vis <- vis[!is.na(X) & !is.na(Y)]
  if (!nrow(vis)) return(NULL)
  vis[, zone := zoneAt(vis)]
  vis <- vis[!is.na(zone)]
  ba <- rbind(rd("psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_L)],
              rd("non_psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_LS)])
  ba <- ba[CLSTR_ID %in% vis$CLSTR_ID]
  ba <- ba[, .SD[UTIL == min(UTIL)], by = CLSTR_ID][nzchar(SPECIES) & !is.na(ba) & ba > 0]
  ba[, SPECIES := toupper(trimws(SPECIES))]
  xw <- xwAll[source == "BC"]
  ## codes in the plots or the VRI polygons that LandR cannot name
  vCodes <- unique(toupper(trimws(unlist(tab[, paste0("SPECIES_CD_", 1:6), with = FALSE]))))
  vCodes <- vCodes[!is.na(vCodes) & nzchar(vCodes)]
  newCodes <- setdiff(union(unique(ba$SPECIES), vCodes), xw$code)
  xw <- rbind(xw, data.table::data.table(source = "BC", code = newCodes, model_species = "Unk"))
  um <- xw[model_species == "Unk" & code %in% union(ba$SPECIES, vCodes)]
  um <- um[, .(ELF = E, code, inLandR = !code %in% newCodes,
               plotRecords = vapply(code, function(k) sum(ba$SPECIES == k), 0L))]
  out(um, "unmapped")
  cls <- sort(unique(xwAll$model_species[xwAll$model_species != "Unk"])); cls <- c(cls, "Unk")
  known <- cls[!grepl("^Unk", cls)]
  genusOf <- function(s) substr(s, 1, 4)
  gen <- sort(unique(genusOf(known)))
  ba[, cl := xw$model_species[match(SPECIES, xw$code)]]
  pshare <- data.table::dcast(ba[, .(ba = sum(ba)), by = .(CLSTR_ID, cl)], CLSTR_ID ~ cl, value.var = "ba", fill = 0)
  vis <- vis[CLSTR_ID %in% pshare$CLSTR_ID]
  vis[, FID := terra::extract(r30, terra::project(terra::vect(vis, geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(r30)), ID = FALSE)[[1]]]
  tb <- tab[match(vis$FID, FEATURE_ID)]
  vis[, `:=`(harvYr = .yr(tb$HARVEST_DATE), distYr = .yr(tb$EARLIEST_NONLOGGING_DIST_DATE))]
  keep <- !is.na(vis$FID) & !is.na(tb$FEATURE_ID) &
    (is.na(vis$harvYr) | vis$harvYr <= vis$MEAS_YR) & (is.na(vis$distYr) | vis$distYr <= vis$MEAS_YR)
  vis <- vis[keep]; tb <- tb[keep]
  if (!nrow(vis)) return(NULL)
  vpv <- utils::getFromNamespace("vri_polygon_values", "hsaCEtool")
  vv <- vpv(tb, xw[, .(code, model_species, bec_zone = NA_character_)], cls)
  V <- vv$values[, cls, drop = FALSE]
  ## SCANFI v2 2025 crown closure by species at the plot's cell, from the mirror (cached per site)
  scodes <- xwAll[source == "SCANFI"]
  cacheF <- file.path(outputPath, "plotSpecies_scanfi2025_raw.csv")
  sc <- if (file.exists(cacheF)) data.table::fread(cacheF) else data.table::data.table(SITE_IDENTIFIER = integer())
  need <- vis[!SITE_IDENTIFIER %in% sc$SITE_IDENTIFIER]
  if (nrow(need)) {
    old <- .gdalNet()
    on.exit(.gdalRestore(old), add = TRUE)
    url <- function(s) paste0("/vsicurl/", sprintf(.input("scanfi_species_v2"), s))
    r0 <- terra::rast(url(scodes$code[1]))
    p <- terra::project(terra::vect(need, geom = c("X", "Y"), crs = "EPSG:3005"), terra::crs(r0))
    new <- need[, .(SITE_IDENTIFIER)]
    for (s in scodes$code) new[, (s) := terra::extract(terra::rast(url(s)), p, ID = FALSE)[[1]]]
    sc <- rbind(sc, new, fill = TRUE); data.table::fwrite(sc, cacheF)
  }
  sc <- sc[match(vis$SITE_IDENTIFIER, SITE_IDENTIFIER)]
  scm <- as.matrix(sc[, scodes$code, with = FALSE]); scm[is.na(scm)] <- 0
  S <- sapply(cls, function(k) rowSums(scm[, scodes$code[scodes$model_species == k], drop = FALSE]))
  if (!is.matrix(S)) S <- matrix(S, nrow = 1, dimnames = list(NULL, cls))
  sTot <- rowSums(S); S <- S / ifelse(sTot > 0, sTot, 1)
  P <- as.matrix(pshare[match(vis$CLSTR_ID, CLSTR_ID), -1]); P <- P / rowSums(P)
  P <- cbind(P, matrix(0, nrow(P), length(setdiff(cls, colnames(P))), dimnames = list(NULL, setdiff(cls, colnames(P)))))[, cls, drop = FALSE]
  toGenus <- function(M) sapply(gen, function(g) rowSums(M[, known[genusOf(known) == g], drop = FALSE]))
  lead <- function(M) { M <- M[, colnames(M) %in% c(known, gen), drop = FALSE]; w <- max.col(M, ties.method = "first")
    ifelse(rowSums(M) > 0, colnames(M)[w], NA_character_) }
  PG <- toGenus(P); keepP <- rowSums(PG) > 0
  vis <- vis[keepP]; P <- P[keepP, , drop = FALSE]; PG <- PG[keepP, , drop = FALSE]; V <- V[keepP, , drop = FALSE]
  S <- S[keepP, , drop = FALSE]; tb <- tb[keepP]
  if (!nrow(vis)) return(NULL)
  vis[, `:=`(plotLeadG = lead(PG), plotLeadS = lead(P[, known, drop = FALSE]))]
  bc <- function(A, B) { A <- A[, known, drop = FALSE]; B <- B[, known, drop = FALSE]
    a <- A / pmax(rowSums(A), 1e-12); b <- B / pmax(rowSums(B), 1e-12)
    s <- 1 - rowSums(abs(a - b)) / (rowSums(a) + rowSums(b)); s[rowSums(A) == 0 | rowSums(B) == 0] <- 0; s }
  maps <- list(VRI2025 = V, SCANFI2025 = S)
  for (m in names(maps)) { M <- maps[[m]]; MG <- toGenus(M)
    vis[, paste0(m, c("_leadG", "_leadS")) := .(lead(MG), lead(M[, known, drop = FALSE]))]
    vis[, paste0(m, "_okG") := !is.na(get(paste0(m, "_leadG"))) & get(paste0(m, "_leadG")) == plotLeadG]
    vis[, paste0(m, "_okS") := !is.na(get(paste0(m, "_leadS"))) & get(paste0(m, "_leadS")) == plotLeadS]
    vis[, paste0(m, "_ovG") := rowSums(pmin(MG, PG))]
    vis[, paste0(m, "_ovS") := rowSums(pmin(M[, known, drop = FALSE], P[, known, drop = FALSE]))]
    vis[, paste0(m, "_bcS") := bc(M, P)] }
  vis[, group := data.table::fifelse(type == "PSP", "PSP", "VRI phase 2")]
  files <- out(vis, "plots")
  set.seed(7)
  meas <- c(okG = "Leading genus", okS = "Leading species", ovG = "Overlap, genus", ovS = "Overlap, species",
            bcS = "Bray-Curtis, species")
  summ <- function(w, lab) data.table::rbindlist(lapply(names(meas), function(k) {
    v <- as.numeric(vis[[paste0("VRI2025_", k)]][w]); s <- as.numeric(vis[[paste0("SCANFI2025_", k)]][w])
    ## a plot with a measure missing on either map (e.g. no species share) is left out of that comparison; an
    ## empty group gives n = 0 and NA scores (10.2.1 had such a group; quantile() stopped on the NaNs)
    ok <- !is.na(v) & !is.na(s); v <- v[ok]; s <- s[ok]; d <- v - s
    bs <- if (length(d)) replicate(1000, mean(sample(d, replace = TRUE))) else NA_real_
    data.table::data.table(ELF = E, plots = lab, n = length(d), measure = meas[[k]], SCANFI2025 = round(mean(s), 3),
                           VRI2025 = round(mean(v), 3), diff = round(mean(d), 3),
                           lo = round(stats::quantile(bs, .025, names = FALSE, na.rm = TRUE), 3), hi = round(stats::quantile(bs, .975, names = FALSE, na.rm = TRUE), 3)) }))
  res <- rbind(summ(which(vis$group == "PSP"), "PSP"), summ(which(vis$group == "VRI phase 2"), "VRI phase 2"),
               summ(seq_len(nrow(vis)), "all"))
  files <- c(files, out(res, "summary"))
  bySp <- vis[, .(n = .N, VRI2025 = round(mean(VRI2025_okS), 2), SCANFI2025 = round(mean(SCANFI2025_okS), 2)), by = .(species = plotLeadS)][order(-n)][, ELF := E]
  files <- c(files, out(bySp, "byLeadingSpecies"))
  zs <- data.table::rbindlist(lapply(split(seq_len(nrow(vis)), vis$zone), function(w)
    if (length(w) >= 30) summ(w, "all")[, zone := vis$zone[w[1]]]))
  files <- c(files, out(zs, "byZone"))
  detect <- function(A, B, labs, lvl) data.table::rbindlist(lapply(labs, function(k) {
    p <- A[, k]; data.table::rbindlist(lapply(names(B), function(m) { q <- B[[m]][, k]
      data.table::rbindlist(lapply(c(0, 0.1), function(th) data.table::data.table(ELF = E, level = lvl, class = k, map = m,
        mapThreshold = th, plotsPresent = sum(p > 0), plotsMinor = sum(p > 0 & p < 0.2), mapListed = sum(q > th),
        sensitivity = round(mean(q[p > 0] > th), 3), sensMinor = round(mean(q[p > 0 & p < 0.2] > th), 3),
        precision = round(mean(p[q > th] > 0), 3), MAE = round(mean(abs(q - p)), 3), bias = round(mean(q - p), 3)))) })) }))
  spk <- known[colSums(P[, known, drop = FALSE] > 0) >= 10]; gk <- gen[colSums(PG > 0) >= 10]
  det <- rbind(detect(P, list(VRI2025 = V, SCANFI2025 = S), spk, "species"),
               detect(PG, list(VRI2025 = toGenus(V), SCANFI2025 = toGenus(S)), gk, "genus"))
  files <- c(files, out(det, "detection"))
  ## VRI ages of the species it lists (positions 1, 2, 3-6) against the plot's site-tree age of that species,
  ## projected to the visit: PROJ_AGE_1 and PROJ_AGE_2
  age <- rbind(rd("psp", "faib_compiled_spcsmries_siteage.csv")[, .(CLSTR_ID, SPECIES, measAge = AGE_TOT1)],
               rd("non_psp", "faib_compiled_spcsmries_siteage.csv")[, .(CLSTR_ID, SPECIES, measAge = AGET_TLSO)])
  cl <- function(x) xw$model_species[match(toupper(trimws(x)), xw$code)]
  age <- age[CLSTR_ID %in% vis$CLSTR_ID & !is.na(measAge) & measAge > 0][, cls := cl(SPECIES)][
    !is.na(cls) & !grepl("^Unk|_spp?$", cls), .(measAge = mean(measAge)), by = .(CLSTR_ID, cls)]
  a2 <- if ("PROJ_AGE_2" %in% names(tb)) as.integer(tb$PROJ_AGE_2) else rep(NA_integer_, nrow(tb))
  long <- data.table::rbindlist(lapply(1:6, function(j) data.table::data.table(CLSTR_ID = vis$CLSTR_ID, group = vis$group,
    MEAS_YR = vis$MEAS_YR, pos = j, cls = cl(tb[[paste0("SPECIES_CD_", j)]]), projYr = .yr(tb$PROJECTED_DATE),
    A1 = as.integer(tb$PROJ_AGE_1), A2 = a2)))[!is.na(cls)]
  d <- merge(long, age, by = c("CLSTR_ID", "cls"))
  d[, `:=`(predA1 = MEAS_YR - (projYr - A1), predA2 = MEAS_YR - (projYr - A2),
           posGrp = data.table::fifelse(pos == 1, "1", data.table::fifelse(pos == 2, "2", "3-6")))]
  scA <- function(e) list(MAE = round(mean(abs(e)), 1), bias = round(mean(e), 1), within10 = round(mean(abs(e) <= 10), 2))
  va <- data.table::rbindlist(lapply(c("all polygons", "|AGE2-AGE1| >= 20"), function(sub) {
    x <- if (sub == "all polygons") d else d[!is.na(A2) & abs(A2 - A1) >= 20]
    data.table::rbindlist(lapply(c("all", "PSP", "VRI phase 2"), function(g) {
      y <- if (g == "all") x else x[group == g]
      y[!is.na(predA1) & !is.na(predA2), c(.(n = .N), stats::setNames(scA(predA1 - measAge), paste0(c("MAE", "bias", "within10"), "_A1")),
        stats::setNames(scA(predA2 - measAge), paste0(c("MAE", "bias", "within10"), "_A2"))), by = posGrp][, `:=`(ELF = E, polygons = sub, plots = g)] })) }))
  c(files, out(va, "vriAges"))
}

#' @describeIn validateStandInputs CASFRI (harmonised provincial forest inventories) at the ground
#'   plots of `validationPlots()`: CASFRI's layer-1 origin as a base age beside SCANFI and VRI (`C`;
#'   `CJ` reset by Landsat records after CASFRI's photo, `CR` only where its photo is 2010 or later, and
#'   `casfri_byPhoto.csv` by years from photo to visit, as CASFRI's inventories are of many vintages), its
#'   second layer's age against non-leading species, and its species composition against the plots'
#'   basal area. CASFRI is shared under data-sharing agreements: `casfriFile` is the private flat
#'   GeoPackage, everything is written only under `privatePath/<ELF>/`, every table has
#'   `private = TRUE`, and nothing per plot is printed. Returns the paths written, or `NULL` where
#'   there are no plot visits or no CASFRI polygons at them.
#' @export
validationInventory <- function(outputPath, casfriFile, privatePath, plotsPath, layer = "cas_flat_all_layers_same_row",
                                nBoot = 200L) {
  E <- basename(outputPath)
  pd <- file.path(privatePath, E)
  vf <- file.path(outputPath, "plotAges_visits.csv")
  if (!file.exists(vf) || is.null(casfriFile) || !file.exists(casfriFile)) {
    message(E, ": no CASFRI test (", if (!file.exists(vf)) "no plot visits" else "no CASFRI file", ")")
    return(NULL)
  }
  vis <- data.table::fread(vf)
  if (!nrow(vis)) return(NULL)
  .mkdir(pd)
  pts <- terra::vect(unique(vis[, .(SITE_IDENTIFIER, X, Y)]), geom = c("X", "Y"), crs = "EPSG:3005")
  cs <- terra::crs(terra::vect(casfriFile, layer = layer, query = sprintf("SELECT * FROM %s LIMIT 1", layer)))
  ptsC <- terra::project(pts, cs)
  pol <- terra::vect(casfriFile, layer = layer, filter = terra::buffer(ptsC, 1))
  ex <- data.table::as.data.table(terra::extract(pol, ptsC))
  ex <- ex[!is.na(cas_id)][, .SD[1], by = id.y]
  if (!nrow(ex)) { message(E, ": no CASFRI polygon at the plots"); return(NULL) }
  yr <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x < 1600 | x > 2030] <- NA; x }
  pc <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x < 0 | x > 100] <- NA; x }
  okv <- function(x) !is.na(x) & !x %in% c("NOT_APPLICABLE", "NULL_VALUE", "UNKNOWN_VALUE", "")
  site <- data.table::data.table(SITE_IDENTIFIER = pts$SITE_IDENTIFIER, id.y = seq_len(nrow(pts)))[ex, on = "id.y", nomatch = 0]
  vis <- site[vis, on = "SITE_IDENTIFIER"]
  vis[, `:=`(cPhoto = yr(stand_photo_year), oLo = yr(lyr1_origin_lower), oUp = yr(lyr1_origin_upper))]
  vis[, `:=`(C = MEAS_YR - (oLo + oUp) / 2, Clo = MEAS_YR - oLo, Cup = MEAS_YR - oUp)]
  ## CASFRI's inventories are of many vintages. CJ: CASFRI reset by a Landsat fire or harvest record (240 m
  ## pixel) after its photo and by the visit, as VRI's J240; CR: CASFRI only where its photo is 2010 or later,
  ## else SCANFI (as VRI's VR). A polygon without a photo year cannot be reset (CJ = C there)
  .casfriVintageAges(vis, readRDS(file.path(outputPath, "events.rds")))
  sv <- vis[!is.na(C) & !(oUp > MEAS_YR)]
  set.seed(5)
  grp <- c(list(all = seq_len(nrow(sv)), PSP = which(sv$type == "PSP"), `VRI phase 2` = which(sv$type != "PSP")),
           list(`CASFRI photo older than VRI 2025 photo` = which(sv$cPhoto < sv$photo)))
  grp <- grp[lengths(grp) >= 30]
  ages <- data.table::rbindlist(lapply(names(grp), function(g)
    rbind(.scoreAges(sv[grp[[g]]], c("S", "V", "C", "CJ", "CR", "Clo", "Cup"), "S", g, E, nBoot),
          .scoreAges(sv[grp[[g]]], c("C", "CJ"), "V", g, E, nBoot))))
  ages <- .round2(ages)[, private := TRUE]
  files <- file.path(pd, "casfri_ages.csv")
  data.table::fwrite(ages, files)
  ## by years from CASFRI's photo to the visit (and visits whose polygon has no photo year): how CASFRI's error
  ## grows with its vintage, against SCANFI, VRI and CASFRI reset by later records
  sv[, cClass := as.character(cut(MEAS_YR - cPhoto, c(-Inf, -1, 5, 10, 20, Inf),
                                  c("<0 (visit before photo)", "0-5", "6-10", "11-20", ">20")))]
  sv[is.na(cPhoto), cClass := "no photo year"]
  byPhoto <- data.table::rbindlist(lapply(c("<0 (visit before photo)", "0-5", "6-10", "11-20", ">20", "no photo year"),
    function(k) { x <- .scoreAges(sv[cClass == k], c("S", "V", "C", "CJ"), "S", "all", E, nBoot)
                  if (!is.null(x)) x[, class := k]; x }))
  if (nrow(byPhoto)) {
    f3 <- file.path(pd, "casfri_byPhoto.csv")
    data.table::fwrite(.round2(byPhoto)[, private := TRUE], f3); files <- c(files, f3)
  }
  ## composition at one visit per site (closest to the CASFRI photo year): plot basal-area shares vs CASFRI
  ## species percentages, layer 1 and layers 1+2 weighted by crown closure, at LandR species and genus level
  xw <- .sppCrosswalk()[source == "BC"]
  casCodes <- .casfriCrosswalk()
  rd <- function(set, f) data.table::fread(.plotFile(plotsPath, set, f))
  ba <- rbind(rd("psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_L)],
              rd("non_psp", "faib_compiled_spcsmries.csv")[, .(CLSTR_ID, UTIL, SPECIES, ba = BA_HA_LS)])[CLSTR_ID %in% vis$CLSTR_ID]
  ba <- ba[nzchar(SPECIES) & !is.na(ba)][, .SD[UTIL == min(UTIL)], by = CLSTR_ID][ba > 0]
  ba[, share := ba / sum(ba), by = CLSTR_ID]
  ba[, sp := xw$model_species[match(toupper(trimws(SPECIES)), xw$code)]][is.na(sp), sp := "Unk"]
  attrs <- paste0("lyr", rep(1:2, each = 14), "_", c(paste0("species_", 1:6), paste0("species_per_", 1:6),
                                                     "crown_closure_lower", "crown_closure_upper"))
  attrs <- intersect(attrs, names(pol))
  v1 <- vis[!is.na(cas_id)][, .SD[which.min(abs(MEAS_YR - cPhoto) - MEAS_YR / 1e5)], by = SITE_IDENTIFIER]
  comp <- NULL
  if (length(attrs) && nrow(v1)) {
    pa <- data.table::as.data.table(terra::as.data.frame(pol))[cas_id %in% v1$cas_id, c("cas_id", attrs), with = FALSE]
    v1 <- pa[v1, on = "cas_id"]
    cas <- data.table::rbindlist(lapply(1:2, function(l) data.table::rbindlist(lapply(1:6, function(k) {
      spc <- sprintf("lyr%d_species_%d", l, k); pcc <- sprintf("lyr%d_species_per_%d", l, k)
      if (!all(c(spc, pcc) %in% names(v1))) return(NULL)
      cc <- intersect(sprintf("lyr%d_crown_closure_%s", l, c("lower", "upper")), names(v1))
      v1[, .(SITE_IDENTIFIER, layer = l, code = get(spc), per = pc(get(pcc)),
             cc = if (length(cc) == 2) (pc(get(cc[1])) + pc(get(cc[2]))) / 2 else NA_real_)] }))))
    cas <- cas[okv(code) & !is.na(per) & per > 0]
    cas[, wcc := data.table::fifelse(is.na(cc), data.table::fifelse(layer == 1, 1, 0), cc)]
    cas[, sp := casCodes$model_species[match(substr(code, 1, 8), casCodes$code)]][is.na(sp), sp := "Unk"]
    pl <- ba[v1[, .(CLSTR_ID, SITE_IDENTIFIER)], on = "CLSTR_ID", nomatch = 0]
    lv <- list(species = identity, genus = function(s) data.table::fifelse(s == "Unk", "Unk", substr(s, 1, 4)))
    comp <- data.table::rbindlist(lapply(names(lv), function(l) data.table::rbindlist(lapply(c("lyr1", "lyr1+lyr2"), function(m) {
      Pp <- pl[, .(p = sum(share)), by = .(SITE_IDENTIFIER, sp = lv[[l]](sp))]
      cc <- if (m == "lyr1") cas[layer == 1] else cas
      Cc <- cc[, .(w = sum(per / 100 * wcc)), by = .(SITE_IDENTIFIER, sp = lv[[l]](sp))][, c := w / sum(w), by = SITE_IDENTIFIER]
      J <- merge(Pp, Cc[, .(SITE_IDENTIFIER, sp, c)], by = c("SITE_IDENTIFIER", "sp"), all = TRUE)[
        SITE_IDENTIFIER %in% intersect(Pp$SITE_IDENTIFIER, Cc$SITE_IDENTIFIER)]
      J[is.na(p), p := 0][is.na(c), c := 0]
      ov <- J[sp != "Unk", .(ov = sum(pmin(p, c))), by = SITE_IDENTIFIER]
      data.table::data.table(ELF = E, level = l, casfri = m, sites = nrow(ov), overlapMean = round(mean(ov$ov), 3),
                             overlapMedian = round(stats::median(ov$ov), 3)) }))))
    comp[, private := TRUE]
    f2 <- file.path(pd, "casfri_composition.csv"); data.table::fwrite(comp, f2); files <- c(files, f2)
  }
  message(E, ": CASFRI scored at ", nrow(sv), " visits (private results in ", pd, ")")
  files
}

## Adds CJ and CR to plot visits `vis` (columns i, MEAS_YR, cPhoto, C, S), by reference: CJ is C reset by
## the last Landsat fire or harvest record (`ev`, share >= 0.5 of the 240 m pixel) after CASFRI's photo and by
## the visit; CR is C where CASFRI's photo is 2010 or later, else S.
.casfriVintageAges <- function(vis, ev) {
  e5 <- unique(ev[src %in% c("P", "PH", "C", "CH", "T", "TH") & frac >= 0.5 & i %in% vis$i, .(i, year)])
  q2 <- vis[, .(row = .I, i, cPhoto, Yv = MEAS_YR)]
  m2 <- e5[q2, on = "i", allow.cartesian = TRUE, nomatch = 0][!is.na(cPhoto) & year > cPhoto & year <= Yv,
                                                               .(y = max(year)), by = row]
  vis[, jc := NA_integer_][m2$row, jc := m2$y]
  vis[, `:=`(CJ = data.table::fifelse(is.na(jc), C, MEAS_YR - jc),
             CR = data.table::fifelse(!is.na(cPhoto) & cPhoto >= 2010, C, S))][]
}

## CASFRI species codes (CASFRI column of LandR::sppEquivalencies_CA) to LandR names, spruces lumped as in
## .sppCrosswalk(); codes LandR lacks count as unknown.
.casfriCrosswalk <- function() {
  e <- new.env()
  utils::data("sppEquivalencies_CA", package = "LandR", envir = e)
  s <- data.table::as.data.table(e$sppEquivalencies_CA)
  ## LandR writes CASFRI codes as "Abie amab"; CASFRI 1.2 as ABIE_AMA (genus, species, then any variety)
  x <- unique(s[!is.na(CASFRI) & nzchar(CASFRI) & !is.na(LandR) & nzchar(LandR),
                .(code = toupper(paste0(substr(CASFRI, 1, 4), "_", substr(sub("^\\S+\\s+", "", CASFRI), 1, 3))),
                  model_species = LandR)])
  x <- x[, .(model_species = model_species[1]), by = code]
  x[model_species %in% c("Pice_gla", "Pice_eng"), model_species := "Pice_eng_gla"][]
}
