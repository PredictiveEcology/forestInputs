#' The winning stand-age and species choices per region, with their evidence
#'
#' Combines the results of [validateStandInputs()] for many ELFs into one table, the one the
#' `"regionalBest"` and `"nationalBest"` strategies read: for each province and local zone
#' (`regionalBest`) or province and ecozone (`nationalBest`), and each choice tested, the winner.
#'
#' Choices (`quantity`):
#' * `fireRule 1950-1971`, `fireRule 1972-1984`, `fireRule 1985 on`: which fire records count in that period,
#'   as an expression over C CanLaD, T NTEMS, P Pre-CanLaD, N NFDB, B NBAC (`|` either, `&` both; default
#'   `P|N`, `P`, `C|T|N&B`, the rule of [prepInputsDisturbanceYear()]); each scored with the other periods at
#'   their default (see [validateStandInputs()]); held-out canopy height, RMSE in metres.
#' * `vriEvents` (regional, BC): `off` or `on` (VRI harvests and burns as extra resets); same test.
#' * `baseAge`: `S` SCANFI, `V` VRI, `VR` VRI where its photo is 2010 or later; measured ages of BC
#'   ground plots, mean absolute error in years. National: SCANFI only (no other national choice was
#'   tested).
#' * `species`: `SCANFI` or `VRI`; share of ground plots whose leading genus the map gets right.
#'   National: SCANFI only.
#'
#' Where an ELF has a zone but no evidence for a choice (few plots, no VRI), the row has `n = 0` and
#' the default choice. A zone row `"*"` holds the province-wide plot evidence (permanent sample plots
#' for age, all plots for species) for zones with too few plots of their own (fewer than 30). A
#' reader of the table uses the zone's row when `n > 0`, else the province's `"*"` row, else
#' `"nationalBest"`.
#'
#' When several ELFs test the same region, their evidence is pooled: `score` and `diffVsDefault` are
#' means weighted by `n`, and `lo`, `hi` span the ELFs' 95% intervals (the lowest `lo`, highest `hi`).
#'
#' @param results a list of what [validateStandInputs()] returns, or folders holding its `results.rds`.
#'
#' @return a `data.table`, one row per `strategy`, `province`, `zone` and `quantity`: `zoneType`,
#'   `choice` (the winner), `default`, `test`, `metric`, `better` (`"lower"` or `"higher"` scores),
#'   `score` (the winner's), `scoreDefault`, `diffVsDefault` (winner minus default), `lo`, `hi`, `n`
#'   (held-out pixels, plot visits or plots), `ELF` (the ELFs tested, `;`-separated), `inputs` (each
#'   input as `step|name|year|url|lastModified at run|local copy's time`, `;`-separated, for
#'   [validationStale()]), `runDate` and `forestInputs` (package version). Write it with
#'   `data.table::fwrite()` as `strategies.csv`.
#' @export
strategyTable <- function(results) {
  results <- lapply(results, function(r) if (is.character(r)) readRDS(file.path(r, "results.rds")) else r)
  priv <- vapply(results, function(r) any(vapply(r, function(x) is.data.frame(x) && any(x[["private"]] %in% TRUE), TRUE)), TRUE)
  if (any(priv)) stop("private (CASFRI) results cannot go in the strategy table")
  ev <- data.table::rbindlist(lapply(results, .evidence), fill = TRUE)
  if (!nrow(ev)) return(ev)
  wm <- function(x, w) { k <- w > 0 & !is.na(x); if (any(k)) sum(x[k] * w[k]) / sum(w[k]) else NA_real_ }
  agg <- ev[, list(score = wm(score, n), diff = wm(diff, n), lo = suppressWarnings(min(lo, na.rm = TRUE)),
                   hi = suppressWarnings(max(hi, na.rm = TRUE)), n = sum(n), ELF = paste(sort(unique(ELF)), collapse = ";"),
                   inputs = paste(sort(unique(unlist(strsplit(inputs, ";", fixed = TRUE)))), collapse = ";"),
                   runDate = max(runDate, na.rm = TRUE)),
            by = list(strategy, province, zone, zoneType, quantity, choice, default, test, metric, better)]
  agg[!is.finite(lo), lo := NA_real_][!is.finite(hi), hi := NA_real_]
  win <- agg[, {
    has <- n > 0 & !is.na(diff)
    k <- if (!any(has)) which(choice == default)[1] else {
      d <- ifelse(has, diff, NA_real_)
      if (better[1] == "lower") which.min(d) else which.max(d)
    }
    if (is.na(k)) k <- 1L
    sd <- score[choice == default & n > 0]
    list(choice = choice[k], default = default[k], test = test[k], metric = metric[k], better = better[k],
         score = round(score[k], 3), scoreDefault = if (length(sd)) round(sd[1], 3) else NA_real_,
         diffVsDefault = round(diff[k], 3), lo = round(lo[k], 3), hi = round(hi[k], 3), n = n[k],
         ELF = ELF[k], inputs = inputs[k], runDate = runDate[k])
  }, by = list(strategy, province, zone, zoneType, quantity)]
  win[, forestInputs := as.character(utils::packageVersion("forestInputs"))]
  data.table::setorderv(win, c("strategy", "province", "zone", "quantity"))
  win[]
}

## The disturbance-rule rows of a holdout table, one quantity per period ("fireRule 1985 on", ...): the default
## rule and the rules that change that period, with `choice` that period's fire rule (e.g. "C|T"). `make(d,
## quantity, default)` makes the rows of d without `choice`.
.byPeriod <- function(h, make) {
  data.table::rbindlist(lapply(names(.rulePeriods), function(p) {
    d <- h[rule == "final" | startsWith(rule, paste0(p, ":"))]
    if (!nrow(d)) return(NULL)
    df <- .ruleText(.defaultRule[[p]])
    make(d, paste("fireRule", .rulePeriods[[p]]), df)[, choice := data.table::fifelse(d$rule == "final", df, sub("^[^:]*:", "", d$rule))]
  }))
}

## One ELF's evidence rows: every choice tested in every region, with its score, difference from the default
## and interval, n, and the inputs used.
.evidence <- function(r) {
  E <- r$ELF
  inp <- r$inputs
  istr <- function(steps) {
    if (is.null(inp) || !nrow(inp)) return(NA_character_)
    x <- inp[step %in% steps]
    paste(unique(paste(x$step, x$name, x$year, x$url, x$remoteModified, x$localModified, sep = "|")), collapse = ";")
  }
  runDate <- if (!is.null(inp) && nrow(inp)) max(inp$checked) else NA_character_
  hIn <- istr(c("records", "events", "holdout")); pIn <- istr(c("records", "plots"))
  provOf <- function(zone, prov) ifelse(grepl("^[A-Z]{2}_", zone), sub("_.*$", "", zone), .abbrev(prov))
  zType <- function(zone) ifelse(grepl("^BC_", zone), "BEC zone", ifelse(grepl("^AB_", zone), "natural subregion",
                          ifelse(grepl("^ED", zone), "ecodistrict", "zone")))
  out <- list()
  hz <- r$holdoutZones
  if (!is.null(hz) && nrow(hz)) {
    hz <- hz[zone != "none"]
    hz[, `:=`(province = provOf(zone, province), zoneType = zType(zone))]
    common <- function(d, quantity, default) d[, list(strategy = "regionalBest", province, zone, zoneType, quantity = quantity,
      default = default, test = "held-out canopy height (NTEMS 2022)", metric = "RMSE (m)", better = "lower",
      score = rmse, diff, lo, hi, n = pixels, ELF = E, inputs = hIn, runDate = runDate)]
    out$rule <- .byPeriod(hz[base == "S" & vriEv == "off"], function(d, q, df) common(d, q, df))
    if (any(hz$vriEv == "on")) {
      d <- hz[rule == "final" & base == "S"]
      out$vri <- common(d, "vriEvents", "off")[, choice := d$vriEv]
    }
    ## zones without plot evidence: the default, n = 0
    z <- unique(hz[, list(province, zone, zoneType)])
    out$placeholders <- rbind(
      z[, list(strategy = "regionalBest", province, zone, zoneType, quantity = "baseAge", choice = "S", default = "S",
               test = "measured age, BC ground plots", metric = "MAE (years)", better = "lower", score = NA_real_,
               diff = NA_real_, lo = NA_real_, hi = NA_real_, n = 0L, ELF = E, inputs = pIn, runDate = runDate)],
      z[, list(strategy = "regionalBest", province, zone, zoneType, quantity = "species", choice = "SCANFI", default = "SCANFI",
               test = "leading genus, BC ground plots", metric = "share right", better = "higher", score = NA_real_,
               diff = NA_real_, lo = NA_real_, hi = NA_real_, n = 0L, ELF = E, inputs = pIn, runDate = runDate)])
  }
  hp <- r$holdoutProvinces
  if (!is.null(hp) && nrow(hp)) {
    hp <- hp[province != "none"]
    ez <- paste0("ecozone ", r$ecozone)
    out$national <- .byPeriod(hp, function(d, q, df) d[, list(strategy = "nationalBest", province = .abbrev(province),
      zone = ez, zoneType = "ecozone", quantity = q, default = df, test = "held-out canopy height (NTEMS 2022)",
      metric = "RMSE (m)", better = "lower", score = rmse, diff, lo, hi, n = pixels, ELF = E, inputs = hIn, runDate = runDate)])
    p <- unique(.abbrev(hp$province))
    out$nationalFixed <- data.table::rbindlist(lapply(list(c("baseAge", "S"), c("species", "SCANFI")), function(q)
      data.table::data.table(strategy = "nationalBest", province = p, zone = ez, zoneType = "ecozone", quantity = q[1],
                             choice = q[2], default = q[2], test = "no other national choice tested", metric = NA_character_,
                             better = "lower", score = NA_real_, diff = NA_real_, lo = NA_real_, hi = NA_real_, n = 0L,
                             ELF = E, inputs = hIn, runDate = runDate)))
  }
  pa <- r$plotAges
  if (!is.null(pa) && nrow(pa) && "strategy" %in% names(pa)) {
    base <- pa[strategy %in% c("S", "V", "VR")]
    pz <- if ("zone" %in% names(base)) base[!is.na(zone) & nzchar(zone)] else base[0]
    pp <- base[plots == "PSP" & (if ("zone" %in% names(base)) is.na(zone) | !nzchar(zone) else TRUE)][, zone := "*"]
    d <- rbind(pz, pp, fill = TRUE)
    if (nrow(d)) out$age <- d[, list(strategy = "regionalBest", province = ifelse(zone == "*", "BC", provOf(zone, NA)), zone,
      zoneType = ifelse(zone == "*", "province", zType(zone)), quantity = "baseAge", choice = strategy, default = "S",
      test = "measured age, BC ground plots", metric = "MAE (years)", better = "lower", score = MAE, diff = diffMAE, lo, hi,
      n = visits, ELF = E, inputs = pIn, runDate = runDate)]
  }
  ## rbindlist, not rbind: with both parts NULL (an ELF with no plots), base rbind() returns a 1 x 1 matrix
  ## holding `fill`, which then passed for species rows
  sp <- data.table::rbindlist(list(
    if (!is.null(r$speciesByZone) && nrow(r$speciesByZone)) r$speciesByZone,
    if (!is.null(r$species) && nrow(r$species)) r$species[plots == "all"][, zone := "*"]), fill = TRUE)
  if (nrow(sp)) {
    sp <- sp[measure == "Leading genus"]
    one <- function(ch, sc, df, l, h) data.table::data.table(strategy = "regionalBest",
      province = ifelse(sp$zone == "*", "BC", provOf(sp$zone, NA)), zone = sp$zone,
      zoneType = ifelse(sp$zone == "*", "province", zType(sp$zone)), quantity = "species", choice = ch,
      default = "SCANFI", test = "leading genus, BC ground plots", metric = "share right", better = "higher",
      score = sc, diff = df, lo = l, hi = h, n = sp$n, ELF = E, inputs = pIn, runDate = runDate)
    out$species <- rbind(one("SCANFI", sp$SCANFI2025, 0, 0, 0), one("VRI", sp$VRI2025, sp$diff, sp$lo, sp$hi))
  }
  data.table::rbindlist(out, fill = TRUE, use.names = TRUE)
}

#' Which ELFs and steps of a strategy table are out of date
#'
#' Compares the input versions recorded in a [strategyTable()] (`inputs`) with what is published now,
#' with cheap checks: a one-byte download of each URL for its status and Last-Modified date, whether
#' [inputsTable()] now points elsewhere, and whether a next release exists where its name is
#' predictable (BC VRI next year; NTEMS one more year). Nothing is downloaded or run.
#'
#' @param strategies a [strategyTable()], or the path of its CSV.
#' @return a `data.table`, one row per ELF and stale input: `ELF`, `input`, `reason`, and `redo` (the
#'   steps of [validateStandInputs()] to run again: the step that used the input and those after it).
#'   No rows: nothing is stale.
#' @export
validationStale <- function(strategies) {
  if (is.character(strategies)) strategies <- data.table::fread(strategies)
  e <- strategies[!is.na(inputs) & nzchar(inputs), list(entry = unlist(strsplit(inputs, ";", fixed = TRUE))), by = ELF]
  e <- e[, list(ELF = unlist(strsplit(ELF, ";", fixed = TRUE))), by = entry]
  e <- unique(e)
  if (!nrow(e)) return(data.table::data.table(ELF = character(), input = character(), reason = character(), redo = character()))
  p <- data.table::as.data.table(data.table::tstrsplit(e$entry, "|", fixed = TRUE, fill = NA, keep = 1:6))
  data.table::setnames(p, c("step", "name", "year", "url", "remoteModified", "localModified"))
  for (k in names(p)) p[p[[k]] %in% c("NA", ""), (k) := NA]
  ent <- cbind(e, p)
  u <- unique(ent[, list(step, name, year, url, remoteModified, localModified)])
  tab <- inputsTable()
  u[, reason := mapply(function(name, year, url, rm, lm) {
    why <- character()
    now <- .remoteVersion(url)
    if (is.na(now$status) && !grepl("drive\\.google\\.com", url)) why <- c(why, "could not be checked")
    else if (!is.na(now$status) && now$status >= 400) why <- c(why, "no longer at its URL")
    else if (!is.na(rm) && !is.na(now$lastModified) && !identical(rm, now$lastModified))
      why <- c(why, paste0("changed since the run (", rm, " then, ", now$lastModified, " now)"))
    if (!is.na(rm) && !is.na(lm)) {
      tr <- as.POSIXct(rm, format = "%a, %d %b %Y %H:%M:%S", tz = "UTC")
      tl <- as.POSIXct(lm, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      if (!is.na(tr) && !is.na(tl) && tl < tr) why <- c(why, "the run used a local copy older than the published file")
    }
    cur <- tab[tab$name == name & (is.na(tab$year) | tab$year == year | grepl("%", tab$url))]
    if (nrow(cur) && !any(vapply(seq_len(nrow(cur)), function(k) {
      ref <- cur$url[k]
      startsWith(url, sub("%[ds].*$", "", ref)) || (!is.na(cur$mirror[k]) && startsWith(url, cur$mirror[k])) }, TRUE)))
      why <- c(why, "inputsTable() now points to another file")
    nxt <- .nextRelease(name, url)
    if (!is.na(nxt)) why <- c(why, paste("a newer release exists:", nxt))
    paste(why, collapse = "; ")
  }, name, year, url, remoteModified, localModified)]
  ent <- u[nzchar(reason)][ent, on = c("step", "name", "year", "url"), nomatch = 0]
  after <- c("records", "events", "holdout", "plots", "inventory")
  redoOf <- function(s) switch(s, records = after, events = after[-1], holdout = "holdout", plots = c("plots", "inventory"), s)
  res <- ent[, list(input = paste(unique(name), collapse = ", "), reason = paste(unique(reason), collapse = "; "),
                    redo = paste(intersect(after, unique(unlist(lapply(step, redoOf)))), collapse = ", ")), by = ELF]
  res[]
}

## the URL of the next release of an input whose file names carry the release, when it exists; else NA
.nextRelease <- function(name, url) {
  cand <- NA_character_
  if (name == "vri_r1") {
    y <- as.integer(sub(".*_(\\d{4})\\.gdb\\.zip$", "\\1", url))
    if (!is.na(y)) cand <- gsub(as.character(y), as.character(y + 1L), url)
  } else if (grepl("^ntems_", name) && grepl("1985-(\\d{4})", url)) {
    y <- as.integer(sub(".*1985-(\\d{4}).*", "\\1", url))
    cand <- gsub(paste0("1985-", y), paste0("1985-", y + 1L), url)
  } else if (name == "ntems_height") {
    y <- as.integer(sub(".*_(\\d{4})\\.zip$", "\\1", url))
    if (!is.na(y)) cand <- sub(paste0("_", y, "\\.zip$"), paste0("_", y + 1L, ".zip"), url)
  }
  if (is.na(cand)) return(NA_character_)
  st <- .remoteVersion(cand)$status
  if (!is.na(st) && st < 400) cand else NA_character_
}
