## NRCan's download host (download-telecharger.services.geo.ca: CanLaD, Pre-CanLaD, kNN stand age) answers 403 to a
## .tif request unless it carries a full browser user agent. reproducible's default user agent is refused.
.browserUserAgent <- "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36"

## Evaluate `expr` with a browser user agent, unless the user set `options(reproducible.useragent)` to something other
## than reproducible's default. (The default is written out: reproducibleOptions() prints in interactive sessions.)
.withBrowserUserAgent <- function(expr) {
  ua <- getOption("reproducible.useragent")
  if (is.null(ua) || identical(ua, "https://github.com/PredictiveEcology/reproducible")) {
    old <- options(reproducible.useragent = .browserUserAgent)
    on.exit(options(old), add = TRUE)
  }
  expr
}
