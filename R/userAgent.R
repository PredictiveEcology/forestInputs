## NRCan's download host (download-telecharger.services.geo.ca: CanLaD, Pre-CanLaD, SCANFI v3, Canada land cover, kNN)
## answers 403 to a .tif or .zip request unless it carries a full browser user agent. reproducible's default user
## agent is refused. Directory listings and text files are answered either way.
.browserUserAgent <- "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36"

#' Evaluate an expression with a browser user agent
#'
#' NRCan's download host, `download-telecharger.services.geo.ca`, refuses a `.tif` or `.zip` request
#' (HTTP 403) unless it carries a full browser user agent, which reproducible's default does not.
#' The readers here use this for their NRCan downloads. LandR uses it for the kNN layers it
#' downloads itself.
#'
#' @param expr the code to run, e.g. a [reproducible::prepInputs()] call.
#'
#' @return the value of `expr`. During `expr`, `options(reproducible.useragent)` is a browser user
#'   agent, unless it was already set to something other than reproducible's default.
#'
#' @export
#' @examples
#' withBrowserUserAgent(getOption("reproducible.useragent"))
## Evaluate `expr` with a browser user agent, unless the user set `options(reproducible.useragent)` to something other
## than reproducible's default. (The default is written out: reproducibleOptions() prints in interactive sessions.)
withBrowserUserAgent <- function(expr) {
  ua <- getOption("reproducible.useragent")
  if (is.null(ua) || identical(ua, "https://github.com/PredictiveEcology/reproducible")) {
    old <- options(reproducible.useragent = .browserUserAgent)
    on.exit(options(old), add = TRUE)
  }
  expr
}
