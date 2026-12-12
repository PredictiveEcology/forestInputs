#' The file names linked from a web folder
#'
#' Reads a folder's listing page (as NRCan's download host serves for the kNN layers) with a
#' browser user agent (see [withBrowserUserAgent()]) and returns the links on it. Also tells
#' whether the folder can be reached at all.
#'
#' @param url the folder's URL.
#'
#' @return the `href` of every link on the page (file names are relative to `url`; the page's
#'   breadcrumb links start with `/`), or `NULL` if the page cannot be read.
#'
#' @export
urlFileNames <- function(url) {
  tf <- tempfile(fileext = ".html")
  on.exit(unlink(tf), add = TRUE)
  ok <- tryCatch(
    withBrowserUserAgent(utils::download.file(
      url, tf, quiet = TRUE, mode = "wb", method = "libcurl",
      headers = c("User-Agent" = getOption("reproducible.useragent"))
    )) == 0L,
    error = function(e) FALSE, warning = function(w) FALSE
  )
  if (!ok) {
    return(NULL)
  }
  html <- paste(readLines(tf, warn = FALSE), collapse = "\n")
  hrefs <- regmatches(html, gregexpr("href=\"[^\"]*\"", html))[[1]]
  sub("^href=\"(.*)\"$", "\\1", hrefs)
}
