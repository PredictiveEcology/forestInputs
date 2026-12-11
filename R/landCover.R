#' Simple `prepInputs` for Canadian LCC data
#'
#' A wrapper around `prepInputs` for the Canadian Land Cover Classification product(s).
#' The sources are the inputs table's `canada_lcc` rows ([inputsTable()]); NRCan's download host
#' needs a browser user agent, which this sends (see [withBrowserUserAgent()]).
#'
#' @note As of May 2021, NRCAN no longer provides/hosts the LCC2005 data.
#' A privately hosted version of the data is available to maintain backwards compatibility,
#' but new users/projects should use the 2010 (or newer) data.
#'
#' @inheritParams reproducible::cropTo
#' @inheritParams reproducible::postProcess
#' @inheritParams reproducible::prepInputs
#'
#' @param year Numeric, either 2010 or 2015. See note re: backwards compatibility for 2005.
#' @param method passed to [terra::intersect] or [raster::intersect],
#'   and [reproducible::prepInputs]
#' @param writeTo passed to [reproducible::prepInputs]
#'
#' @export
prepInputsLCC <- function(
  year = 2010,
  destinationPath = reproducible::asPath("."),
  method = c("ngb", "near"),
  writeTo = NULL,
  ...
) {
  dots <- list(...)

  if (is.null(writeTo) && !is.null(dots$filename2)) {
    writeTo <- dots$filename2
  }

  if (is.null(dots$url)) {
    if (!as.character(year) %in% inputsTable("canada_lcc")$year) {
      stop("Other LCC covers don't exist yet.")
    }
    dots$url <- inputsUrl("canada_lcc", year = year)
    dots$targetFile <- reproducible::asPath(inputsUrl("canada_lcc", "target_file", year = year))
    dots$archive <- reproducible::asPath(inputsUrl("canada_lcc", "archive", year = year))
  } else {
    ## try to guess targetFile/archive if not passed
    urlFile <- basename(dots$url)
    if (grepl("\\.zip$", urlFile) && is.null(dots$archive)) {
      dots$archive <- urlFile
    } else {
      if (is.null(dots$targetFile)) {
        dots$targetFile <- urlFile
      }
    }
  }

  if (identical(eval(parse(text = getOption("reproducible.rasterRead"))), terra::rast)) {
    method <- intersect("near", method)
  } else {
    method <- intersect("ngb", method)
  }

  fullArgs <- append(
    dots,
    list(
      destinationPath = reproducible::asPath(destinationPath),
      method = method,
      datatype = "INT2U",
      writeTo = writeTo
    )
  )

  out <- withBrowserUserAgent(do.call(prepInputs, fullArgs))
  out[] <- as.integer(as.vector(terra::values(out)))
  out
}
