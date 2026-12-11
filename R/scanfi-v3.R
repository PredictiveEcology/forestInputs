## ---------------------------------------------------------------------------
## SCANFI v3 land cover
##
## Unlike V1/V2, which are distributed pre-converted to Canada LCC codes through
## Google Drive, V3 is published by NRCan as one Cloud-Optimized GeoTIFF per year,
## with its own 20-class legend. prepInputsSCANFIv3LCC() reads it with prepInputs()
## (prepInputs() reads only the study-area window of a COG), and this file
## holds its URL and the crosswalk to Canada LCC codes. The URL is in inputs.csv (`scanfi_lcc_v3`).
##
## The COGs come from NRCan's download host, download-telecharger.services.geo.ca, which
## answers 403 unless the request carries a browser user agent (see withBrowserUserAgent()).
## (Until 2026-12 LandR read them from NRCan's old FTP host, which no longer answers.)
## ---------------------------------------------------------------------------

#' The years SCANFI v3 publishes land cover for
#'
#' @format An integer vector, 1985-2025: one layer per year.
#' @export
scanfiV3Years <- 1985:2025

#' Crosswalk from SCANFI v3 land-cover codes to Canada LCC codes
#'
#' SCANFI v3's landcover legend (see the Open Canada record
#' <https://open.canada.ca/data/en/dataset/50f132f9-f312-4951-bb9f-9ea99580f29f>) has 20
#' classes and no wetland class. This table maps each to the Canada LCC code `LandR` and
#' `fireSenseUtils` use elsewhere (the same codes NTEMS and SCANFI V2 use). Code 4, burn
#' scars, has no Canada LCC equivalent -- it is not shrubland, and collapsing it into 50
#' would blur a recent burn with land that has always been shrubby -- so it keeps its own
#' code, 60, which `LandR::prepInputs_SCANFI_LCC_FAO()` relabels to its `disturbedCode` (240)
#' wherever the pixel is forest land. Cropland, urban and road (17-19) have no analogue in the
#' 20-230 Canada LCC scheme used here and are mapped to 0 (no data), matching how V2 and
#' NTEMS handle land uses outside that scheme. Code 255 (the source's NoData value) maps
#' to `NA`.
#'
#' @format A `data.frame` with one row per SCANFI v3 code (1-20, plus 255 for NoData) and
#'   columns `scanfiV3` (the source code), `lcc` (the Canada LCC code, or `NA`), and
#'   `description`.
#'
#' @export
scanfiV3ToCanadaLCC <- data.frame(
  scanfiV3 = c(1:20, 255L),
  lcc = c(
    20, 30, 33, 60, 40, 100, 50, 50, 220, 230,
    210, 210, 210, 210, 210, 210, 0, 0, 0, 31,
    NA
  ),
  description = c(
    "Water", "Rock", "Soil", "Burn scars (SCANFI v3 only; not a Canada LCC code)",
    "Lichen", "Herbaceous", "Low shrubs", "Tall shrubs", "Treed broadleaf",
    "Treed mixed", "Treed coniferous", "Treed coniferous with lichen",
    "Treed coniferous with rock/soil", "Treed coniferous with herbs",
    "Treed coniferous with low shrub", "Treed coniferous with tall shrub",
    "Cropland", "Urban", "Road", "Snow/Ice",
    "No data"
  ),
  stringsAsFactors = FALSE
)

## Where one year of SCANFI v3 land cover comes from: the inputs table's `scanfi_lcc_v3` row, `%d` the year.
.scanfiV3Url <- function(year) {
  if (!(year %in% scanfiV3Years)) {
    stop("SCANFI V3 Landcover does not exist for this year")
  }
  sprintf(inputsUrl("scanfi_lcc_v3"), as.integer(year))
}

## Recode a SCANFI v3 land-cover `SpatRaster` (codes 1-20, NA for NoData) to Canada LCC codes, per scanfiV3ToCanadaLCC.
.applySCANFIv3Crosswalk <- function(lcc) {
  terra::subst(
    lcc,
    from = scanfiV3ToCanadaLCC$scanfiV3,
    to = scanfiV3ToCanadaLCC$lcc,
    datatype = "INT1U",
    NAflag = 255
  )
}

#' Read one year of SCANFI v3 land cover, in Canada LCC class codes
#'
#' Downloads (with a browser user agent, see [withBrowserUserAgent()]) and reads one year of
#' SCANFI v3 land cover with [reproducible::prepInputs()], then recodes it with
#' [scanfiV3ToCanadaLCC]. A failure to download is explained, with ways to fix it.
#' The source is the inputs table's `scanfi_lcc_v3` row.
#'
#' @param year a year in [scanfiV3Years].
#' @param ... passed to [reproducible::prepInputs()], e.g. `destinationPath`, `to`, `cropTo`, `maskTo`.
#'
#' @return a `SpatRaster` of Canada LCC codes.
#'
#' @export
prepInputsSCANFIv3LCC <- function(year = 2020, ...) {
  url <- .scanfiV3Url(year)
  .withSCANFIv3Access(
    withBrowserUserAgent(prepInputs(url = url, targetFile = basename(url), ...)),
    what = "the SCANFI land cover map", dataYear = year
  ) |>
    .applySCANFIv3Crosswalk()
}
