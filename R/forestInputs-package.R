#' forestInputs: Canadian forest landscape inputs
#'
#' The year of the last stand-replacing disturbance ([prepInputsDisturbanceYear()]),
#' the fire-year map from fire polygons ([prepInputsFireYear()]), and stand age maps
#' corrected for those disturbances ([prepInputsStandAgeMap()], [replaceAgeInFires()]).
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom data.table := .N .SD data.table
#' @importFrom methods is
#' @importFrom reproducible Cache postProcess preProcess prepInputs writeTo
#' @importFrom terra as.int ncell rast NAflag<-
NULL

utils::globalVariables(c(
  ".", "distYear", "fireYear", "harvestYear", "n", "newAge", "pix", "pixelID", "result", "SCANFIage"
))
