#' Convert cement end-use shares from CEMBUREAU (2025)
#'
#' Normalises the shares after dropping the category "Unknown". The EU27 aggregate is assigned to
#' its 27 member states (EU composition since 2020). Other countries are filled with NA.
#'
#' @author Bennet Weiss
#' @param x magpie object from \code{\link{readCEMBUREAU2025}}.
convertCEMBUREAU2025 <- function(x) {
  x <- toolCeNormalizeEndUseSplit(x)

  getItems(x, dim = 1) <- "EUR"
  eu27 <- toolGetMapping("regionmappingEU27asOne.csv", type = "regional", where = "mredgebuildings")
  xOut <- toolAggregate(x, rel = eu27, from = "RegionCode", to = "CountryCode", partrel = TRUE)
  return(toolCountryFill(xOut, fill = NA, verbosity = 2))
}
