#' Convert OICA motor vehicle production
#'
#' Fills countries without OICA data with zero: OICA covers all countries with relevant
#' production. Missing type entries of reporting countries are also set to zero.
#'
#' @author Jakob Duerrwaechter
#' @param x magpie object from \code{readOICA}.
#' @return magpie object of the number of vehicles produced (country x year x vehicle type).
convertOICA <- function(x) {
  x[is.na(x)] <- 0
  x <- toolCountryFill(x, fill = 0, verbosity = 2)
  return(x)
}
