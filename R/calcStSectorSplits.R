#' Calc steel sector splits
#' @description
#' Function to load steel sector splits for the six end uses of the steel MFA.
#' The splits of the four main end-use sectors (construction, machinery, products,
#' transport) are refined with global sub-shares from Cullen et al. (2012), see
#' \link{toolStRefineEndUses} and \link{toolStEndUseSubShares}.
#'
#' The high and low income splits are summarized data from Pauliuk et al. (2013), available
#' for the US in 2004 and India in 1995-1999. These are based on the American Iron and Steel
#' Institute and Spark Steel & Economy Research (see Metadata in File). See
#' \link{readPauliuk2013} for preprocessing. The medium income split is an expert guess
#' accounting for a higher construction share at medium GDP per capita, roughly based on the
#' Indian Ministry of Steel's Green Steel report (2025).
#' @param subtype Income bin; either "high", "medium" or "low"
#' @author Merlin Jo Hosak, Jakob Duerrwaechter
calcStSectorSplits <- function(subtype) {
  if (subtype %in% c("low", "high")) {
    observation <- c("low" = "India 1995-1999", "high" = "USA 2004")[[subtype]]
    x <- mselect(readSource("Pauliuk2013"), Parameter = observation, collapseNames = TRUE)
    description <- "Pauliuk 2013 steel sector splits"
  } else if (subtype == "medium") {
    x <- new.magpie(
      cells_and_regions = "GLO",
      names = c("Construction", "Machinery", "Products", "Transport"),
      sets = c("region", "year", "End Use"),
      fill = c(0.62, 0.15, 0.10, 0.13)
    )
    description <- paste(
      "Expert guess of steel sector splits at medium GDP per capita, roughly based on",
      "https://steel.gov.in/sites/default/files/2025-03/GSI%20Report.pdf"
    )
  } else {
    stop("Invalid subtype -- supported subtypes are high, medium and low")
  }

  x <- toolStRefineEndUses(x, subShares = toolStEndUseSubShares())

  final <- list(
    x = x,
    weight = NULL,
    unit = 1,
    isocountries = FALSE,
    description = paste(description, "refined with end-use sub-shares from Cullen et al. (2012)."),
    note = "dimensions: (End Use,value)"
  )

  return(final)
}
