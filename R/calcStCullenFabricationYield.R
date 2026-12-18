#' Load Cullen 2012 fabrication yield
#' @description
#' Function to load fabrication yield data from Cullen et al. (2012) for the six
#' end uses of the steel MFA, using the function \link{readCullen2012}.
#' The Automotive yield is the ratio of steel in end-use goods to steel in intermediate
#' products of cars and trucks together.
#' @author Merlin Jo Hosak, Jakob Duerrwaechter
calcStCullenFabricationYield <- function() {
  x <- readSource("Cullen2012", subtype = "giMatrix")
  endUseGoods <- collapseDim(x[, , "End Use Goods - End Use Goods", pmatch = TRUE], dim = 3.1)
  intermediates <- collapseDim(x[, , "Intermediate Products - Intermediate Products", pmatch = TRUE], dim = 3.1)

  yieldColumns <- c(
    "Buildings" = "Buildings %",
    "Infrastructure" = "Infrastructure %",
    "Machinery" = "Machinery %",
    "Products" = "Products %",
    "Other Transport" = "Ships + other %"
  )
  yields <- endUseGoods[, , yieldColumns]
  getItems(yields, dim = 3) <- names(yieldColumns)

  automotiveColumns <- c("Cars Total", "Trucks Total")
  automotive <- dimSums(endUseGoods[, , automotiveColumns], dim = 3) /
    dimSums(intermediates[, , automotiveColumns], dim = 3)
  automotive <- add_dimension(automotive, dim = 3.1, add = "variable", nm = "Automotive")

  x <- mbind(yields, automotive)
  x <- x[, , c("Buildings", "Infrastructure", "Machinery", "Products", "Automotive", "Other Transport")]
  getSets(x) <- c("region", "year", "parameter")

  x <- list(
    x = x,
    weight = NULL,
    unit = 1,
    isocountries = FALSE,
    description = "Cullen 2012 Fabrication Yield",
    note = "dimensions: (End Use,value)"
  )

  return(x)
}
