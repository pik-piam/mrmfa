#' Global shares of the refined steel end uses within their parent sector.
#'
#' Based on the steel contained in end-use goods in 2008 from Cullen et al. (2012):
#' Buildings and Infrastructure within Construction, Automotive (cars and trucks) and
#' Other Transport (ships and other) within Transport.
#'
#' @author Jakob Duerrwaechter
#' @return named numeric vector with the items Buildings, Infrastructure, Automotive and
#' Other Transport, summing to one within each parent sector.
#' @seealso \link{toolStRefineEndUses}
toolStEndUseSubShares <- function() {
  giMatrix <- readSource("Cullen2012", subtype = "giMatrix")
  endUseGoods <- giMatrix[, , "End Use Goods - End Use Goods", pmatch = TRUE]
  mass <- function(column) as.numeric(endUseGoods[, , paste(column, "Total")])

  buildings <- mass("Buildings")
  infrastructure <- mass("Infrastructure")
  automotive <- mass("Cars") + mass("Trucks")
  otherTransport <- mass("Ships + other")

  return(c(
    "Buildings" = buildings / (buildings + infrastructure),
    "Infrastructure" = infrastructure / (buildings + infrastructure),
    "Automotive" = automotive / (automotive + otherTransport),
    "Other Transport" = otherTransport / (automotive + otherTransport)
  ))
}
