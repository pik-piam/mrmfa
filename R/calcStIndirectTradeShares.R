#' Calculate indirect trade shares from World Steel Digitised data on indirect
#' trade in 2013.
#'
#' @author Falk Benke
#'
calcStIndirectTradeShares <- function() {
  x <- readSource("WorldSteelDigitised", subtype = "indirectTrade")

  endUses <- c("Buildings", "Infrastructure", "Machinery", "Products", "Automotive", "Other Transport")
  x <- add_columns(x, addnm = c(setdiff(endUses, "Automotive"), "Total"), dim = "variable")

  # Buildings and Infrastructure are not traded
  allZero <- magpply(x, function(y) all(is.na(y)), MARGIN = 1)
  x[!allZero, , "Buildings"] <- 0
  x[!allZero, , "Infrastructure"] <- 0

  x[, , "Machinery"] <- x[, , "Mechanical Machinery"]
  x[, , "Other Transport"] <- x[, , "Other transport"]
  x[, , "Products"] <- x[, , "Electrical Equipment"] + x[, , "Metal products"] + x[, , "Domestic appliances"]
  x[, , "Total"] <- x[, , "Machinery"] + x[, , "Automotive"] + x[, , "Other Transport"] + x[, , "Products"]

  for (endUse in c("Machinery", "Products", "Automotive", "Other Transport")) {
    x[, , endUse] <- x[, , endUse] / x[, , "Total"]
  }

  x <- x[, , endUses]

  return(list(
    x = x,
    weight = NULL,
    unit = "shares",
    description = glue::glue("Steel trade shares derived from World Steel \\
                             Digitised data on indirect trade in 2013.")
  ))
}
