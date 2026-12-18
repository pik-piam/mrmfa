#' Calculate steel demand of the automotive sector from vehicle production
#'
#' Bottom-up estimate of the steel in vehicles: OICA vehicle production (\code{readOICA}) times
#' steel per vehicle (Cullen et al. 2012, \doi{10.1021/es302433p}: 0.96 t per car, 3.7 t per
#' truck, 2.7 t per bus). Light commercial vehicles are assigned the car value (assumption).
#' Rows in which OICA reports all commercial vehicles together get the steel per vehicle of the
#' world commercial-vehicle mix of the same year. Net indirect imports of steel in automotive
#' products (\code{calcStTradeWorldsteel}) are added, giving apparent consumption.
#'
#' Used as anchor and check of the Automotive end-use share.
#'
#' @author Jakob Duerrwaechter
#' @return List with magpie object of steel demand in tonnes (country x year) and metadata.
calcStAutomotiveDemand <- function() {
  steelPerVehicle <- c(
    "Passenger cars" = 0.96,
    "Light commercial vehicles" = 0.96,
    "Heavy trucks" = 3.7,
    "Buses and coaches" = 2.7
  )
  production <- readSource("OICA")

  steel <- collapseDim(production[, , names(steelPerVehicle)[1]], dim = 3) * 0
  for (type in names(steelPerVehicle)) {
    steel <- steel + collapseDim(production[, , type], dim = 3) * steelPerVehicle[[type]]
  }
  if ("Commercial vehicles" %in% getItems(production, dim = 3)) {
    commercialTypes <- c("Light commercial vehicles", "Heavy trucks", "Buses and coaches")
    commercialSteel <- 0
    for (type in commercialTypes) {
      commercialSteel <- commercialSteel + dimSums(production[, , type], dim = c(1, 3)) * steelPerVehicle[[type]]
    }
    steelPerCommercialVehicle <- commercialSteel / dimSums(production[, , commercialTypes], dim = c(1, 3))
    steel <- steel + collapseDim(production[, , "Commercial vehicles"], dim = 3) *
      magpie_expand(collapseDim(steelPerCommercialVehicle, dim = 3), steel)
  }

  imports <- calcOutput("StTradeWorldsteel", subtype = "indirectImports", aggregate = FALSE)
  exports <- calcOutput("StTradeWorldsteel", subtype = "indirectExports", aggregate = FALSE)
  years <- intersect(getYears(steel), getYears(imports))
  countries <- getItems(steel, dim = 1)
  netImports <- collapseDim(imports[countries, years, "Automotive"] - exports[countries, years, "Automotive"], dim = 3)

  x <- steel[, years, ] + netImports
  x[x < 0] <- 0

  return(list(
    x = x,
    weight = NULL,
    unit = "t",
    description = paste(
      "Steel demand of the automotive sector: OICA vehicle production times steel per vehicle",
      "(Cullen et al. 2012; light commercial vehicles with the car value), plus net indirect imports",
      "of automotive steel (World Steel)."
    ),
    note = "dimensions: (Historical Time,Region,value)",
    min = 0
  ))
}
