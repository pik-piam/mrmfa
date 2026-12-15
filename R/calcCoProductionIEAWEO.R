#' IEA World Energy Outlook steel or cement production in IAMC variables
#'
#' @description
#' Return steel or cement production from the IEA World Energy Outlook extended data, read with
#' \code{mrenergy::readIEA_WorldEnergyOutlook}. The variables "Industrial material production - Crude steel"
#' and "Industrial material production - Cement" are used. The IEA reports production, so the data are
#' returned only as production and not as demand. Historical values (2010, 2015, 2024, 2025)
#' are copied to every scenario.
#'
#' The Net Zero Emissions by 2050 scenario is only published for the world and advanced economies. It is
#' therefore returned only with \code{regional = FALSE}, as GLO. With \code{regional = TRUE}, the Current
#' Policies and Stated Policies scenarios are returned for on region level disaggregated by
#' \code{mrenergy::convertIEA_WorldEnergyOutlook}: based on primary energy in 2014. Countries without data are
#' set to 0 so that regional and global sums can be calculated.
#'
#' @param subtype Character, material: \code{"steel"} or \code{"cement"}.
#' @param regional Logical. If \code{TRUE}, return regional data of scenarios where regional data is avaliable.
#' If \code{FALSE}, return global data of scenarios only available on global level.
#' @author Bennet Weiss
#' @return List with a MagPIE object of steel or cement production (Mt/yr) in IAMC variables
#' and metadata in calcOutput format.
calcCoProductionIEAWEO <- function(subtype, regional = FALSE) {
  weoVariables <- c(
    steel = "Industrial material production-Crude steel-Iron and steel (Million tonnes)",
    cement = "Industrial material production-Cement-Non-metallic minerals: cement (Million tonnes)"
  )
  iamcVariables <- c(
    steel = "Production|Iron and Steel|Steel",
    cement = "Production|Non-Metallic Minerals|Cement"
  )
  if (!subtype %in% names(weoVariables)) {
    stop("Unknown subtype '", subtype, "'. Use 'steel' or 'cement'.")
  }

  if (regional) {
    x <- readSource("IEA_WorldEnergyOutlook", convert = TRUE)
  } else {
    x <- readSource("IEA_WorldEnergyOutlook", convert = FALSE)["World", , ]
    getItems(x, dim = 1) <- "GLO"
  }
  x <- collapseDim(x[, , weoVariables[[subtype]]], dim = 3.2)
  getSets(x)[3] <- "scenario"

  # copy historical values to the projection scenarios
  hist <- x[, , "Historical"]
  x <- x[, , "Historical", invert = TRUE]
  for (scen in getItems(x, dim = 3)) {
    missing <- is.na(x[, , scen])
    x[, , scen][missing] <- hist[missing]
  }
  getItems(x, dim = 3) <- sub(" Scenario$", "", getItems(x, dim = 3))

  # Net Zero Emissions by 2050 is only published globally, all other scenarios for regions
  globalOnlyScenario <- "Net Zero Emissions by 2050"
  x <- if (regional) x[, , globalOnlyScenario, invert = TRUE] else x[, , globalOnlyScenario]

  # required for aggregation
  if (regional) x[is.na(x)] <- 0

  x <- add_dimension(
    x,
    dim = 3.2, add = "variable",
    nm = iamcVariables[[subtype]]
  )

  return(list(
    x = x,
    weight = NULL,
    unit = "Mt/yr",
    description = paste(
      "Production of", subtype, "from IEA (2026), World Energy Outlook 2026, extended data,",
      if (regional) {
        "Current and Stated Policies, reported on regional level and disaggregated by primary energy."
      } else {
        "Net Zero Emissions by 2050, world values."
      }
    ),
    isocountries = regional
  ))
}
