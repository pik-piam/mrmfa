#' Calc steel scrap consumption
#' @description
#' Function to calculate steel scrap consumption based on World Steel
#' Association (see \link{readWorldSteelDigitised})
#' data and Bureau of International Recycling (BIR) (see
#' \link{readBIR}) data. Different subtypes allow to either use
#' assumptions to fill data gaps or not.
#'
#' With assumptions, basic backcasting by production data and forecasting
#' via BIR data is used. For no assumptions, only linear interpolation is used.
#' Data is manipulated so that when aggregating regions with missing data
#' in less relevant subunits, these missing data are set to 0 to avoid NAs in
#' the regional aggregation (as well as global aggregation).
#'
#' The countries were NA should be zeroed are defined in
#' scrap_consumption_countries_2_zero.csv .
#'
#' @param subtype Subtype of steel scrap consumption data to calculate.
#' Options: 'assumptions' or 'noAssumptions'. Must be set deliberately.
#'
#' @author Merlin Jo Hosak
calcStScrapConsumption <- function(subtype) {
  "!# @mainsource WorldSteelDigitised"
  # internal helper functions ----

  .forecastEUData <- function(scAssumptions) {
    euCurrent <- readSource("BIR", subtype = "scrapConsumption", convert = FALSE)["EU 28", , ]

    h12 <- toolGetMapping("regionmappingH12.csv", where = "madrat")
    euCountries <- h12[h12$RegionCode == "EUR", ]$CountryCode

    scAssumptionsEU <- scAssumptions[euCountries, seq(1900, 2008, 1)]
    getItems(euCurrent, dim = 1) <- "GLO"
    scAssumptionsEU <- toolBackcastByReference(scAssumptionsEU, euCurrent,
      doForecast = TRUE, doMakeZeroNA = TRUE
    )
    euYears <- intersect(getYears(scAssumptionsEU), getYears(scAssumptions))
    scAssumptions[euCountries, euYears, ] <- scAssumptionsEU[euCountries, euYears, ]

    return(scAssumptions)
  }

  .forecastRestWithWorldData <- function(scAssumptions) {
    # FIXME: this forecasting should be revisited and reworked, produces negative values as is

    # get global scrap consumption
    globalSum <- readSource("WorldSteelDigitised", subtype = "worldScrapConsumption", convert = FALSE)
    birGlobalSum <- readSource("BIR", subtype = "scrapConsumption", convert = FALSE)["World", , ]
    getItems(birGlobalSum, dim = 1) <- "GLO"
    worldCurrent <- toolBackcastByReference(globalSum, birGlobalSum, doForecast = TRUE, doMakeZeroNA = TRUE)

    # the rest of the code separates between "complete" countries and rest of World,
    # where complete countries have data until 2023

    # get scrap consumption of countries with complete data before 2023 (no NAs)
    noNA <- magpply(scAssumptions[, seq(1900, 2022, 1), ], function(y) all(!is.na(y)), MARGIN = 1)
    scAssumptionsNoNA <- scAssumptions[noNA, , ]
    completeCountries <- getItems(scAssumptionsNoNA, dim = 1)
    sumSCnoNA <- dimSums(scAssumptionsNoNA, dim = 1, na.rm = TRUE)
    getItems(sumSCnoNA, dim = 1) <- "GLO"

    # get assumption of world consumption
    worldSC <- toolBackcastByReference(worldCurrent, sumSCnoNA[, seq(1900, 2008, 1), ])

    # calculate assumption for rest of world steel consumption by deducting sum of
    # complete countries from world consumption
    # FIXME: for some years, the values are negative, which will produce negative steel consumption later on
    # therefore, this forecasting method seems inadequate and should be reworked
    restWorldSC <- worldSC - sumSCnoNA[, getYears(worldSC), ]

    # fore- and backcast countries with missing data with assumptions for rest of the world
    restWorldCountries <- setdiff(getItems(scAssumptions, dim = 1), completeCountries)
    scAssumptionsRest <- scAssumptions[restWorldCountries, , ]

    # forecast
    scAssumptionsRest <- toolBackcastByReference(scAssumptionsRest, restWorldSC,
      doForecast = TRUE, doMakeZeroNA = TRUE
    )

    # backcast
    scAssumptionsRest <- toolBackcastByReference(
      scAssumptionsRest,
      restWorldSC[, seq(1900, 2008, 1), ]
    )

    # update scAssumptions (only for years present in both objects)
    restYears <- intersect(getYears(scAssumptionsRest), getYears(scAssumptions))
    scAssumptions[restWorldCountries, restYears, ] <- scAssumptionsRest[, restYears, ]
    return(scAssumptions)
  }

  # main logic ----

  scrapConsumptionWS <- calcOutput("StScrapConsumptionWS", aggregate = FALSE, warnNA = FALSE)

  scrapConsumptionBIR <- readSource("BIR", subtype = "scrapConsumption")
  # remove regions containing only NAs
  remove <- magpply(scrapConsumptionBIR, function(y) all(is.na(y)), MARGIN = 1)
  scrapConsumptionBIR <- scrapConsumptionBIR[!remove, , ]

  # combine WS and BIR scrap consumption ----

  scrapConsumption <- new.magpie(
    cells_and_regions = getItems(scrapConsumptionWS, dim = 1),
    years = seq(1965, 2025, 1),
    fill = NA,
    sets = names(dimnames(scrapConsumptionWS))
  )

  scrapConsumption[, getItems(scrapConsumptionWS, dim = 2), ] <- scrapConsumptionWS

  # note that this overwrites some data from WorldSteelDigitised for the overlapping years 1998 - 2008!
  scrapConsumption[
    getItems(scrapConsumptionBIR, dim = 1),
    getItems(scrapConsumptionBIR, dim = 2),
  ] <- scrapConsumptionBIR

  scLinear <- toolInterpolate(scrapConsumption)

  # ---- list all available subtypes with functions doing all the work ----
  switchboard <- list(
    "assumptions" = function() {
      # assume backcast with production and forecast with BIR data

      # back- and forecast recent data with production (basically assumes constant production share) ----
      production <- calcOutput("StProduction", aggregate = FALSE)
      scAssumptions <- toolBackcastByReference(scLinear, production)
      scAssumptions <- toolBackcastByReference(scAssumptions, production, doForecast = TRUE, doMakeZeroNA = TRUE)

      # forecast EU with EU data ----
      scAssumptions <- .forecastEUData(scAssumptions)

      # forcecast rest of World with World Data ----
      scAssumptions <- .forecastRestWithWorldData(scAssumptions)

      # finalize ----
      scAssumptions[is.na(scAssumptions)] <- 0 # Assume 0 scrap consumption for remaining cells
      scAssumptions <- scAssumptions[, seq(1900, 2022, 1), ] # Cut to the years 1900-2022

      result <- list(
        x = scAssumptions,
        weight = NULL,
        unit = "Tonnes",
        description = "Worldsteel and BIR data on steel scrap consumption with assumptions",
        note = "dimensions: (Historical Time,Region,value)"
      )

      return(result)
    },
    "noAssumptions" = function() {
      # Load countries that are not as important within a region and where hence NAs
      # should be set to 0 to avoid NA as region aggregation
      f <- toolGetMapping("scrap_consumption_countries_2_zero.csv",
        where = "mrmfa",
        returnPathOnly = TRUE
      )
      countries2zero <- utils::read.csv2(f, comment.char = "#")$Countries2Zero

      tmp <- scLinear[countries2zero, , ]
      tmp[is.na(tmp)] <- 0
      scLinear[countries2zero, , ] <- tmp

      # if EU H12 consumption is explicitly given, overwrite EU data with that
      # includes values from the original source for global region instead of calculating
      # it as the sum of all countries (as countries are incomplete)
      .customAggregate <- function(x, rel, to = NULL, eu28) {
        out <- toolAggregate(x, rel = rel, to = to)

        if ("EUR" %in% getItems(out, dim = 1)) {
          eu28 <- eu28[, !is.na(eu28), ] # select only years with data
          # only overwrite years that are present in both objects
          euYears <- intersect(getYears(eu28), getYears(out))
          out["EUR", euYears, ] <- eu28[, euYears, ]
        }

        return(out)
      }

      birEu28 <- readSource("BIR", subtype = "scrapConsumption", convert = FALSE)["EU 28", , ]

      result <- list(
        x = scLinear,
        weight = NULL,
        unit = "Tonnes",
        aggregationFunction = .customAggregate,
        aggregationArguments = list(eu28 = birEu28),
        description = "Worldsteel and BIR data on steel scrap consumption with limited assumptions",
        note = "dimensions: (Historical Time,Region,value)"
      )

      return(result)
    }
  )

  # ---- check if the subtype called is available ----
  if (is_empty(intersect(subtype, names(switchboard)))) {
    stop(paste(
      "Invalid subtype -- supported subtypes are:",
      names(switchboard)
    ))
  } else {
    # ---- load data and do whatever ----
    return(switchboard[[subtype]]())
  }
}
