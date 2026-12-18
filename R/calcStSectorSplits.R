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
#' The subtypes "regional" and "regionalLimit" give country- and time-dependent splits and their
#' high-income limit: national statistics (\link{readEndUseStatisticsNational}; parent sectors
#' split with \link{toolStResolveParentEndUses}) are fitted on GDP per capita with
#' \link{toolFitEndUseShares} (within estimator). Observed values are kept; other country-years
#' follow the fit, shifted by the country deviation, which fades out with distance to the
#' observations. The EU27/EU28 statistics enter the fit as one region with the population-weighted
#' GDP per capita of the EU27 and the United Kingdom, whose shares all these countries receive.
#' @param subtype "high", "medium" or "low" (income bins, global), "regional" (country x year) or
#' "regionalLimit" (global high-income limit of the regional fit)
#' @author Merlin Jo Hosak, Jakob Duerrwaechter
calcStSectorSplits <- function(subtype) {
  # helper defined inside the calc function, so that madrat caching tracks changes
  .regionalSectorSplits <- function(subtype) {
    euCodes <- c("EU27", "EU28")
    euFitRegion <- "EUR"

    production <- calcOutput("StProduction", aggregate = FALSE)
    years <- getYears(production, as.integer = TRUE)
    countries <- getItems(production, dim = 1)

    statistics <- readSource("EndUseStatisticsNational", subtype = "steel", convert = FALSE)
    observed <- toolStResolveParentEndUses(statistics, defaultSubShares = toolStEndUseSubShares())
    fitYears <- min(years):max(c(years, getYears(observed, as.integer = TRUE)))

    # EU27/EU28 as one region: EU27 values, EU28 values for years without EU27 values
    eu <- observed["EU27", , ]
    eu[is.na(eu)] <- observed["EU28", , ][is.na(eu)]
    getItems(eu, dim = 1) <- euFitRegion
    euMembers <- toolGetMapping("regionmappingEU27asOne.csv", type = "regional", where = "mredgebuildings")
    euMembers <- c(euMembers$CountryCode[euMembers$RegionCode == "EUR"], "GBR")
    observedCountries <- setdiff(getItems(observed, dim = 1), c(euCodes, "WLD", euMembers))
    observed <- mbind(observed[observedCountries, , ], eu)
    observed <- observed[, intersect(getYears(observed, as.integer = TRUE), fitYears), ]

    gdppc <- calcOutput("CoGDP", perCapita = TRUE, scenarios = "SSP2", smooth = TRUE, aggregate = FALSE)
    population <- calcOutput("CoPopulation", scenarios = "SSP2", smooth = TRUE, aggregate = FALSE)
    gdppc <- collapseDim(gdppc[countries, fitYears, ], dim = 3)
    population <- collapseDim(population[countries, fitYears, ], dim = 3)
    euGdppc <- dimSums(gdppc[euMembers, , ] * population[euMembers, , ], dim = 1) /
      dimSums(population[euMembers, , ], dim = 1)
    getItems(euGdppc, dim = 1) <- euFitRegion
    fitCountries <- setdiff(countries, euMembers)
    gdppcFit <- mbind(gdppc[fitCountries, , ], euGdppc)

    fit <- toolFitEndUseShares(observed, gdppcFit, estimator = "within")

    if (subtype == "regionalLimit") {
      return(list(
        x = fit$limit,
        weight = NULL,
        unit = 1,
        isocountries = FALSE,
        description = paste(
          "Steel end-use split at high GDP per capita, from a fit of national statistics on GDP per capita",
          "(additive log-ratios, country fixed effects)."
        ),
        note = "dimensions: (End Use,value)"
      ))
    }

    shares <- fit$shares[fitCountries, years, ]
    euShares <- fit$shares[euFitRegion, years, ]
    x <- new.magpie(countries, years, getItems(shares, dim = 3), sets = getSets(shares))
    x[fitCountries, , ] <- shares
    for (country in euMembers) {
      x[country, , ] <- setItems(euShares, dim = 1, country)
    }

    weight <- production
    weight[weight <= 0] <- 1e-9
    weight <- magpie_expand(collapseDim(weight, dim = 3), x)

    return(list(
      x = x,
      weight = weight,
      unit = 1,
      description = paste(
        "Steel end-use split from national statistics (EUROFER, USGS/AISI, JISF, Aco Brasil, Ministry of",
        "Steel India, RBA/BHP/MPI for China, KOSA, CANACERO), fitted on GDP per capita (additive log-ratios,",
        "country fixed effects). Observed values kept; country deviations from the fit fade out (20 a)",
        "outside the observed years. EU27/EU28 statistics assigned to all EU27 countries and the UK."
      ),
      note = "dimensions: (Historical Time,Region,End Use,value)",
      min = 0,
      max = 1
    ))
  }

  if (subtype %in% c("regional", "regionalLimit")) {
    return(.regionalSectorSplits(subtype))
  }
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
    stop("Invalid subtype -- supported subtypes are high, medium, low, regional and regionalLimit")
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
