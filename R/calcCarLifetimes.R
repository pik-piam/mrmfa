#' Calculate regional mean lifetimes of cars
#'
#' Mean lifetimes of passenger cars by country, constant over time, from
#' \code{readProductLifetimesLiterature(subtype = "cars")}:
#' \itemize{
#'   \item European countries covered by Held et al. (2021): the mean of their 31-country sample
#'     (21.8 a). The country values are not used, since they reflect the trade of used cars between
#'     these countries (exports are not corrected, e.g. Germany 14.8 a, Poland 35.1 a), which
#'     cancels at the level of world regions.
#'   \item USA: ORNL Transportation Energy Data Book (median, used as mean).
#'   \item China: Li et al. (2020).
#'   \item All other countries: 21 a (expert guess, motivated by the high age of used cars imported
#'     into low- and middle-income countries, UNEP 2020: Used vehicles and the environment).
#' }
#' Applied to all road vehicles, including trucks and buses.
#'
#' @author Jakob Duerrwaechter
#' @return List with magpie object of mean lifetimes in years (country) and metadata.
calcCarLifetimes <- function() {
  defaultLifetime <- 21
  europeanMean <- "EUR31"

  literature <- readSource("ProductLifetimesLiterature", subtype = "cars", convert = FALSE)
  literatureMean <- collapseDim(literature[, , "mean"], dim = 3)
  literatureRegions <- getItems(literature, dim = 1)
  if (!europeanMean %in% literatureRegions) stop("Car lifetimes lack the European mean ", europeanMean, ".")
  ownValueCountries <- c("USA", "CHN")
  europeanCountries <- setdiff(literatureRegions, c(europeanMean, ownValueCountries))

  countries <- names(getISOlist())
  x <- new.magpie(countries, NULL, "mean", fill = defaultLifetime, sets = c("region", "year", "variable"))
  x[europeanCountries, , ] <- as.numeric(literatureMean[europeanMean, , ])
  for (country in intersect(ownValueCountries, literatureRegions)) {
    x[country, , ] <- as.numeric(literatureMean[country, , ])
  }

  population <- calcOutput("CoPopulation", scenarios = "SSP2", smooth = TRUE, aggregate = FALSE)
  weight <- collapseDim(population[countries, 2020, ], dim = 2:3)
  weight[weight <= 0] <- 1e-9
  getSets(weight) <- c("region", "year", "variable")
  weight <- setNames(weight, "mean")

  return(list(
    x = x,
    weight = weight,
    unit = "a",
    description = paste(
      "Mean lifetime of cars, constant over time. European countries: mean of Held et al. (2021);",
      "USA: ORNL Transportation Energy Data Book Ed. 41 (median); China: Li et al. (2020);",
      "other countries: 21 a, expert guess based on the age of imported used cars (UNEP 2020)."
    ),
    note = "dimensions: (Region,value)",
    min = 0
  ))
}
