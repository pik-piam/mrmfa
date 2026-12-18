#' Read regional product lifetimes from the literature
#'
#' Literature values of mean product lifetimes, compiled in \code{lifetimes.csv} with citation,
#' DOI or URL and access date per value (see \code{README.md} of the source folder).
#'
#' \describe{
#'   \item{cars}{Mean lifetimes of passenger cars by country or country group, without time:
#'     Held et al. (2021), \doi{10.1186/s12544-020-00464-0} (31 European countries and their
#'     mean, code EUR31; stock year 2016); ORNL Transportation Energy Data Book, Edition 41 (USA,
#'     median, used as mean); Li et al. (2020), \doi{10.3390/su12041455} (China). Data dimensions
#'     mean and std (NA where not published).}
#'   \item{ships}{Average age at demolition of tankers, dry bulk carriers, container ships and
#'     general cargo ships, world, 2001-2006, UNCTAD Review of Maritime Transport 2007.}
#' }
#'
#' @author Jakob Duerrwaechter
#' @param subtype "cars" or "ships".
#' @return magpie object of lifetimes in years.
readProductLifetimesLiterature <- function(subtype = "cars") {
  data <- utils::read.csv(file.path("v1", "lifetimes.csv"), stringsAsFactors = FALSE)
  data <- data[!is.na(data$value), ]

  if (subtype == "cars") {
    cars <- data[data$product == "Passenger cars" & data$statistic %in% c("mean", "median"), ]
    # country codes, and the code before the bracket for the mean of the Held et al. sample
    cars$region <- sub(" .*$", "", cars$region)
    cars <- cars[grepl("^[A-Z]{3}$", cars$region) | cars$region == "EUR31", ]
    if (anyDuplicated(cars$region)) {
      stop("More than one car lifetime per region in lifetimes.csv.")
    }
    long <- rbind(
      data.frame(region = cars$region, variable = "mean", value = cars$value),
      data.frame(region = cars$region, variable = "std", value = cars$std)
    )
    x <- as.magpie(long, spatial = 1)
  } else if (subtype == "ships") {
    ships <- data[startsWith(data$product, "Ships") & data$region == "WLD", ]
    ships$product <- sub("^Ships: ", "", ships$product)
    x <- as.magpie(ships[, c("region", "year", "product", "value")], spatial = 1, temporal = 2)
  } else {
    stop("Unknown subtype: ", subtype)
  }
  return(x)
}
