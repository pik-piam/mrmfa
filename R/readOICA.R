#' Read OICA motor vehicle production by country and vehicle type
#'
#' OICA (International Organization of Motor Vehicle Manufacturers), production statistics
#' (OICA correspondents survey), \url{https://www.oica.net/production-statistics/}, 1999-2025.
#' Values were extracted from the yearly OICA PDF tables; each value carries the PDF URL and
#' access date in \code{production.csv}, see \code{README.md} of the source folder.
#'
#' Only country rows (ISO3 codes) of the four vehicle types are read; the "All vehicles" table,
#' regional aggregates and double-count rows are dropped. For some countries and years OICA
#' reports all commercial vehicles in one row of the light commercial vehicle or heavy truck
#' table (qualifier e.g. "ALL CVs", "(LCV, HCV)"); these rows are returned as
#' "Commercial vehicles".
#'
#' @author Jakob Duerrwaechter
#' @return magpie object of the number of vehicles produced (country x year x vehicle type).
readOICA <- function() {
  data <- utils::read.csv(file.path("v1", "production.csv"), stringsAsFactors = FALSE)
  vehicleTypes <- c("Passenger cars", "Light commercial vehicles", "Heavy trucks", "Buses and coaches")
  data <- data[grepl("^[A-Z]{3}$", data$country) & data$vehicle_type %in% vehicleTypes, ]

  combinedPattern <- "row qualifier: (ALL CVs|al CVs|\\(LCV AND HCV\\)|\\(LCV, HCV\\)|\\(LCV, HCV, BC\\))"
  isCombined <- grepl(combinedPattern, data$note) &
    data$vehicle_type %in% c("Light commercial vehicles", "Heavy trucks")
  data$vehicle_type[isCombined] <- "Commercial vehicles"

  data <- stats::aggregate(value ~ country + year + vehicle_type, data = data, FUN = sum)
  x <- as.magpie(data[, c("country", "year", "vehicle_type", "value")], spatial = 1, temporal = 2)
  getSets(x) <- c("region", "year", "vehicle")
  return(x)
}
