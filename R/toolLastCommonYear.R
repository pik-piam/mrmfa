#' Last year of the history shared by all scenarios
#'
#' Detects the leading run of years for which all scenarios in \code{x} have identical values
#' and returns its last year. Missing values are considered identical if they are missing in all
#' scenarios.
#'
#' @param x A magpie object with a 'scenario' dimension.
#' @return Integer. The last year up to which all scenarios are identical. NULL if \code{x} has
#' no 'scenario' dimension, contains a single scenario, or the scenarios already differ in the
#' first year.
#' @author Bennet Weiss
toolLastCommonYear <- function(x) {
  if (!"scenario" %in% getSets(x)) {
    return(NULL)
  }
  scens <- getItems(x, dim = "scenario")
  if (length(scens) <= 1) {
    return(NULL)
  }

  years <- getYears(x, as.integer = TRUE)
  refValues <- as.array(x[, , list(scenario = scens[1])])
  isCommonYear <- rep(TRUE, length(years))
  for (otherScen in scens[-1]) {
    otherValues <- as.array(x[, , list(scenario = otherScen)])
    isEqual <- refValues == otherValues | (is.na(refValues) & is.na(otherValues))
    isCommonYear <- isCommonYear & apply(isEqual, 2, function(values) isTRUE(all(values)))
  }

  firstDifferentYear <- match(FALSE, isCommonYear)
  if (is.na(firstDifferentYear)) {
    return(max(years))
  }
  if (firstDifferentYear == 1) {
    return(NULL)
  }
  return(years[firstDifferentYear - 1])
}
