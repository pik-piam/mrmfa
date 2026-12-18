#' Extend deviations observed in some years to all years.
#'
#' Between observed years, the deviation is interpolated linearly. Outside the observed period,
#' the deviation of the nearest observed year decays exponentially with the distance to it.
#' Without observations, the deviation is zero.
#'
#' @author Jakob Duerrwaechter
#' @param years integer vector of all years.
#' @param observedYears integer vector of the observed years (sorted, subset of \code{years}).
#' @param observedDeviation numeric vector of the deviations in \code{observedYears}.
#' @param fadeYears e-folding time in years of the decay outside the observed period.
#' @return numeric vector of deviations for all \code{years}.
#' @seealso \link{toolFitEndUseShares}
toolFadeDeviation <- function(years, observedYears, observedDeviation, fadeYears) {
  if (length(observedYears) == 0) {
    return(rep(0, length(years)))
  }
  first <- min(observedYears)
  last <- max(observedYears)
  deviation <- numeric(length(years))
  inside <- years >= first & years <= last
  deviation[inside] <- if (length(observedYears) > 1) {
    stats::approx(observedYears, observedDeviation, xout = years[inside])$y
  } else {
    observedDeviation
  }
  before <- years < first
  after <- years > last
  deviation[before] <- observedDeviation[1] * exp(-(first - years[before]) / fadeYears)
  deviation[after] <- observedDeviation[length(observedDeviation)] * exp(-(years[after] - last) / fadeYears)
  return(deviation)
}
