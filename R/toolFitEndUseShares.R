#' Fit end-use shares to GDP per capita and fill country-years without observations.
#'
#' Observed end-use shares (complete compositions) are transformed to additive log-ratios relative
#' to the last end use. For each log-ratio, a linear relation to log GDP per capita is fitted, with
#' one of two estimators:
#' \describe{
#'   \item{within}{country fixed effects; the slope follows changes over time within countries,
#'     and the common intercept is the mean of the country effects. Without within-country
#'     variation, the between estimator is used instead.}
#'   \item{between}{regression of the country means of the log-ratios on the country means of log
#'     GDP per capita; the slope follows differences between countries only. Suitable where
#'     changes over time within countries reflect other drivers (e.g. housing cycles).}
#' }
#'
#' Observed values are kept. For country-years without observation, the common curve is shifted
#' by the country's deviation from it: linearly interpolated between observed years, and fading
#' out exponentially with the distance to the nearest observation outside the observed period.
#' Countries without any observation follow the common curve.
#'
#' @author Jakob Duerrwaechter
#' @param observed magpie object (country x year x end use) of shares; NA where not observed.
#' Country-years with any NA are treated as unobserved; complete compositions are normalised to
#' sum to one. Its countries and years must be contained in \code{gdppc}.
#' @param gdppc magpie object (country x year) of GDP per capita; defines the output resolution.
#' @param gdppcLimit GDP per capita at which the limit shares are evaluated.
#' @param estimator "within" or "between", see details.
#' @param fadeYears e-folding time in years of the country deviation outside the observed period.
#' @param minShare lower bound applied to observed shares before the log-ratio transform.
#' @return list with \code{shares} (magpie object, country x year x end use), \code{limit}
#' (magpie object of the common-curve shares at \code{gdppcLimit}), \code{slope} (slopes of the
#' log-ratios over log GDP per capita) and \code{deviation} (data frame with the number of
#' observations and the maximum absolute deviation of observed shares from the common curve per
#' country).
toolFitEndUseShares <- function(observed, gdppc, gdppcLimit = 60000, estimator = "within",
                                fadeYears = 20, minShare = 1e-6) {
  estimator <- match.arg(estimator, c("within", "between"))
  endUses <- getItems(observed, dim = 3)
  if (length(endUses) < 2) {
    stop("observed must contain at least two end uses.")
  }
  countries <- getItems(gdppc, dim = 1)
  years <- getYears(gdppc, as.integer = TRUE)
  yearNames <- getYears(gdppc)
  if (!all(getItems(observed, dim = 1) %in% countries) || !all(getYears(observed) %in% yearNames)) {
    stop("The countries and years of observed must be contained in gdppc.")
  }

  shares <- array(NA_real_, dim = c(length(countries), length(years), length(endUses)),
                  dimnames = list(countries, yearNames, endUses))
  shares[getItems(observed, dim = 1), getYears(observed), ] <- as.array(observed)[, , endUses, drop = FALSE]
  isObserved <- apply(!is.na(shares), c(1, 2), all)
  if (sum(isObserved) == 0) {
    stop("observed contains no complete composition.")
  }
  logGdp <- matrix(log(as.array(gdppc)[countries, yearNames, 1]), nrow = length(countries),
                   dimnames = list(countries, yearNames))

  # normalised compositions, NA for country-years without complete observation
  isObservedByItem <- array(isObserved, dim = dim(shares))
  shares[!isObservedByItem] <- NA
  normalised <- shares / array(apply(shares, c(1, 2), sum), dim = dim(shares))
  bounded <- pmax(shares, minShare)
  bounded <- bounded / array(apply(bounded, c(1, 2), sum), dim = dim(shares))

  # additive log-ratios relative to the last end use
  nRatios <- length(endUses) - 1
  logRatios <- log(bounded[, , seq_len(nRatios), drop = FALSE] /
                     array(bounded[, , length(endUses)], dim = c(dim(shares)[1:2], nRatios)))

  observations <- which(isObserved, arr.ind = TRUE)
  fitData <- data.frame(
    country = countries[observations[, 1]],
    logGdp = logGdp[observations]
  )
  hasWithinVariation <- any(tapply(fitData$logGdp, fitData$country, function(v) length(unique(v)) > 1))
  useWithin <- estimator == "within" && hasWithinVariation

  slope <- intercept <- stats::setNames(numeric(nRatios), endUses[seq_len(nRatios)])
  curve <- logRatios
  deviation <- logRatios
  for (k in seq_len(nRatios)) {
    fitData$y <- logRatios[, , k][observations]
    if (useWithin) {
      fit <- stats::lm(y ~ logGdp + country - 1, data = fitData)
      slope[k] <- stats::coef(fit)[["logGdp"]]
      intercept[k] <- mean(stats::coef(fit)[grep("^country", names(stats::coef(fit)))])
    } else {
      countryMeans <- stats::aggregate(cbind(y, logGdp) ~ country, data = fitData, FUN = mean)
      fit <- stats::lm(y ~ logGdp, data = countryMeans)
      slope[k] <- if (is.na(stats::coef(fit)[["logGdp"]])) 0 else stats::coef(fit)[["logGdp"]]
      intercept[k] <- mean(countryMeans$y - slope[k] * countryMeans$logGdp)
    }
    curve[, , k] <- intercept[k] + slope[k] * logGdp
    deviation[, , k] <- logRatios[, , k] - curve[, , k]
  }

  # country deviation from the common curve for all years
  for (iCountry in seq_along(countries)) {
    for (k in seq_len(nRatios)) {
      deviation[iCountry, , k] <- toolFadeDeviation(
        years = years,
        observedYears = years[isObserved[iCountry, ]],
        observedDeviation = deviation[iCountry, isObserved[iCountry, ], k],
        fadeYears = fadeYears
      )
    }
  }

  .toShares <- function(ratios) {
    expRatios <- exp(ratios)
    denominator <- 1 + rowSums(matrix(expRatios, ncol = nRatios))
    out <- cbind(matrix(expRatios, ncol = nRatios), 1) / denominator
    colnames(out) <- endUses
    return(out)
  }

  fitted <- array(.toShares(matrix(curve + deviation, ncol = nRatios)), dim = dim(shares), dimnames = dimnames(shares))
  # keep observations exactly (normalised)
  fitted[isObservedByItem] <- normalised[isObservedByItem]

  commonCurve <- array(.toShares(matrix(curve, ncol = nRatios)), dim = dim(shares), dimnames = dimnames(shares))
  deviationTable <- do.call(rbind, lapply(unique(fitData$country), function(country) {
    observedYears <- isObserved[country, ]
    difference <- fitted[country, observedYears, , drop = FALSE] - commonCurve[country, observedYears, , drop = FALSE]
    data.frame(country = country, nObservations = sum(observedYears), maxAbsDeviation = max(abs(difference)))
  }))

  out <- as.magpie(fitted, spatial = 1, temporal = 2)
  getSets(out) <- c(getSets(gdppc, fulldim = FALSE)[1:2], getSets(observed, fulldim = FALSE)[3])
  limit <- new.magpie("GLO", names = endUses, sets = getSets(out, fulldim = FALSE),
                      fill = .toShares(matrix(intercept + slope * log(gdppcLimit), ncol = nRatios))[1, ])

  return(list(shares = out, limit = limit, slope = slope, deviation = deviationTable))
}
