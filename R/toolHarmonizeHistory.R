#' Harmonize the history of all scenarios
#'
#' Replaces all years up to \code{lastHistYear} in every scenario by the values of
#' \code{refScenario}. To avoid a derivative discontinuity at the transition, each non-reference
#' scenario is faded from the reference trajectory to its own trajectory over \code{fadeLength}
#' years using the smootherstep polynomial \eqn{w(t) = 6t^5 - 15t^4 + 10t^3}, whose first and
#' second derivatives vanish at both endpoints. The blended curve therefore matches the slope of
#' the shared history at the start of the fade window and the slope of the scenario-specific
#' trajectory at its end, yielding a C2 transition.
#'
#' @param x A magpie object with a 'scenario' dimension.
#' @param lastHistYear Integer or NULL. Last year considered historical (see \link{toolLastCommonYear}).
#' NULL means there is no shared history. If it is at or after the last year of \code{x}, all
#' scenarios are replaced by \code{refScenario}.
#' @param refScenario Character. Name of the scenario whose values define the shared history.
#' @param fadeLength Integer > 0. Length of the transition window in years.
#' 1 produces a hard splice, which is generally discontinuous. Ignored if there is no year after
#' \code{lastHistYear}.
#' @return Magpie object with scenario-independent history. Unchanged if \code{x} has no
#' 'scenario' dimension, a single scenario, or \code{lastHistYear} is NULL.
#' @author Bennet Weiss
toolHarmonizeHistory <- function(x, lastHistYear, refScenario = "SSP2", fadeLength = 10) {
  # nothing to harmonize
  if (is.null(lastHistYear) || !"scenario" %in% getSets(x)) {
    return(x)
  }
  scens <- getItems(x, dim = "scenario")
  if (length(scens) <= 1) {
    return(x)
  }

  if (!isTRUE(is.numeric(lastHistYear) && length(lastHistYear) == 1 && !is.na(lastHistYear))) {
    stop("lastHistYear must be NULL or a single year.")
  }
  if (!refScenario %in% scens) {
    stop(
      "refScenario '", refScenario, "' not found in dimension 'scenario'. Available: ", paste(scens, collapse = ", ")
    )
  }
  years <- getYears(x, as.integer = TRUE)
  if (min(years) > lastHistYear) {
    warning("No years <= lastHistYear (", lastHistYear, ") in data. Returning unchanged object.")
    return(x)
  }
  if (lastHistYear >= max(years)) {
    warning("lastHistYear >= last data year. All scenarios are replaced by refScenario values.")
    fadeLength <- 1 # no fade window, value irrelevant
  }
  if (!isTRUE(is.numeric(fadeLength) && length(fadeLength) == 1 && fadeLength > 0)) {
    stop("fadeLength must be a single positive number (larger than 0).")
  }

  tNorm <- pmax(0, pmin(1, (years - lastHistYear) / fadeLength))
  w <- new.magpie(years = years, fill = toolSmootherstep(tNorm))

  sel_refScen <- list(scenario = refScenario)
  for (s in setdiff(scens, refScenario)) {
    # overwrite hist period with refScen, then fade from reference to scenario-specific trajectory
    x[, , s] <- (1 - w) * x[, , sel_refScen] + w * x[, , s]
  }
  return(x)
}
