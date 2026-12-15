#' Smootherstep polynomial
#'
#' C2 transition from 0 to 1 on [0, 1]: \eqn{w(t) = 6t^5 - 15t^4 + 10t^3}.
#' Its first and second derivatives vanish at both endpoints, so a blend
#' \eqn{(1 - w) a + w b} matches the slope of \eqn{a} at the start and the slope of \eqn{b} at the end.
#'
#' @param t Numeric in [0, 1].
#' @return Numeric of the same length as \code{t}.
#' @author Bennet Weiss
toolSmootherstep <- function(t) {
  6 * t^5 - 15 * t^4 + 10 * t^3
}
