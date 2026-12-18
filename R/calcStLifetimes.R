#' Calc Steel Lifetimes
#' @description Function to load steel lifetimes data in years for the six end uses of the
#' steel MFA. Cooper et al. (2014) give lifetimes for the four main end-use sectors; the
#' refined end uses inherit the value of their parent sector, see \link{toolStRefineEndUses}.
#' @param subtype Subtype of steel lifetimes data to load. Currently, only
#' 'Cooper2014' is available. Other options might include Pauliuk or Wittig
#' (see respective folders).
#' @param unit 'mean' to return mean lifetimes, 'std' to return standard deviation
#' @author Merlin Jo Hosak, Jakob Duerrwaechter
#' @importFrom purrr is_empty
calcStLifetimes <- function(subtype, unit) {
  # ---- list all available subtypes with functions doing all the work ----
  switchboard <- list(
    "Cooper2014" = function() {
      cooperLifetimes <- readSource("Cooper2014")
      if (unit == "mean") {
        x <- collapseDim(mselect(cooperLifetimes, unit = "Mean"), dim = 3.2)
      } else if (unit == "std") {
        x <- collapseDim(mselect(cooperLifetimes, unit = "Standard Deviation"), dim = 3.2)
      } else {
        stop(
          "Invalid unit -- supported units are: 'mean', 'std'"
        )
      }
      x <- toolStRefineEndUses(x)
      final <- list(
        x = x,
        weight = NULL,
        unit = 1,
        isocountries = FALSE,
        description = paste(
          "Cooper 2014 Steel Lifetimes Mean & SD.",
          "Refined end uses inherit the value of their parent sector."
        ),
        note = "dimensions: (End Use,value)"
      )

      return(final)
    }
  )
  # ---- check if the subtype called is available ----
  if (is_empty(intersect(subtype, names(switchboard)))) {
    stop(
      "Invalid subtype -- supported subtypes are:",
      paste0(names(switchboard), collapse = ", ")
    )
  } else {
    # ---- load data and do whatever ----
    return(switchboard[[subtype]]())
  }
}
