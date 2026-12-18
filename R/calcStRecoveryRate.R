#' calculate Steel Recovery Rate
#'
#' @author Merlin Jo Hosak, Jakob Duerrwaechter

#' @description
#' Function to load steel recovery rate data for the six end uses of the steel MFA.
#' The data is given for the four main end-use sectors (construction, machinery, products,
#' transport); the refined end uses inherit the value of their parent sector (assumption),
#' see \link{toolStRefineEndUses}.

#' @param subtype Subtype of steel recovery rate data to load. Currently only
#' 'WorldSteel' is available, see
#' \link{readWorldSteelParameters} for details.
#'
calcStRecoveryRate <- function(subtype) {
  # ---- list all available subtypes with functions doing all the work ----
  switchboard <- list(
    "WorldSteel" = function() {
      ws <- readSource("WorldSteelParameters", subtype = "recoveryRate")
      ws <- toolStRefineEndUses(ws)

      final <- list(
        x = ws,
        weight = NULL,
        unit = 1,
        isocountries = FALSE,
        description = paste(
          "World Steel Association steel scrap recovery rate.",
          "Refined end uses inherit the value of their parent sector (assumption)."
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
