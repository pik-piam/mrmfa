#' Refine the four steel end-use sectors into the six end uses of the steel MFA.
#'
#' Construction is split into Buildings and Infrastructure, Transport into Automotive and
#' Other Transport. Machinery and Products are kept.
#'
#' @author Jakob Duerrwaechter
#' @param x magpie object with the items Construction, Machinery, Products and Transport as the
#' only data dimension.
#' @param subShares Optional named numeric vector with the shares of the refined items within
#' their parent sector (names Buildings, Infrastructure, Automotive, Other Transport), e.g. from
#' \link{toolStEndUseSubShares}. If NULL, the parent value is copied to its refined items, which
#' is suitable for intensive quantities like yields, recovery rates or lifetimes. Otherwise, the
#' parent value is multiplied by the shares, which is suitable for end-use splits.
#' @return magpie object with the items Buildings, Infrastructure, Machinery, Products,
#' Automotive and Other Transport.
#' @examples
#' \dontrun{
#' toolStRefineEndUses(recoveryRate)
#' toolStRefineEndUses(sectorSplit, subShares = toolStEndUseSubShares())
#' }
toolStRefineEndUses <- function(x, subShares = NULL) {
  refinement <- list(
    "Construction" = c("Buildings", "Infrastructure"),
    "Machinery" = "Machinery",
    "Products" = "Products",
    "Transport" = c("Automotive", "Other Transport")
  )
  missingParents <- setdiff(names(refinement), getItems(x, dim = 3))
  if (length(missingParents) > 0) {
    stop("x lacks the end-use sectors ", paste(missingParents, collapse = ", "), ".")
  }
  refinedItems <- unlist(refinement[lengths(refinement) > 1], use.names = FALSE)
  if (!is.null(subShares) && !all(refinedItems %in% names(subShares))) {
    stop("subShares must contain the items ", paste(refinedItems, collapse = ", "), ".")
  }

  dimName <- getSets(x, fulldim = FALSE)[3]
  refined <- lapply(names(refinement), function(parent) {
    out <- toolCopyItem(x[, , parent], newItems = refinement[[parent]], newDim = dimName)
    if (!is.null(subShares) && length(refinement[[parent]]) > 1) {
      for (item in refinement[[parent]]) {
        out[, , item] <- out[, , item] * subShares[[item]]
      }
    }
    return(out)
  })
  return(mbind(refined))
}
