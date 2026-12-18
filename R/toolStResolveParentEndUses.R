#' Split the parent sectors Construction and Transport of observed steel end-use shares
#'
#' Observed shares may contain the parent sectors Construction (Buildings + Infrastructure) and
#' Transport (Automotive + Other Transport) where the source gives no split. They are split with
#' the region's own mean sub-share from the years in which it reports both sub-sectors
#' (e.g. Japan, India, China), and with the default sub-shares otherwise.
#'
#' @author Jakob Duerrwaechter
#' @param x magpie object (region x year x end use) with the items Buildings, Infrastructure,
#' Construction, Machinery, Products, Automotive, Other Transport and Transport; NA for
#' region-years without observation.
#' @param defaultSubShares named vector with the shares of Buildings and Infrastructure in
#' Construction and of Automotive and Other Transport in Transport (see
#' \link{toolStEndUseSubShares}).
#' @return magpie object with the six end uses Buildings, Infrastructure, Machinery, Products,
#' Automotive and Other Transport.
toolStResolveParentEndUses <- function(x, defaultSubShares) {
  parents <- list(
    "Construction" = c("Buildings", "Infrastructure"),
    "Transport" = c("Automotive", "Other Transport")
  )
  endUses <- c("Buildings", "Infrastructure", "Machinery", "Products", "Automotive", "Other Transport")
  missingItems <- setdiff(c(endUses, names(parents)), getItems(x, dim = 3))
  if (length(missingItems) > 0) stop("x lacks the items ", paste(missingItems, collapse = ", "), ".")

  out <- x[, , endUses]
  for (parent in names(parents)) {
    children <- parents[[parent]]
    first <- as.array(x[, , children[1]])[, , 1]
    second <- as.array(x[, , children[2]])[, , 1]
    first <- matrix(first, nrow = nregions(x))
    second <- matrix(second, nrow = nregions(x))
    reportsBoth <- !is.na(first) & first > 0 & !is.na(second) & second > 0
    ownShare <- vapply(seq_len(nregions(x)), function(i) {
      both <- reportsBoth[i, ]
      if (any(both)) mean(first[i, both] / (first[i, both] + second[i, both])) else NA_real_
    }, numeric(1))
    defaultShare <- defaultSubShares[[children[1]]] / sum(defaultSubShares[children])
    share <- ifelse(is.na(ownShare), defaultShare, ownShare)
    parentValue <- x[, , parent]
    out[, , children[1]] <- out[, , children[1]] + setNames(parentValue * share, children[1])
    out[, , children[2]] <- out[, , children[2]] + setNames(parentValue * (1 - share), children[2])
  }
  return(out)
}
