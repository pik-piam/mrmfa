#' Read national statistics of material use by end-use sector
#'
#' National and regional statistics of material use by reported market category, compiled from
#' industry associations, statistical offices and secondary reports in \code{<subtype>.csv}, with
#' citation, URL and access date per value (see \code{<subtype>_README.md} of the source folder).
#' \describe{
#'   \item{steel}{EUROFER (EU27/EU28), worldsteel (WLD), USGS/AISI (USA), JISF (JPN), Aco Brasil
#'     (BRA), Ministry of Steel and Joint Plant Committee (IND), RBA, BHP and MPI figures quoted in
#'     the press (CHN), KOSA (KOR), CANACERO (MEX).}
#'   \item{cement}{Additions to the cement sources already in mrmfa: PCA (USA), CEMBUREAU (EU27,
#'     years not in \link{readCEMBUREAU2025}), VDZ (DEU, years not in \link{readVDZ2022}), Oficemen
#'     (ESP), French cement bodies via The Shift Project (FRA), SNIC (BRA 2019), CERIK (KOR,
#'     model-based).}
#' }
#'
#' The reported categories are mapped to model items with \code{endusemapping<Material>Statistics.csv}
#' (mrmfa, sectoral mappings). A category can be split across items with fixed weights; unallocated
#' channels (service centres, dealers, exports, unknown) are dropped, i.e. reallocated pro rata.
#' Steel: the items Construction and Transport denote the parent sectors where the source gives no
#' split; they are resolved in \code{calcStSectorSplits}. The item BuildingsIfInfrastructure becomes
#' Buildings if the same breakdown reports a category mapped entirely to Infrastructure, and
#' Construction otherwise. Cement: the item Buildings (e.g. renovation) is split pro rata between
#' Residential and Non-Residential of the same breakdown; the original-language part of category
#' names in brackets is ignored in the matching.
#'
#' A breakdown is one source and unit for a region and year. It is used if it has enough
#' categories (steel: four, cement: three) and, for shares, if the reported shares sum to
#' 0.95-1.05. Breakdowns listed in \code{endusemapping<Material>StatisticsExcluded.csv} (year
#' "all": all years) are not used. If several breakdowns remain for a region and year, the one
#' with the most categories is used, and shares are preferred over tonnages on a tie (some
#' EUROFER tonnages are inconsistent with the shares).
#'
#' Regions are ISO3 codes and EU27, EU28 and WLD, so there is no convert function: read with
#' \code{convert = FALSE}.
#'
#' @author Jakob Duerrwaechter
#' @param subtype "steel" or "cement".
#' @return magpie object of end-use shares (region x year x item), summing to one per region and
#' year; NA for region-years without a breakdown.
readEndUseStatisticsNational <- function(subtype = "steel") {
  settings <- list(
    steel = list(
      items = c("Buildings", "Infrastructure", "Construction", "Machinery", "Products",
                "Automotive", "Other Transport", "Transport"),
      minCategories = 4, mapping = "endusemappingSteelStatistics"
    ),
    cement = list(
      items = c("Residential", "Non-Residential", "Civil Engineering"),
      minCategories = 3, mapping = "endusemappingCementStatistics"
    )
  )
  if (!subtype %in% names(settings)) stop("Unknown subtype: ", subtype)
  # split the item Buildings pro rata between Residential and Non-Residential per region and year
  .splitBuildingsProRata <- function(shares) {
    wide <- stats::reshape(shares, idvar = c("country", "year"), timevar = "Item", direction = "wide")
    names(wide) <- sub("^value\\.", "", names(wide))
    for (item in c("Residential", "Non-Residential", "Buildings")) {
      if (!item %in% names(wide)) wide[[item]] <- 0
      wide[[item]][is.na(wide[[item]])] <- 0
    }
    buildings <- wide$Residential + wide$`Non-Residential`
    hasSplit <- buildings > 0
    wide$Residential[hasSplit] <- wide$Residential[hasSplit] *
      (1 + wide$Buildings[hasSplit] / buildings[hasSplit])
    wide$`Non-Residential`[hasSplit] <- wide$`Non-Residential`[hasSplit] *
      (1 + wide$Buildings[hasSplit] / buildings[hasSplit])
    if (any(!hasSplit & wide$Buildings > 0)) stop("Buildings cannot be split without residential and non-residential.")
    wide$Buildings <- NULL
    long <- stats::reshape(wide, direction = "long", varying = setdiff(names(wide), c("country", "year")),
                           v.names = "value", timevar = "Item",
                           times = setdiff(names(wide), c("country", "year")), idvar = c("country", "year"))
    return(long[, c("country", "year", "Item", "value")])
  }
  items <- settings[[subtype]]$items
  shareTolerance <- 0.05

  data <- utils::read.csv(file.path("v1", paste0(subtype, ".csv")), stringsAsFactors = FALSE, encoding = "UTF-8")
  mapping <- toolGetMapping(paste0(settings[[subtype]]$mapping, ".csv"), type = "sectoral", where = "mrmfa")
  excluded <- toolGetMapping(paste0(settings[[subtype]]$mapping, "Excluded.csv"), type = "sectoral", where = "mrmfa")

  if (subtype == "cement") data$category <- sub(" \\(.*\\)$", "", data$category)
  data$mappingRegion <- ifelse(data$country %in% c("EU27", "EU28"), "EU", data$country)
  isExcluded <- Reduce(`|`, lapply(seq_len(nrow(excluded)), function(i) {
    isYear <- excluded$Year[i] == "all" | as.character(data$year) == as.character(excluded$Year[i])
    data$country == excluded$Region[i] & isYear & startsWith(data$source, excluded$Source[i])
  }), FALSE)
  data <- data[!isExcluded, ]

  unmapped <- setdiff(paste(data$mappingRegion, data$category, sep = ": "),
                      paste(mapping$Region, mapping$Category, sep = ": "))
  if (length(unmapped) > 0) stop("Unmapped categories: ", paste(unmapped, collapse = "; "))

  # breakdown properties: number of categories and validity
  data$breakdown <- paste(data$country, data$year, data$source, data$unit, sep = " | ")
  breakdowns <- do.call(rbind, lapply(split(data, data$breakdown), function(b) {
    data.frame(breakdown = b$breakdown[1], country = b$country[1], year = b$year[1],
               isShare = b$unit[1] == "share", nCategories = length(unique(b$category)),
               total = sum(b$value))
  }))
  breakdowns <- breakdowns[breakdowns$nCategories >= settings[[subtype]]$minCategories &
                             (!breakdowns$isShare | abs(breakdowns$total - 1) <= shareTolerance), ]
  breakdowns <- breakdowns[order(breakdowns$country, breakdowns$year, -breakdowns$nCategories,
                                 -breakdowns$isShare), ]
  selected <- breakdowns$breakdown[!duplicated(breakdowns[, c("country", "year")])]

  mapped <- merge(data[data$breakdown %in% selected, ], mapping,
                  by.x = c("mappingRegion", "category"), by.y = c("Region", "Category"))
  mapped$value <- mapped$value * mapped$Weight
  hasInfrastructure <- tapply(mapped$Item == "Infrastructure" & mapped$Weight == 1, mapped$breakdown, any)
  isConditional <- mapped$Item == "BuildingsIfInfrastructure"
  mapped$Item[isConditional] <- ifelse(hasInfrastructure[mapped$breakdown[isConditional]],
                                       "Buildings", "Construction")
  mapped <- mapped[mapped$Item != "drop", ]

  shares <- stats::aggregate(value ~ country + year + Item, data = mapped, FUN = sum)
  if (subtype == "cement") shares <- .splitBuildingsProRata(shares)
  if (!all(shares$Item %in% items)) stop("Unknown items in mapping: ", setdiff(shares$Item, items))
  shares$value <- shares$value / stats::ave(shares$value, shares$country, shares$year, FUN = sum)

  shares <- shares[order(shares$country, shares$year), ]
  x <- as.magpie(shares[, c("country", "year", "Item", "value")], spatial = 1, temporal = 2)
  x <- add_columns(x, addnm = setdiff(items, getItems(x, dim = 3)), dim = 3, fill = NA)[, , items]
  # items not reported in a selected breakdown are zero
  hasData <- magpply(x, function(v) any(!is.na(v)), MARGIN = c(1, 2))
  for (item in items) {
    column <- x[, , item]
    column[is.na(column) & as.vector(hasData)] <- 0
    x[, , item] <- column
  }
  getSets(x) <- c("region", "year", "End Use")
  return(x)
}
