#' Calculate share of the total floorspace stock that is unoccupied
#'
#' Occupied floorspace data (e.g. floorspace per capita) is scaled up to the total stock by
#' dividing by (1 - share).
#' Residential: share of the residential stock that is not permanently occupied, including
#' vacant dwellings and second (seasonal/holiday) homes.
#' Data priority: Odyssee (total minus permanently occupied
#' dwellings), OECD Affordable Housing Database (vacant plus holiday homes),
#' floorspace-weighted average for all remaining countries, manual value for China.
#' Commercial: manual expert assumption of 20% for China and 5% for all other countries.
#'
#' @param reference_year Year of the floorspace used as aggregation weight,
#' usually the last historical year of the cement model.
#' @author Bennet Weiss
calcCeUnoccupiedFloorspaceShare <- function(reference_year) {
  "!# @mainsource Odyssee"
  floorspace <- calcOutput("CeFloorspace", aggregate = FALSE, smooth = TRUE)[, reference_year, ]
  weight <- collapseDim(floorspace, dim = 2)
  weight_residential <- weight[, , "Residential"]

  # ------------- Residential -------------
  # Odyssee: share of dwellings that are not permanently occupied, latest available year since 2000
  odyssee <- readSource("Odyssee", subtype = "260305")
  odyssee <- odyssee[, getYears(odyssee, as.integer = TRUE) >= 2000, c("nbrlog", "nbrlpr")]
  share_odyssee_years <- 1 - odyssee[, , "nbrlpr"] / odyssee[, , "nbrlog"]
  # some countries (e.g. LTU) mostly report total stock as permanently occupied stock
  share_odyssee_years[share_odyssee_years < 0.01] <- NA
  # use the latest available value of each country
  share_residential <- magpply(share_odyssee_years, function(x) {
    available <- which(!is.na(x))
    if (length(available) == 0) NA else x[max(available)]
  }, MARGIN = 1)

  # OECD: vacant dwellings plus seasonal/holiday homes
  share_oecd <- readSource("OECDAffordableHousingDatabase", subtype = "both") / 100
  share_residential[is.na(share_residential)] <- share_oecd[is.na(share_residential)]

  # set rest of world to floorspace-weighted average of available data
  share_residential[is.na(share_residential)] <- dimSums(share_residential * weight_residential, dim = 1, na.rm = TRUE) /
    sum(weight_residential[!is.na(share_residential)])

  # set China manually. The urban unused rate of 17.4% from Zheng et al. (2025) as lower bound.
  # Zheng, H., Zhang, R., Yin, X. et al.
  # Unused housing in urban China and its carbon emission impact.
  # Nat Commun 16, 1985 (2025). https://doi.org/10.1038/s41467-025-57217-7
  # It only counts dwellings sold at least two years earlier and never occupied, in 56 major cities.
  # It excludes developer inventory, previously occupied vacant dwellings, second homes, smaller
  # cities and rural housing. We use an estimate of 20%
  share_residential["CHN", , ] <- 0.2

  # ------------- Commercial -------------
  # manual expert assumption
  share_commercial <- new.magpie(cells_and_regions = getItems(share_residential, dim = 1), years = NULL, fill = 0.05)
  share_commercial["CHN", , ] <- 0.2

  share <- mbind(
    setNames(share_residential, "Residential"),
    setNames(share_commercial, "Commercial")
  )
  share <- share[getItems(weight, dim = 1), , ]

  unit <- "ratio"
  description <- paste0(
    c(
      "Share of the total floorspace stock that is unoccupied.",
      "Total stock = occupied floorspace / (1 - share).",
      "Residential: share of stock that is not permanently occupied (vacant dwellings and second homes).",
      "Europe based on:",
      "Odyssee database, total stock of dwellings minus stock of permanently occupied dwellings,",
      "https://odyssee.enerdata.net/database/",
      "Other OECD countries based on:",
      "OECD (2024), OECD Affordable Housing Database - indicator HM1.1. Housing stock and construction,",
      "https://oe.cd/ahd",
      "Rest of world (except China): floorspace-weighted average of the above.",
      "China: 20%, set manually based on urban and rural estimates:",
      "Zheng, H., Zhang, R., Yin, X. et al.",
      "Unused housing in urban China and its carbon emission impact.",
      "Nat Commun 16, 1985 (2025). https://doi.org/10.1038/s41467-025-57217-7",
      "(17.4% unused in 56 major cities, lower bound for whole China).",
      "Commercial: manual expert assumption, 20% for China and 5% for all other countries."
    ),
    collapse = "\n"
  )
  note <- "dimensions: (Region,Common End Use,value)"

  output <- list(
    x = share,
    weight = weight,
    unit = unit,
    description = description,
    note = note,
    min = 0,
    max = 1
  )
  return(output)
}
