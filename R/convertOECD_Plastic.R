#' Convert OECD Global Plastics Outlook Data to a MagPIE Object
#'
#' Convert OECD Global Plastics Outlook .xlsx data into a MagPIE object
#' aggregated to ISO country level
#'
#' @param x MagPIE object containing OECD_Plastic data at regional resolution.
#' @return MagPIE object of the OECD_Plastic data disaggregated to country level.
#' @author Qianzhi Zhang
#' @examples
#' \dontrun{
#' a <- convertOECD_Plastic(x)
#' }
#'
#' @importFrom magclass where getYears
#' @importFrom magpiesets findset
#' @importFrom dplyr filter
convertOECD_Plastic <- function(x) {
  # ---------------------------------------------------------------------------
  # Extract subtype information and validate
  #    - Retrieve comment string and split to derive subtype components.
  # ---------------------------------------------------------------------------
  comment_str <- getComment(x)
  parts <- strsplit(strsplit(comment_str, " ")[[1]][3], "_")[[1]]
  if (length(parts) < 3) {
    stop("Subtype in comment must have three parts, e.g. 'Use_1990-2019_region'.")
  }
  subtype <- paste(parts[1], parts[2], parts[3], sep = "_") # e.g. "Use_1990-2019_region"

  # ---------------------------------------------------------------------------
  # Disaggregate regional data to country level
  #    - Use different mappings and GDP weighting per subtype case.
  # ---------------------------------------------------------------------------
  if (subtype == "Use_1990-2019_region") {
    # GDP weights for 1990-2019
    GDP <- calcOutput("CoGDP", scenarios = "SSP2", perCapita = FALSE, aggregate = FALSE)[, paste0("y", 1990:2019), ]
    # Regional-to-country mapping
    map <- toolGetMapping("regionmappingOECDPlastic.csv", type = "regional", where = "mrmfa") %>%
      filter(.data$OECDPlasticReg != "rest")
    # Aggregate to ISO country code
    x <- toolAggregate(x,
      rel = map, dim = 1,
      from = "OECDPlasticReg", to = "CountryCode",
      weight = GDP[unique(map$CountryCode), , ]
    )
  } else if (subtype %in% c("Use_2019_region", "WasteType_2019_region")) {
    # Sectoral mappings for plastics use and manufacturing
    use_map <- toolGetMapping("structuremappingPlasticUse.csv", type = "sectoral", where = "mrmfa")
    manu_map <- toolGetMapping("structuremappingPlasticManu.csv", type = "sectoral", where = "mrmfa")
    x <- toolAggregate(x, rel = use_map, dim = 3.2, from = "Source", to = "Target")
    x <- toolAggregate(x, rel = manu_map, dim = 3.1, from = "Source", to = "Target")
    # GDP weights for 2019
    GDP2019 <- calcOutput("CoGDP", scenarios = "SSP2", perCapita = FALSE, aggregate = FALSE)[, "y2019", ]
    region_map <- toolGetMapping("regionmappingOECDPlastic.csv", type = "regional", where = "mrmfa") %>%
      filter(.data$OECDPlasticReg != "rest")
    x <- toolAggregate(x,
      rel = region_map, dim = 1,
      from = "OECDPlasticReg", to = "CountryCode",
      weight = GDP2019[unique(region_map$CountryCode), ]
    )
  } else if (subtype == "Use_1990-2019_world") {
    # Sectoral mappings for global trends
    use_map16 <- toolGetMapping("structuremappingPlasticUse_16.csv", type = "sectoral", where = "mrmfa")
    manu_map16 <- toolGetMapping("structuremappingPlasticManu_16.csv", type = "sectoral", where = "mrmfa")
    x <- toolAggregate(x, rel = use_map16, dim = 3.2, from = "Source", to = "Target")
    x <- toolAggregate(x, rel = manu_map16, dim = 3.1, from = "Source", to = "Target")
    # GDP weights for 1990-2019
    GDP <- calcOutput("CoGDP", scenarios = "SSP2", perCapita = FALSE, aggregate = FALSE)[, paste0("y", 1990:2019), ]
    region_map <- toolGetMapping("regionmappingOECDPlastic.csv", type = "regional", where = "mrmfa") %>%
      filter(.data$OECDPlasticReg != "rest")
    x <- toolAggregate(x,
      rel = region_map, dim = 1,
      from = "OECDPlasticReg", to = "CountryCode",
      weight = GDP[unique(region_map$CountryCode), , ]
    )
  } else if (subtype == "WasteEOL_1990-2019_region") {
    # GDP weights for 1990-2019
    GDP <- calcOutput("CoGDP", scenarios = "SSP2", perCapita = FALSE, aggregate = FALSE)[, paste0("y", 1990:2019), ]
    region_map <- toolGetMapping("regionmappingOECDPlastic.csv", type = "regional", where = "mrmfa") %>%
      filter(.data$OECDPlasticReg != "rest")
    x <- toolAggregate(x,
      rel = region_map, dim = 1,
      from = "OECDPlasticReg", to = "CountryCode",
      weight = GDP[unique(region_map$CountryCode), , ]
    )
  } else if (subtype %in% c("Use_1980-2060_projection", "Pop_2019-2060_projection", "WasteEOL_2019-2060_projection")) {
    # OECD Global Plastics Outlook 2022 projections: disaggregate the short-labelled
    # OECD-Outlook regions to ISO countries using population (SSP2) weights.
    pop <- calcOutput("CoPopulation", scenarios = "SSP2", aggregate = FALSE)
    region_map <- toolGetMapping("regionmappingOECDPlasticProjections.csv", type = "regional", where = "mrmfa") %>%
      filter(.data$OECDPlasticProjReg != "rest")
    x <- toolAggregate(x,
      rel = region_map, dim = 1,
      from = "OECDPlasticProjReg", to = "CountryCode",
      weight = pop[unique(region_map$CountryCode), getYears(x), ]
    )
  } else {
    # -------------------------------------------------------------------------
    # Error handling for unsupported subtypes
    # -------------------------------------------------------------------------
    stop("Invalid subtype combination: ", subtype)
  }

  # ---------------------------------------------------------------------------
  # Finalize data
  #    - Fill missing country entries with zeros for completeness.
  # ---------------------------------------------------------------------------
  x <- toolCountryFill(x, fill = 0)

  return(x)
}
