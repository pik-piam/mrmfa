#' Calculate Country-Level End-of-Life Plastic Fate Shares
#'
#' Compute end-of-life fate ratios of plastics,
#' based on OECD regional waste EOL data (1990–2019) and
#' country/region-specific datasets (EPA, Plastics Europe and Chinese reports)
#'
#' @author Leonie Schweiger, Qianzhi Zhang
#' @param subtype Character string specifying the EoL treatment
#'        Valid formats include:
#'        - Recycled (share of total collected)
#'        - Landfilled (share of total collected)
#'        - Incinerated (share of total collected)
#'        - Collected (share of total plastic waste)
#'        - All (all shares combined in one magpie object)
#'
#' @importFrom dplyr select filter mutate group_by summarise case_when left_join if_else
#' @importFrom data.table first
#'
calcPlEoL_shares <- function(subtype) {
  "!# @mainsource OECD_Plastic"
  # ---------------------------------------------------------------------------
  # Calculate EoL shares from OECD data
  # - OECD data (1990–2019)
  # - data before 2000 all 0, so exclude
  # - calculate shares
  # ---------------------------------------------------------------------------

  plOECD <- calcOutput("PlOECD", subtype = "WasteEOL_1990-2019_region", aggregate = FALSE)

  oecd_raw <- plOECD %>%
    as.data.frame() %>%
    filter(!.data$Data1 %in% c("Total", "Not applicable")) %>%
    select(-"Cell", -"Data2") %>%
    mutate("Year" = as.integer(as.character(.data$Year)))

  oecd <- oecd_raw %>%
    filter(.data$Year >= 2000) %>%
    mutate(
      "Data1" = case_when(.data$Data1 %in% c("Mismanaged", "Littered") ~ "Uncollected", TRUE ~ .data$Data1)
    ) %>%
    group_by(.data$Region, .data$Data1, .data$Year) %>%
    summarise(Value = sum(.data$Value), .groups = "drop") %>%
    group_by(.data$Region, .data$Year) %>%
    mutate(
      "Total" = sum(.data$Value),
      "share" = .data$Value / .data$Total,
      "share" = ifelse(is.nan(.data$share), 0, .data$share)
    )
  # ---------------------------------------------------------------------------
  # Calculate shares from additional region-specific data
  # - Plastics Europe data (2006-2020)
  # - China data (1978-2021, fill gaps by linear interpolation)
  # - US data (1960-2018, fill gaps by linear interpolation)
  # - calculate shares
  # ---------------------------------------------------------------------------
  eu <- readSource("PlasticsEurope", subtype = "EoL_EU", convert = FALSE) %>%
    as.data.frame()
  cn_raw <- readSource("China_PlasticEoL", convert = FALSE)
  cn <- time_interpolate(cn_raw, interpolated_year = 1978:2021, integrate_interpolated_years = TRUE) %>%
    as.data.frame() %>%
    mutate("Data1" = case_when(.data$Data1 == "Untreatment" ~ "Uncollected", TRUE ~ .data$Data1))

  us_raw <- readSource("US_EPA", convert = FALSE)
  us <- time_interpolate(us_raw, interpolated_year = 1960:2018, integrate_interpolated_years = TRUE) %>%
    as.data.frame()

  combined <- rbind(eu, cn, us) %>%
    select(-"Cell") %>%
    mutate("Year" = as.integer(as.character(.data$Year))) %>%
    group_by(.data$Region, .data$Year) %>%
    mutate(
      "Total" = sum(.data$Value),
      "share" = .data$Value / .data$Total
    )

  # map additional shares to country-level using H12 mapping
  region_map <- toolGetMapping("regionmappingH12.csv", type = "regional", where = "mappingfolder") %>%
    filter(.data$RegionCode %in% unique(combined$Region)) %>%
    select("RegionCode", "CountryCode")

  combined <- left_join(combined, region_map, by = c("Region" = "RegionCode"), relationship = "many-to-many") %>%
    select("Region" = "CountryCode", "Year", "Data1", "share")

  # ---------------------------------------------------------------------------
  # replace OECD Eol shares where other data is available
  # recalculate Recycled, Incinerated and Landfilled shares as shares of total collected
  # calculate Collected share as 1-Uncollected
  # ---------------------------------------------------------------------------
  full_data <- left_join(oecd, combined, by = c("Region", "Year", "Data1")) %>%
    mutate("share" = if_else(!is.na(.data$share.y), .data$share.y, .data$share.x)) %>%
    group_by(.data$Region, .data$Year) %>%
    mutate(
      "Total_collected" = sum(.data$share[.data$Data1 != "Uncollected"]),
      "share_new" = case_when(
        .data$Data1 != "Uncollected" ~ .data$share / .data$Total_collected,
        TRUE ~ (1 - .data$share)
      ),
      "share_new" = ifelse(is.nan(.data$share_new), 0, .data$share_new),
      Data1 = case_when(.data$Data1 == "Uncollected" ~ "Collected", TRUE ~ .data$Data1)
    ) %>%
    select("Region", "Year", "Data1", "share_new")

  # ---------------------------------------------------------------------------
  # Backcast EoL rates to 1950, assuming 100% landfilling before 1980 (based on Geyer et al. 2017 SI fig.S5),
  # linearly interpolating between 1980-2000,
  # and assuming constant collection rates before 2000
  # ---------------------------------------------------------------------------
  target <- expand.grid(
    Region = unique(full_data$Region),
    Year = 1980,
    Data1 = c("Recycled", "Incinerated"),
    share_new = 0
  )
  target_collection <- full_data %>%
    filter(.data$Year == 2000, .data$Data1 == "Collected") %>%
    mutate("Year" = 1980)
  backcast_data <- rbind(full_data, target, target_collection)

  x_backcast <- as.magpie(backcast_data, spatial = 1, temporal = 2)
  x_backcast <- time_interpolate(x_backcast,
    interpolated_year = 1950:2000,
    integrate_interpolated_years = TRUE,
    extrapolation_type = "constant"
  )
  x_backcast[, 1950:2000, "Landfilled"] <- (
    1 - (x_backcast[, 1950:2000, "Recycled"] + x_backcast[, 1950:2000, "Incinerated"])
  )

  # ---------------------------------------------------------------------------
  # Forecast EoL rates to 2024 (keep constant)
  # ---------------------------------------------------------------------------
  x_forecast <- time_interpolate(x_backcast,
    interpolated_year = 2019:2024,
    integrate_interpolated_years = TRUE,
    extrapolation_type = "constant"
  )

  # ---------------------------------------------------------------------------
  # Select data based on subtype
  # ---------------------------------------------------------------------------
  x <- switch(subtype,
    "Recycled" = mselect(x_forecast, Data1 = "Recycled"),
    "Landfilled" = mselect(x_forecast, Data1 = "Landfilled"),
    "Incinerated" = mselect(x_forecast, Data1 = "Incinerated"),
    "Collected" = mselect(x_forecast, Data1 = "Collected"),
    "All" = x_forecast,
    stop("Unsupported subtype: ", subtype)
  )
  if (subtype != "All") {
    getNames(x) <- NULL
  }

  # ---------------------------------------------------------------------------
  # Prepare weight object
  # ---------------------------------------------------------------------------

  # FIXME these weights actually are only 100% correct for the "Collected" ratio, where the Total waste is the reference
  # while for all other ratios, the reference is only the collected waste.
  # This leads to different EoL ratios for OAS now when aggregating from country level than before when the whole calculation was performed on regional level
  weight <- x
  weight[, , ] <- 0
  weight[, seq(2000, 2019, 1)] <- plOECD[, seq(2000, 2019, ), "Total"]
  weight[, seq(1950, 1999, 1)] <- plOECD[, 2000, "Total"]
  weight[, seq(2020, 2024, 1)] <- plOECD[, 2019, "Total"]

  # ---------------------------------------------------------------------------
  # Return results
  # ---------------------------------------------------------------------------
  return(list(
    x            = x,
    weight       = weight,
    unit         = "ratio",
    description  = "End-of-life fate ratios of plastic disaggregated to country level from OECD Plastics Outlook;
    EUR, USA and CHA are replaced by region-specific data from Plastics Europa, EPA and Chinese reports",
    note         = "dimensions: (Historical Time,Region,value)"
  ))
}
