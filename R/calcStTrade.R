#' Split World Steel trade into bilateral trade by using proxy bilateral BACI trade data
#' and aggregate via a custom aggregation function to filter out intra-regional trade
#' (since we don't have a list with all HS codes and corresponding steel shares,
#' BACI trade data cannot be used directly, since it does not cover the full scope)
#'
#' @param subtype Character string specifying the scope
#'        - imports
#'        - exports
#' @param category Character string specifying the stage of trade
#'        - steel
#'        - manufactured
#'        - scrap
#' @param HS Character string specifying the year of the HS (Harmonized System) revision of the data
#'        - 92
#'        - 02
#'        - 17
#'        - 22
#' @param include_intra_regional bool if intra-regional trade should be included
#' @param target_years integer vector of target years for the output data.
#' If NULL, all years from reference are included.
#' Note: the 'years' argument in calcOutput does not work properly for this function,
#' because backcasting of trade happens in the custom aggregation function (once the
#' importer + exporter dimension have been aggregated to a single region dimension to
#' match the reference). Since madrat checks whether the years of the returned object
#' cover the years parameter before aggregating, it throws a warning when years that
#' are obtained through backcasting are missing. The target_years parameter is a
#' workaround to fix these warnings - now the warning is thrown if a period is chosen
#' by setting target_years that is not covered by the backcasting data (i.e. production data).
#'
#' @return magpie object of the aggregated trade data
#'
#' @author Leonie Schweiger
#'
#' @seealso [calcOutput()]
#'
#' @examples
#' \dontrun{
#' a <- calcOutput(
#'   type = "StTrade", subtype = "imports",
#'   category = "steel", HS = "02"
#' )
#' }
#' @importFrom dplyr select filter rename summarize ungroup
#' @importFrom magclass as.magpie getComment<-
#'
calcStTrade <- function(
  subtype,
  category,
  HS = "92",
  include_intra_regional = FALSE,
  target_years = NULL
) {
  "!# @mainsource WorldSteelDatabase WorldSteelDigitised"
  if (category == "manufactured") {
    note <- "dimensions: (Historical Time,Region,End Use,value)"
  } else {
    note <- "dimensions: (Historical Time,Region,value)"
  }

  # Read World Steel trade data
  # map category
  subtype_WS <- switch(category,
    "manufactured" = paste0("indirect", stringr::str_to_title(subtype)),
    "scrap" = paste0("scrap", stringr::str_to_title(subtype)),
    "steel" = subtype,
    stop("Unsupported category: ", category)
  )
  WS_trade <- calcOutput("StTradeWorldsteel", subtype = subtype_WS, aggregate = FALSE, years = target_years)

  # if intra-regional trade should be included, simply return the Worldsteel trade data
  if (include_intra_regional == TRUE) {
    return(list(
      x = WS_trade,
      weight = NULL,
      unit = "Tonnes",
      description = paste("Steel trade:", category, subtype, "from 1900-2021 yearly.", sep = " "),
      note = note
    ))
  } else {
    WS_trade_df <- WS_trade %>%
      as.data.frame() %>%
      rename("t" = "Year") %>%
      select(-"Cell") %>%
      mutate(t = as.integer(as.character(.data$t)))
    if (category == "manufactured") {
      WS_trade_df <- WS_trade_df %>% rename("sector" = "Data1")
    } else {
      WS_trade_df <- WS_trade_df %>% select(-"Data1")
    }
    # filter out regions where all values are 0 across all years
    WS_trade_df <- WS_trade_df %>%
      group_by(.data$Region) %>%
      filter(any(.data$Value != 0)) %>%
      ungroup()

    # Read raw BACI data
    subtype_BACI <- switch(category,
      "manufactured" = "indirect",
      "scrap" = "scrap",
      "steel" = "direct",
      stop("Unsupported category: ", category)
    )
    weights <- readSource("BACI", subtype = paste("steel", subtype_BACI, sep = "-"), subset = HS) %>%
      quitte::madrat_mule() %>%
      rename(
        "Region" = case_when(subtype == "imports" ~ "importer", subtype == "exports" ~ "exporter"),
        "Region2" = case_when(subtype == "imports" ~ "exporter", subtype == "exports" ~ "importer")
      )
    # filter out unknown country codes that are later removed by madrat
    unknown_countries <- c("ZA1", "PUS", "R20")
    weights <- weights %>% filter(!.data$Region %in% unknown_countries, !.data$Region2 %in% unknown_countries)
    # get grouping variables
    group_vars <- setdiff(colnames(weights), c("t", "Region", "Region2", "value"))

    # calculate weights to split WS trade data into bilateral trade data
    weights <- weights %>%
      group_by(.data$t, .data$Region, across(all_of(group_vars))) %>%
      mutate(total = sum(.data$value), weight = .data$value / .data$total) %>%
      ungroup() %>%
      select(-"total", -"value")
    # historical ISO countries SCG and ANT split into SRB & MNE in 2006 and SXM & CUW in 2011, respectively
    # for simplicity, Region2 is assigned to their major successor countries SRB and CUW before the split year
    weights$Region2[weights$Region2 == "SCG"] <- "SRB"
    weights$Region2[weights$Region2 == "ANT"] <- "CUW"
    # the shares for Region SCG and ANT are mapped to both SRB & MNE and SXM & CUW
    weights <- rbind(
      weights %>% filter(.data$Region != "SCG", .data$Region != "ANT"),
      weights %>% filter(.data$Region == "SCG") %>% mutate(Region = "SRB"),
      weights %>% filter(.data$Region == "SCG") %>% mutate(Region = "MNE"),
      weights %>% filter(.data$Region == "SCG") %>% mutate(Region = "SXM"),
      weights %>% filter(.data$Region == "SCG") %>% mutate(Region = "CUW")
    )

    # fill missing years for each region with the next available year's weights (backfill)
    # (e.g. LUX and ZAF are missing in the first years)
    weights_wide <- weights %>%
      tidyr::pivot_wider(names_from = .data$Region2, values_from = .data$weight, values_fill = 0)
    id_vars <- c("t", "Region", group_vars)
    weights_wide <- weights_wide %>%
      tidyr::complete(t = min(.data$t):max(.data$t), !!!rlang::syms(setdiff(id_vars, "t"))) %>%
      dplyr::arrange(.data$Region, .data$t) %>%
      group_by(across(all_of(setdiff(id_vars, "t")))) %>%
      tidyr::fill(everything(), .direction = "updown") %>%
      ungroup()
    weights_complete <- weights_wide %>%
      tidyr::pivot_longer(!all_of(id_vars), names_to = "Region2", values_to = "weight")

    # split WS trade data into bilateral trade
    df <- left_join(WS_trade_df %>% filter(t >= min(weights_complete$t)),
      weights_complete,
      by = c("t", "Region", all_of(group_vars))
    ) %>%
      mutate(value = .data$weight * .data$Value)
    # check whether there are missing weights, leading to incomplete splits of WS trade data
    missing <- df %>% filter(is.na(.data$value))
    if (nrow(missing) > 0) {
      warning(paste(
        "The following region x year combinations in the BACI data are missing and can lead
          to incomplete splitting of World Steel trade data:\n",
        paste(utils::capture.output(print(missing)), collapse = "\n")
      ))
    }

    df <- df %>%
      select(-"weight", -"Value") %>%
      rename(
        "importer" = case_when(subtype == "imports" ~ "Region", subtype == "exports" ~ "Region2"),
        "exporter" = case_when(subtype == "imports" ~ "Region2", subtype == "exports" ~ "Region")
      )

    x <- as.magpie(df, temporal = "t", spatial = "importer")
    x <- toolCountryFill(x, fill = NA, verbosity = 2)
    x <- replace_non_finite(x, replace = 0)

    .customAggregate <- function(x, rel, reference, flow_label) {
      # aggregate to regions filtering out intra-regional trade
      x <- toolAggregateBilateralTrade(x, rel, flow_label)

      # backcast aggregated bilateral trade data to 1900 based on WS trade data
      ref <- toolAggregate(reference, rel = rel)

      # if some of the regions are missing in x due to the manual aggregation,
      # fill with NA to match all the ref regions
      missingRegions <- setdiff(getItems(ref, dim = 1), getItems(x, dim = 1))
      if (length(missingRegions) > 0) {
        x <- add_columns(x, addnm = missingRegions, dim = 1, fill = NA)
      }

      x <- toolBackcastByReference(x, ref)
      # cut x to target years
      target_years <- getYears(reference, as.integer = TRUE)
      x <- x[, target_years, ]
      x <- collapseDim(x)

      return(x)
    }

    return(list(
      x = x,
      weight = NULL,
      aggregationFunction = .customAggregate,
      aggregationArguments = list(reference = WS_trade, flow_label = stringr::str_to_title(subtype)),
      unit = "Tonnes",
      description = paste("Steel trade:", category, subtype, "from 1900-2021 yearly.", sep = " "),
      note = note
    ))
  }
}
