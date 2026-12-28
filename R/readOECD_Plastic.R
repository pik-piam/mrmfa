#' Read OECD Plastic Data into a magpie Object
#'
#' This function reads OECD plastic use or waste data from Excel files,
#' based on a specified subtype, and returns a cleaned magpie object.
#'
#' @param subtype Character string specifying the dataset and scope.
#'  Valid formats include:
#'  - "Use_2019_region" (plastic use in Mt, dimensions: region, application, polymer)
#'  - "Use_1990-2019_region" (plastic use in Mt, dimensions: region, year)
#'  - "Use_1990-2019_world" (plastic use in Mt, dimensions: year, application, polymer, type (primary/secondary))
#'  - "WasteEOL_1990-2019_region" (plastic waste in Mt, dimensions: region, year, EOL fate, collected for recycling)
#'  - "WasteType_2019_region" (plastic waste in Mt, dimensions: region, application, polymer)
#'  - "Use_1980-2060_projection" (OECD Global Plastics Outlook 2022 plastics use in Mt,
#'    dimensions: OECD-Outlook region, year)
#'  - "Pop_2019-2060_projection" (OECD Global Plastics Outlook 2022 population in billion
#'    people, dimensions: OECD-Outlook region, year)
#'  - "WasteEOL_2019-2060_projection" ((OECD Global Plastics Outlook 2022 plastics waste in Mt,
#'    dimensions: OECD-Outlook region, year, EOL fate)
#'
#' @return magpie object of the OECD Plastic data
#'
#' @author Qianzhi Zhang
#'
#' @seealso [readSource()]
#'
#' @examples
#' \dontrun{
#' a <- readSource(type = "OECD_Plastic", subtype = "Use_2019")
#' }
#' @importFrom readxl read_excel
#' @importFrom dplyr select filter mutate
#' @importFrom magclass as.magpie getComment<-
#' @importFrom utils data tail
#'
readOECD_Plastic <- function(subtype) {
  # ---------------------------------------------------------------------------
  # Parse input and validate
  parts <- strsplit(subtype, "_")[[1]]
  if (length(parts) < 3) {
    stop("Subtype must have at least three components, e.g. 'Use_2019_region'.")
  }
  key <- paste(parts[1], parts[2], sep = "_") # e.g., "Use_2019"

  # ---------------------------------------------------------------------------
  # Map key to Excel file parameters
  params <- switch(key,
    "Use_2019" = list(
      file   = "Plastics Use.xlsx",
      sheet  = "2019",
      range  = "A1:X1399"
    ),
    "Use_1990-2019" = list(
      file   = "Plastics Use.xlsx",
      sheet  = "1990-2019",
      range  = "A1:AB1411"
    ),
    "WasteEOL_1990-2019" = list(
      file   = "Plastics Waste.xlsx",
      sheet  = "1990-2019 EOL",
      range  = "A1:Z2232"
    ),
    "WasteType_2019" = list(
      file   = "Plastics Waste.xlsx",
      sheet  = "2019 WasteType",
      range  = "A1:X1411"
    ),
    "Use_1980-2060" = list(
      file   = "Plastics Projections.xlsx",
      sheet  = "plastics",
      range  = "A27:C1242"
    ),
    "Pop_2019-2060" = list(
      file   = "Plastics Projections.xlsx",
      sheet  = "pop",
      range  = "A23:C653"
    ),
    "WasteEOL_2019-2060" = list(
      file   = "Plastics Projections.xlsx",
      sheet  = "OECD.ENV.EEI,DSD_PW_P@DF_PW_P,1",
      range  = "A1:Z3781"
    ),
    stop("Invalid subtype combination: ", key)
  )

  # ---------------------------------------------------------------------------
  # Read raw data from Excel
  raw_df <- read_excel(
    path  = params$file,
    sheet = params$sheet,
    range = params$range,
    skip  = 1
  )

  # ---------------------------------------------------------------------------
  # Select and filter columns based on subtype
  df <- switch(subtype,
    # Plastic use or waste by region
    "Use_2019_region" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Plastic polymer", "Plastics application",
        "OBS_VALUE"
      ),
    "WasteType_2019_region" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Plastic polymer", "Plastics application",
        "OBS_VALUE"
      ),
    "WasteEOL_1990-2019_region" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Plastic end-of-life fate", "Plastic recycling",
        "OBS_VALUE"
      ),
    # Trend across time, filtered by scope
    "Use_1990-2019_region" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Plastic polymer", "Plastics application",
        "OBS_VALUE"
      ) %>%
      filter(.data$`Reference area` != "World"),
    "Use_1990-2019_world" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Plastic polymer", "Plastics application",
        "Plastic type", "OBS_VALUE"
      ) %>%
      filter(.data$`Reference area` == "World"),
    # Projections
    "Use_1980-2060_projection" = raw_df %>%
      select(region = "rLab", year = "t", value = "value"),
    "Pop_2019-2060_projection" = raw_df %>%
      select(region = "rLab", year = "year", value = "value"),
    "WasteEOL_2019-2060_projection" = raw_df %>%
      select(
        "Reference area", "TIME_PERIOD", "Scenario", "Plastic end-of-life fate",
        "OBS_VALUE"
      ) %>%
      filter(.data$`Reference area` != "World") %>%
      # Harmonise the full OECD-Outlook region names used in this sheet to the short
      # `rLab` labels used by the other projection sheets and by regionmappingOECDPlasticProjections.csv.
      # China is normalised first via sub() to sidestep the special apostrophe in "China (People's Republic of)".
      mutate(`Reference area` = dplyr::recode(
        sub("^China.*", "China", .data$`Reference area`),
        "Australia and New Zealand"                   = "OECD Oceania",
        "European Union countries in OECD"            = "OECD EU countries",
        "European Union non-OECD countries"           = "Other EU",
        "Middle East and North Africa"                = "Middle East & North Africa",
        "Non-European Union countries in OECD Europe" = "OECD Non-EU countries",
        "Other Asia"                                  = "Other non-OECD Asia",
        "Other non-OECD Eurasia"                      = "Other Eurasia",
        "United States"                               = "USA"
      )),
    stop("Unsupported subtype: ", subtype)
  )

  # ---------------------------------------------------------------------------
  # Convert to magpie object and clean missing values
  # ---------------------------------------------------------------------------
  magpie_data <- as.magpie(df, spatial = 1, temporal = 2)
  magpie_data[is.na(magpie_data)] <- 0
  getComment(magpie_data) <- subtype

  return(magpie_data)
}
