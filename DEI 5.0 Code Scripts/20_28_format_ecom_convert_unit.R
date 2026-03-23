library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ------------------------------------------------------------
# files
# ------------------------------------------------------------
EURO_FILE <- file.path(PATH_ORIGINAL, "Demand", "demand_ecom_euromonitor.xlsx")
FX_FILE   <- file.path(PATH_FORMATTED, "Reference", "reference_exchange.xlsx")

INDICATOR <- "ecom"

# ------------------------------------------------------------
# helpers
# ------------------------------------------------------------
to_iso3 <- function(x) {
  countrycode(
    x,
    origin = "country.name",
    destination = "iso3c",
    custom_match = c(
      "Kosovo" = "XKX",
      "Hong Kong, China" = "HKG",
      "Macau, China" = "MAC",
      "Taiwan" = "TWN",
      "Czech Republic" = "CZE",
      "Russia" = "RUS",
      "South Korea" = "KOR",
      "North Korea" = "PRK",
      "Laos" = "LAO"
    ),
    nomatch = NA_character_
  )
}

to_country_name <- function(x) {
  countrycode(
    x,
    origin = "iso3c",
    destination = "country.name",
    custom_match = c("XKX" = "Kosovo"),
    nomatch = NA_character_
  )
}

# ------------------------------------------------------------
# main
# exchange file must be: Year | Country | CountryName | exchange
# where exchange = local currency units per 1 USD
# ------------------------------------------------------------
format_ecom_euromonitor_usd <- function(file, fx_file, indicatorname, skip_rows = 5, sheet = 1) {
  
  df <- read_excel(file, sheet = sheet, skip = skip_rows, .name_repair = "unique")
  fx <- read_excel(fx_file)
  
  geo_col <- if ("Geography" %in% names(df)) "Geography" else
    if ("Country" %in% names(df)) "Country" else
      stop("No Geography/Country column in: ", file)
  
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}$|^X\\d{4}$")]
  if (length(year_cols) == 0) {
    stop("No year columns found in: ", file)
  }
  
  # remove blank / footnote rows
  df_clean <- df %>%
    mutate(.geo = str_squish(as.character(.data[[geo_col]]))) %>%
    filter(!is.na(.geo), .geo != "") %>%
    mutate(.has_year_value = if_any(all_of(year_cols), ~ !is.na(suppressWarnings(as.numeric(.))))) %>%
    filter(.has_year_value) %>%
    select(-.has_year_value)
  
  # reshape long
  long <- df_clean %>%
    mutate(across(all_of(year_cols), ~ suppressWarnings(as.numeric(.)))) %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = "value_raw") %>%
    mutate(
      Year = as.integer(str_remove(Year, "^X")),
      Geography = .geo,
      Unit = str_squish(as.character(Unit)),
      Country = to_iso3(Geography)
    ) %>%
    filter(!is.na(value_raw), !is.na(Country))
  
  # parse unit like "USD million", "JPY billion"
  long <- long %>%
    mutate(
      currency_code = str_extract(Unit, "^[A-Z]{3}"),
      magnitude = str_extract(str_to_lower(Unit), "million|billion"),
      multiplier_to_million = case_when(
        magnitude == "million" ~ 1,
        magnitude == "billion" ~ 1000,
        TRUE ~ NA_real_
      )
    )
  
  # clean fx
  fx_clean <- fx %>%
    transmute(
      Year = as.integer(Year),
      Country = as.character(Country),
      exchange = as.numeric(exchange)
    ) %>%
    distinct(Year, Country, .keep_all = TRUE)
  fx_2025_fill <- fx_clean %>%
    filter(Year == 2024) %>%
    mutate(Year = 2025)
  
  fx_clean2 <- bind_rows(fx_clean, fx_2025_fill) %>%
    arrange(Country, Year) %>%
    distinct(Year, Country, .keep_all = TRUE)
  # convert to USD million
  out <- long %>%
    left_join(fx_clean2, by = c("Year", "Country")) %>%
    mutate(
      value_in_original_million = value_raw * multiplier_to_million,
      exchange_used = case_when(
        currency_code == "USD" ~ 1,
        TRUE ~ exchange
      ),
      value_usd_million = case_when(
        currency_code == "USD" ~ value_in_original_million,
        !is.na(exchange_used) & exchange_used > 0 ~ value_in_original_million / exchange_used,
        TRUE ~ NA_real_
      ),
      CountryName = to_country_name(Country),
      CountryName = if_else(is.na(CountryName), Geography, CountryName)
    ) %>%
    arrange(Country, Year)
  
  # QA: missing FX
  missing_fx <- out %>%
    filter(currency_code != "USD", is.na(exchange_used)) %>%
    distinct(Geography, Country, Year, Unit)
  
  if (nrow(missing_fx) > 0) {
    warning(
      "Missing exchange rate for some non-USD rows. First few:\n",
      paste(utils::capture.output(print(head(missing_fx, 10))), collapse = "\n")
    )
  }
  
  # original-like long with conversion details
  original_long <- out %>%
    transmute(
      Year,
      Country,
      CountryName,
      Geography,
      Unit_original = Unit,
      currency_code,
      exchange = exchange_used,
      value_original = value_raw,
      value_original_in_million = round(value_in_original_million, 4),
      Unit_converted = "USD million",
      !!indicatorname := round(value_usd_million, 4)
    )
  
  # final formatted
  formatted <- out %>%
    transmute(
      Year,
      Country,
      CountryName,
      !!indicatorname := round(value_usd_million, 4)
    ) %>%
    filter(!is.na(.data[[indicatorname]])) %>%
    arrange(Country, Year)
  
  list(
    original_long = original_long,
    formatted = formatted
  )
}

# ------------------------------------------------------------
# run
# ------------------------------------------------------------
res <- format_ecom_euromonitor_usd(
  file = EURO_FILE,
  fx_file = FX_FILE,
  indicatorname = INDICATOR,
  skip_rows = 5,
  sheet = 1
)

# ------------------------------------------------------------
# write outputs
# ------------------------------------------------------------
dir.create(file.path(PATH_ORIGINAL, "Demand"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(PATH_FORMATTED, "Demand"), recursive = TRUE, showWarnings = FALSE)

# out_original  <- file.path(PATH_ORIGINAL,  "Demand", "demand_ecom_euromonitor_converted_long.xlsx")
out_formatted <- file.path(PATH_FORMATTED, "Demand", "demand_ecom.xlsx")

# write_xlsx(res$original_long, out_original)
write_xlsx(res$formatted, out_formatted)

message("OK formatted: ", out_formatted)