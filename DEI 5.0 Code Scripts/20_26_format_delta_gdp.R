library(dplyr)
library(stringr)
library(writexl)
library(readr)

# If your GDP file is Excel:
library(readxl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- input (formatted GDP) ----
in_xlsx <- file.path(PATH_FORMATTED, "reference", "reference_gdp.xlsx")

gdp <- read_excel(in_xlsx, sheet = 1)

names(gdp) <- str_squish(names(gdp))

# Expect: Year, Country (ISO3), CountryName, and one GDP value column
val_col <- setdiff(names(gdp), c("Year", "Country", "CountryName"))[1]
if (is.na(val_col)) stop("Can't find GDP value column (expected one column besides Year/Country/CountryName).")

gdp2 <- gdp %>%
  transmute(
    Year        = as.integer(Year),
    Country     = as.character(Country),
    CountryName = as.character(CountryName),
    gdp         = suppressWarnings(parse_number(as.character(.data[[val_col]])))
  ) %>%
  arrange(Country, Year)

# ---- delta_gdp with floor ----
out <- gdp2 %>%
  group_by(Country) %>%
  mutate(
    raw_delta = gdp - lag(gdp),
    floor_val = gdp / 1000,
    delta_gdp = if_else(
      is.na(raw_delta) | is.na(gdp) | is.na(lag(gdp)),
      NA_real_,
      pmax(raw_delta, floor_val, na.rm = TRUE)
    )
  ) %>%
  ungroup() %>%
  select(Year, Country, CountryName, delta_gdp) %>%
  distinct() %>%
  arrange(Country, Year)

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "reference")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "reference_delta_gdp.xlsx")

write_xlsx(out, out_file)  #added the 2007 data using last version's data
message("Wrote: ", out_file)