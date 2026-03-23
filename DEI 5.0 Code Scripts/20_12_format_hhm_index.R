library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- hard-coded file ----
in_file <- file.path(PATH_ORIGINAL, "institutions", "insitutions_hhm_index_wits.xlsx")

# common World Bank / WITS style names
custom_iso3 <- c(
  "Bahamas, The" = "BHS",
  "Gambia, The"  = "GMB",
  "Cote d'Ivoire"= "CIV",
  "Congo, Dem. Rep." = "COD",
  "Congo, Rep."      = "COG",
  "Egypt, Arab Rep." = "EGY",
  "Iran, Islamic Rep." = "IRN",
  "Korea, Rep."      = "KOR",
  "Korea, Dem. People's Rep." = "PRK",
  "Hong Kong SAR, China" = "HKG",
  "Macao SAR, China"     = "MAC",
  "Taiwan, China"        = "TWN",
  "Venezuela, RB"        = "VEN",
  "Yemen, Rep."          = "YEM",
  "West Bank and Gaza"   = "PSE",
  "Kosovo"               = "XKX"
)

df <- read_excel(in_file, sheet = "Country-Timeseries")
names(df) <- str_squish(names(df))

year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]

out <- df %>%
  transmute(
    CountryName = str_squish(as.character(`Country Name`)),
    across(all_of(year_cols), as.numeric)
  ) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "Year",
    values_to = "hhm_index"
  ) %>%
  mutate(
    Year    = as.integer(Year),
    Country = countrycode(
      CountryName,
      origin = "country.name",
      destination = "iso3c",
      custom_match = custom_iso3,
      nomatch = NA_character_
    )
  ) %>%
  select(Year, Country, CountryName, hhm_index) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched small areas (if any) but print them
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_hhm_index.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)