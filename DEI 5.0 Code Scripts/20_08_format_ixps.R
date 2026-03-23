library(readr)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

driver    <- "supply"
indicator <- "ixps"

in_file <- file.path(PATH_ORIGINAL, driver, "supply_ixps_pch.csv")
df <- read_csv(in_file, show_col_types = FALSE)

# ---- map iso3 ----
tmp <- df %>%
  mutate(
    country = str_squish(as.character(country)),
    year    = as.integer(year),
    Country = countrycode(
      country,
      origin = "country.name",
      destination = "iso3c",
      custom_match = c("Saint Martin" = "MAF"),
      nomatch = NA_character_
    )
  )

# ---- QA: stop if any unmatched ----
bad <- tmp %>%
  filter(is.na(Country)) %>%
  distinct(country) %>%
  pull(country)

if (length(bad) > 0) {
  stop("Unmatched country names:\n", paste(bad, collapse = ", "))
}

# ---- final formatted ----
out <- tmp %>%
  transmute(
    Year = year,
    Country,
    CountryName = country,
    !!indicator := as.numeric(ixp_active_now_backcast_cum_known)
  ) %>%
  distinct() %>%
  arrange(Country, Year)

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, driver)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, paste0(driver, "_", indicator, ".xlsx"))

write_xlsx(out, out_file)
message("Wrote: ", out_file)