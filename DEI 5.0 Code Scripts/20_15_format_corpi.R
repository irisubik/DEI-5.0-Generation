library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

in_file <- file.path(PATH_ORIGINAL, "institutions", "institutions_corpi_transpint.xlsx")

sheets <- excel_sheets(in_file)
sheet_use <- if ("CPI Timeseries 2012 - 2025" %in% sheets) "CPI Timeseries 2012 - 2025" else sheets[1]

# ---- try different header positions ----
try_skips <- c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
df <- NULL
score_cols <- character()

for (sk in try_skips) {
  tmp <- read_excel(in_file, sheet = sheet_use, skip = sk)
  names(tmp) <- str_squish(names(tmp))
  
  has_iso3 <- any(str_to_lower(names(tmp)) == "iso3")
  sc <- names(tmp)[str_detect(names(tmp), regex("^cpi\\s*score\\s*\\d{4}$", ignore_case = TRUE))]
  
  if (has_iso3 && length(sc) > 0) {
    df <- tmp
    score_cols <- sc
    message("Using skip = ", sk)
    break
  }
}

if (is.null(df)) stop("Couldn't find header row. Try opening the sheet and tell me which row has 'ISO3'.")

# find the country column name (it may differ slightly)
country_col <- names(df)[str_detect(str_to_lower(names(df)), "country")][1]
if (is.na(country_col)) country_col <- names(df)[1]  # fallback

out <- df %>%
  transmute(
    CountryName = str_squish(as.character(.data[[country_col]])),
    Country     = str_squish(as.character(ISO3)),
    across(all_of(score_cols), as.numeric)
  ) %>%
  pivot_longer(
    cols = all_of(score_cols),
    names_to = "year_col",
    values_to = "corpi"
  ) %>%
  mutate(Year = as.integer(str_extract(year_col, "\\d{4}"))) %>%
  select(Year, Country, CountryName, corpi) %>%
  filter(!is.na(Country), Country != "", !is.na(Year)) %>%
  distinct() %>%
  arrange(Country, Year)

out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_corpi.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file, " (sheet: ", sheet_use, ")")