library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

in_file <- file.path(PATH_ORIGINAL, "innovation", "innovation_patents_wipo.csv")

# ---- read: header is row 7 ----
df <- read_csv(in_file, skip = 6,
               na = c("", "N/A", ".."),   # IMPORTANT: do NOT include "NA" here
               show_col_types = FALSE,
               guess_max = 100000)
names(df) <- str_replace_all(names(df), "\u00A0", " ")
names(df) <- str_squish(names(df))

# ---- hard-coded key columns ----
countryname_col <- "Origin"
iso2_col        <- "Origin (Code)"
office_col      <- "Office"  

if (!(countryname_col %in% names(df))) stop("Missing column: ", countryname_col)
if (!(iso2_col %in% names(df)))        stop("Missing column: ", iso2_col)

year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
if (length(year_cols) == 0) stop("No year columns like 2008, 2009... found.")

custom_iso3 <- c("XK" = "XKX")  # Kosovo if it appears

out <- df %>%
  filter(.data[[office_col]] == "Total") %>%
  mutate(
    CountryName = str_squish(as.character(.data[[countryname_col]])),
    iso2        = str_squish(as.character(.data[[iso2_col]]))
  ) %>%
  mutate(across(all_of(year_cols), as.character)) %>%
  pivot_longer(all_of(year_cols), names_to = "Year", values_to = "patents_raw") %>%
  mutate(
    patents_raw = str_squish(patents_raw),
    patents_raw = if_else(patents_raw %in% c("", ",", "-", ".."), NA_character_, patents_raw),
    Year    = as.integer(Year),
    Country = countrycode(iso2, "iso2c", "iso3c", nomatch = NA_character_),
    patents = suppressWarnings(readr::parse_number(patents_raw))
  ) %>%
  select(Year, Country, CountryName, patents) %>%
  distinct() %>%
  arrange(Country, Year)

bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

out_dir  <- file.path(PATH_FORMATTED, "innovation")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "innovation_patents.xlsx")  # no source suffix

write_xlsx(out, out_file)
message("Wrote: ", out_file)