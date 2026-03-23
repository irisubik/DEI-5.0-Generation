library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

in_file <- file.path(PATH_ORIGINAL, "institutions", "institutions_freei_freedomhouse.xlsx")

sheets <- excel_sheets(in_file)
sheet_1214 <- sheets[str_detect(sheets, regex("2012|2013|2014|2012-2014", ignore_case = TRUE))][1]
sheet_2025 <- sheets[str_detect(sheets, regex("2025", ignore_case = TRUE))][1]
if (is.na(sheet_1214)) stop("Can't find 2012–2014 sheet")
if (is.na(sheet_2025)) stop("Can't find 2025 sheet")

fix_country <- function(x) {
  x <- str_squish(as.character(x))
  str_replace_all(x, "TÃ¼rkiye", "Türkiye")
}
custom_iso3 <- c("Kosovo"="XKX", "Türkiye"="TUR")

# -------- 2012–2014 (already good) --------
df_1214_raw <- read_excel(in_file, sheet = sheet_1214)
names(df_1214_raw) <- str_squish(str_to_lower(names(df_1214_raw)))

col_year   <- "year"
col_iso3   <- "country"
col_value  <- "freei"   # or "sum" / "value" etc.

if (!(col_year %in% names(df_1214_raw)))  stop("2012–2014 sheet missing column: ", col_year)
if (!(col_iso3 %in% names(df_1214_raw)))  stop("2012–2014 sheet missing column: ", col_iso3)
if (!(col_value %in% names(df_1214_raw))) stop("2012–2014 sheet missing column: ", col_value)

df_1214 <- df_1214_raw %>%
  transmute(
    Year        = as.integer(.data[[col_year]]),
    Country     = as.character(.data[[col_iso3]]),
    CountryName = countrycode(Country, "iso3c", "country.name",
                              custom_match = custom_iso3, nomatch = NA_character_),
    freei       = as.numeric(.data[[col_value]])
  )

# -------- 2025 (convert iso, value = sum) --------
df_2025_raw <- read_excel(in_file, sheet = sheet_2025)
names(df_2025_raw) <- str_squish(str_to_lower(names(df_2025_raw)))

col_countryname_2025 <- "country or territory"
col_sum_2025 <- "sum"

if (is.na(col_countryname_2025)) stop("2025 sheet: can't find country name column")
if (!(col_sum_2025 %in% names(df_2025_raw))) stop("2025 sheet missing column: sum")

df_2025 <- df_2025_raw %>%
  transmute(
    Year        = 2025L,
    CountryName = fix_country(.data[[col_countryname_2025]]),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_),
    freei       = as.numeric(.data[[col_sum_2025]])
  )

bad <- df_2025 %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas in 2025: ", paste(bad, collapse = ", "))
df_2025 <- df_2025 %>% filter(!is.na(Country))

# -------- combine + write --------
out <- bind_rows(df_1214, df_2025) %>%
  distinct() %>%
  arrange(Country, Year)

out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_freei.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)