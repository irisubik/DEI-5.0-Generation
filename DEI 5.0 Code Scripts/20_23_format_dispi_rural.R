library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- inputs (2 files) ----
f1 <- file.path(PATH_ORIGINAL, "demand", "demand_dispi_rural_euromonitorsp1.xlsx")
f2 <- file.path(PATH_ORIGINAL, "demand", "demand_dispi_rural_euromonitorsp2.xlsx")

# ---- small fixes ----
fix_text <- function(x) {
  x <- str_squish(as.character(x))
  str_replace_all(x, "TÃ¼rkiye", "Türkiye")
}

custom_iso3 <- c(
  "Kosovo"       = "XKX",
  "Türkiye"      = "TUR",
  "Haïti"        = "HTI",
  "Saint Martin" = "MAF"
)

# ---- read + bind (skip first 5 rows) ----
df1 <- read_excel(f1, sheet = 1, skip = 5)
df2 <- read_excel(f2, sheet = 1, skip = 5)

names(df1) <- str_squish(str_replace_all(names(df1), "\u00A0", " "))
names(df2) <- str_squish(str_replace_all(names(df2), "\u00A0", " "))

# year columns in each file
y1 <- names(df1)[str_detect(names(df1), "^\\d{4}$")]
y2 <- names(df2)[str_detect(names(df2), "^\\d{4}$")]

df1 <- df1 %>% mutate(across(all_of(y1), as.character))
df2 <- df2 %>% mutate(across(all_of(y2), as.character))

df <- bind_rows(df1, df2)

df <- bind_rows(df1, df2)

# expected: Country + Category + year columns
if (!("Geography" %in% names(df)))  stop("Missing column: Geography")
if (!("Category" %in% names(df))) stop("Missing column: Category")

year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
if (length(year_cols) == 0) stop("No year columns like 2012, 2013, ... found.")

long <- df %>%
  mutate(
    Country  = fix_text(Geography),
    Category = fix_text(Category),
    CountryCode = countrycode(Country, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_)
  ) %>%
  mutate(across(all_of(year_cols), as.character)) %>%
  pivot_longer(all_of(year_cols), names_to = "Year", values_to = "value_raw") %>%
  mutate(
    Year = as.integer(Year),
    value_raw = str_squish(value_raw),
    value_raw = if_else(value_raw %in% c("", "-", ",", ".."), NA_character_, value_raw),
    value = suppressWarnings(parse_number(value_raw)),
    ru = case_when(
      str_detect(str_to_lower(Category), "rural") ~ "rural",
      str_detect(str_to_lower(Category), "urban") ~ "urban",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ru))

# avg within Country-Year-ru (in case duplicates)
wide <- long %>%
  group_by(CountryCode, Country, Year, ru) %>%
  summarize(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = ru, values_from = value)

out <- wide %>%
  mutate(
    dispi_rural = rural / urban,
    Country = CountryCode,
    CountryName = countrycode(Country, "iso3c", "country.name", nomatch = NA_character_)
  ) %>%
  select(Year, Country, CountryName, dispi_rural) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "demand")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "demand_dispi_rural.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)