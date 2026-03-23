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

# ---- hard-coded inputs (2 files) ----
f1 <- file.path(PATH_ORIGINAL, "demand", "demand_dispi_gen_euromonitorsp1.xlsx")
f2 <- file.path(PATH_ORIGINAL, "demand", "demand_dispi_gen_euromonitorsp2.xlsx")

# ---- small mapping fixes ----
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

# ---- read + bind ----
df1 <- read_excel(f1, sheet = 1, skip = 5)
df2 <- read_excel(f2, sheet = 1, skip = 5)

names(df1) <- str_squish(str_replace_all(names(df1), "\u00A0", " "))
names(df2) <- str_squish(str_replace_all(names(df2), "\u00A0", " "))

df <- bind_rows(df1, df2)

# ---- hard assumptions (as you said): Country + Category + year columns ----
if (!("geography" %in% names(df))) stop("Missing column: geography")
if (!("Category" %in% names(df))) stop("Missing column: Category")

year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
if (length(year_cols) == 0) stop("No year columns like 2012, 2013, ... found.")

long <- df %>%
  mutate(
    Country  = fix_text(Geography),
    Category = fix_text(Category)
  ) %>%
  mutate(across(all_of(year_cols), as.character)) %>%
  pivot_longer(all_of(year_cols), names_to = "Year", values_to = "value_raw") %>%
  mutate(
    Year = as.integer(Year),
    value_raw = str_squish(value_raw),
    value_raw = if_else(value_raw %in% c("", "-", ",", ".."), NA_character_, value_raw),
    value = suppressWarnings(parse_number(value_raw)),
    gender = case_when(
      str_detect(str_to_lower(Category), "female") ~ "female",
      str_detect(str_to_lower(Category), "male")   ~ "male",
      TRUE ~ NA_character_
    ),
    CountryCode = countrycode(Country, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_)
  ) %>%
  filter(!is.na(gender)) %>%
  select(CountryCode, Country, Year, gender, value)

# average within Country-Year-Gender in case duplicates
wide <- long %>%
  group_by(CountryCode, Country, Year, gender) %>%
  summarize(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = gender, values_from = value)

out <- wide %>%
  mutate(
    dispi_gen = female / male,
    Country   = CountryCode,
    CountryName = countrycode(Country, "iso3c", "country.name", nomatch = NA_character_)
  ) %>%
  select(Year, Country, CountryName, dispi_gen) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "demand")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "demand_dispi_gen.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)