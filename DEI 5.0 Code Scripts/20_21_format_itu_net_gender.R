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

in_file <- file.path(PATH_ORIGINAL, "demand", "demand_itu_net_gender_itusp.csv")

# ---- read ----
df <- read_csv(in_file, show_col_types = FALSE, guess_max = 100000)
names(df) <- str_replace_all(names(df), "\u00A0", " ")
names(df) <- str_squish(names(df))

year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
if (length(year_cols) == 0) stop("No year columns found.")

# ---- country mapping fixes (only common ITU variants) ----
custom_iso3 <- c(
  "Bolivia (Plurinational State of)" = "BOL",
  "Central African Rep."             = "CAF",
  "Congo (Rep. of the)"              = "COG",
  "Curacao"                          = "CUW",
  "Dem. People's Rep. of Korea"      = "PRK",
  "Dem. Rep. of the Congo"           = "COD",
  "Dominican Rep."                   = "DOM",
  "Falkland (Malvinas) Is."          = "FLK",
  "Hong Kong, China"                 = "HKG",
  "Iran (Islamic Republic of)"       = "IRN",
  "Korea (Rep. of)"                  = "KOR",
  "Kosovo"                           = "XKX",
  "Lao P.D.R."                       = "LAO",
  "Macao, China"                     = "MAC",
  "Micronesia"                       = "FSM",
  "State of Palestine"               = "PSE",
  "Türkiye"                          = "TUR",
  "TÃ¼rkiye"                         = "TUR",
  "Virgin Islands (US)"              = "VIR",
  "Vatican"                          = "VAT",
  "St. Helena"                       = "SHN",
  "Ascension"                        = "SHN"
)

# ---- long -> female/male ratio ----
long <- df %>%
  pivot_longer(all_of(year_cols), names_to = "Year", values_to = "value_raw") %>%
  mutate(
    Year = as.integer(Year),
    Economy = str_squish(as.character(Economy)),
    Disaggregation = str_squish(as.character(Disaggregation)),
    value_raw = str_squish(as.character(value_raw)),
    value_raw = if_else(value_raw %in% c("", "-", ",", ".."), NA_character_, value_raw),
    value = suppressWarnings(readr::parse_number(value_raw))
  ) %>%
  select(Economy, Disaggregation, Year, value)

female <- long %>%
  filter(Disaggregation == "Female") %>%
  select(Economy, Year, female = value)

male <- long %>%
  filter(Disaggregation == "Male") %>%
  select(Economy, Year, male = value)

out <- female %>%
  inner_join(male, by = c("Economy", "Year")) %>%
  mutate(
    CountryName = Economy,
    Country = countrycode(CountryName, "country.name", "iso3c",
                          custom_match = custom_iso3, nomatch = NA_character_),
    itu_net_gender = female / male
  ) %>%
  select(Year, Country, CountryName, itu_net_gender) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "demand")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "demand_itu_net_gender.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)