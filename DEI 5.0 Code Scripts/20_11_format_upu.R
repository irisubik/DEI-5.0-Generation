library(readr)
library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

out_dir <- file.path(PATH_FORMATTED, "supply")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ---- tiny fixes for common weird names/encoding ----
fix_country <- function(x) {
  x <- str_squish(as.character(x))
  x <- str_replace_all(x, "TÃ¼rkiye", "Türkiye")
  x
}

custom_iso3 <- c(
  "Saint Martin" = "MAF",
  "Türkiye"      = "TUR",
  "Kosovo"       = "XKX"
)

map_iso3 <- function(country_name) {
  countrycode(
    country_name,
    origin = "country.name",
    destination = "iso3c",
    custom_match = custom_iso3,
    nomatch = NA_character_
  )
}

stop_if_unmatched <- function(df, name_col = "CountryName") {
  bad <- df %>% filter(is.na(Country)) %>% distinct(.data[[name_col]]) %>% pull(1)
  if (length(bad) > 0) stop("Unmatched country names:\n", paste(bad, collapse = ", "))
}

# # =========================
# # 1) supply_trafc_numbeo.xlsx -> supply_trafc.xlsx
# # =========================
# in_trafc <- file.path(PATH_ORIGINAL, "supply", "supply_trafc_numbeo.xlsx")
# df_trafc <- read_excel(in_trafc)
# names(df_trafc) <- str_squish(names(df_trafc))
# 
# out_trafc <- df_trafc %>%
#   mutate(
#     CountryName = fix_country(Country),
#     Year        = as.integer(Year),
#     Country     = map_iso3(CountryName)
#   ) %>%
#   transmute(
#     Year,
#     Country,
#     CountryName,
#     trafc = as.numeric(`Traffic Index`)
#   ) %>%
#   distinct() %>%
#   arrange(Country, Year)
# 
# stop_if_unmatched(out_trafc)
# 
# write_xlsx(out_trafc, file.path(out_dir, "supply_trafc.xlsx"))

# =========================
# 2) supply_nopostal_upu.csv  -> supply_nopostal.xlsx
# =========================
in_upu <- file.path(PATH_ORIGINAL, "supply", "supply_nopostal_upu.csv")
df_upu <- read_csv(in_upu, show_col_types = FALSE)
names(df_upu) <- str_squish(names(df_upu))

out_nopostal <- df_upu %>%
  mutate(
    CountryName = fix_country(Administrations),
    Year        = as.integer(Years),
    Country     = map_iso3(CountryName)
  ) %>%
  transmute(
    Year,
    Country,
    CountryName,
    nopostal = as.numeric(Value)
  ) %>%
  distinct() %>%
  arrange(Country, Year)

bad <- out_nopostal %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))

out_nopostal <- out_nopostal %>% filter(!is.na(Country))

write_xlsx(out_nopostal, file.path(out_dir, "supply_nopostal.xlsx"))

message("Done: wrote supply_trafc.xlsx and supply_nopostal.xlsx to Formatted/supply/")

##############################

in_upu <- file.path(PATH_ORIGINAL, "supply", "supply_mail_upu.csv")
df_upu <- read_csv(in_upu, show_col_types = FALSE)
names(df_upu) <- str_squish(names(df_upu))

out_nopostal <- df_upu %>%
  mutate(
    CountryName = fix_country(Administrations),
    Year        = as.integer(Years),
    Country     = map_iso3(CountryName)
  ) %>%
  transmute(
    Year,
    Country,
    CountryName,
    mail = as.numeric(Value)
  ) %>%
  distinct() %>%
  arrange(Country, Year)

bad <- out_nopostal %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))

out_nopostal <- out_nopostal %>% filter(!is.na(Country))

write_xlsx(out_nopostal, file.path(out_dir, "supply_mail.xlsx"))

message("Done: wrote supply_mail.xlsx and supply_nopostal.xlsx to Formatted/supply/")