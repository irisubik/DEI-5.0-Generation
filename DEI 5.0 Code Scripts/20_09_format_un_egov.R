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

# tiny fix (only if it appears)
custom_iso3 <- c(
  "Saint Martin" = "MAF",
  "TÃ¼rkiye"     = "TUR",
  "Türkiye"      = "TUR"
)

# =========================
# 1) SUPPLY: egovi_tele_un
# input:  Original/supply/supply_egovi_tele_un.xlsx
# value:  tii  -> egovi_tele_un
# =========================
in_supply <- file.path(PATH_ORIGINAL, "Supply", "supply_egovi_tele_un.xlsx")

df_supply <- read_excel(in_supply) %>%
  rename_with(~ str_squish(str_to_lower(.x)))

out_supply <- df_supply %>%
  transmute(
    Year        = as.integer(survey_year),
    CountryName = str_squish(as.character(country_name)),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_),
    egovi_tele = as.numeric(tii)
  )

bad1 <- out_supply %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad1) > 0) stop("SUPPLY unmatched country names:\n", paste(bad1, collapse = ", "))

out_supply <- out_supply %>% distinct() %>% arrange(Country, Year)

out_dir_supply <- file.path(PATH_FORMATTED, "Supply")
dir.create(out_dir_supply, recursive = TRUE, showWarnings = FALSE)
write_xlsx(out_supply, file.path(out_dir_supply, "supply_egovi_tele.xlsx"))

# =========================
# 2) INSTITUTIONS: egovi_un
# input:  Original/institutions/institutions_egovi_un.csv
# value:  egdi -> egovi_un
# =========================
in_inst <- file.path(PATH_ORIGINAL, "Institutions", "institutions_egovi_un.csv")

df_inst <- read_csv(in_inst, show_col_types = FALSE) %>%
  rename_with(~ str_squish(str_to_lower(.x)))

out_inst <- df_inst %>%
  transmute(
    Year        = as.integer(survey_year),
    CountryName = str_squish(as.character(country_name)),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_),
    egovi    = as.numeric(egdi)
  )

bad2 <- out_inst %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad2) > 0) stop("INSTITUTIONS unmatched country names:\n", paste(bad2, collapse = ", "))

out_inst <- out_inst %>% distinct() %>% arrange(Country, Year)

out_dir_inst <- file.path(PATH_FORMATTED, "Institutions")
dir.create(out_dir_inst, recursive = TRUE, showWarnings = FALSE)
write_xlsx(out_inst, file.path(out_dir_inst, "institutions_egovi.xlsx"))

message("Done: wrote formatted supply + institutions EGOVI files.")