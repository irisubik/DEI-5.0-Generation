library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- hard-coded file ----
in_file <- file.path(PATH_ORIGINAL, "institutions", "institutions_naistrat_wpf.xlsx")

fix_country <- function(x) {
  x <- str_squish(as.character(x))
  x <- str_replace_all(x, "TÃ¼rkiye", "Türkiye")
  x
}

custom_iso3 <- c(
  "Kosovo"  = "XKX",
  "Türkiye" = "TUR"
)

df <- read_excel(in_file, sheet = 1)
names(df) <- str_squish(names(df))

out <- df %>%
  transmute(
    Year        = 2025L,
    CountryName = fix_country(jurisdiction),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3,
                              nomatch = NA_character_),
    naistrat    = as.numeric(ai_strategy)
  ) %>%
  distinct() %>%
  arrange(CountryName)

bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_naistrat.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)