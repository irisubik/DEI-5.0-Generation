library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- hard-coded ----
in_file <- file.path(PATH_ORIGINAL, "innovation", "innovation_ai_hidx_scimago.xlsx")

fix_country <- function(x) {
  x <- str_squish(as.character(x))
  str_replace_all(x, "TÃ¼rkiye", "Türkiye")
}

custom_iso3 <- c(
  "Kosovo"  = "XKX",
  "Türkiye" = "TUR",
  "Haïti"   = "HTI"
)

df <- read_excel(in_file, sheet = 1)
names(df) <- str_squish(names(df))

# adjust these two if your headers differ
country_col <- names(df)[str_detect(str_to_lower(names(df)), "country")][1]
if (is.na(country_col)) stop("Can't find a country column.")
hcol <- names(df)[str_to_lower(names(df)) == "h index"][1]
if (is.na(hcol)) stop("Can't find 'H index' column.")

out <- df %>%
  transmute(
    Year        = 2024L,
    CountryName = fix_country(.data[[country_col]]),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3,
                              nomatch = NA_character_),
    ai_hidx     = as.numeric(.data[[hcol]])
  ) %>%
  distinct() %>%
  arrange(CountryName)

# drop unmatched areas (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

out_dir  <- file.path(PATH_FORMATTED, "innovation")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "innovation_ai_hidx.xlsx")  # no source suffix

write_xlsx(out, out_file)
message("Wrote: ", out_file)