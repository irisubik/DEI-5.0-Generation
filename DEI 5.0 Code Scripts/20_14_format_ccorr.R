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
in_file <- file.path(PATH_ORIGINAL, "institutions", "institutions_ccorr_gallup.xlsx")

# ---- small name fixes (only what we need) ----
fix_country <- function(x) {
  x <- str_squish(as.character(x))
  x <- str_replace_all(x, "TÃ¼rkiye", "Türkiye")
  x
}

custom_iso3 <- c(
  "Congo (Kinshasa)"              = "COD",
  "Cote d'Ivoire"                 = "CIV",
  "Hong Kong S.A.R. of China"     = "HKG",
  "Lao People's Democratic Republic" = "LAO",
  "Moldova, Republic of"          = "MDA",
  "Netherlands (Kingdom of the)"  = "NLD",
  "Taiwan (Province of China)"    = "TWN",
  "Türkiye"                       = "TUR",
  "Kosovo"                        = "XKX"
)

df <- read_excel(in_file)
names(df) <- str_squish(names(df))

tmp <- df %>%
  filter(Demographic == "Aggregate", `Demographic Value` == "Aggregate") %>% 
  transmute(
    Year        = as.integer(Time),
    CountryName = fix_country(Geography),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3,
                              nomatch = NA_character_),
    ccorr       = as.numeric(`No`)
  )

# drop unmatched small areas (print them)
bad <- tmp %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- tmp %>% filter(!is.na(Country)) %>%
  distinct() %>%
  arrange(Country, Year)

# ---- write ----
out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_ccorr.xlsx")

write_xlsx(out, out_file)
message("Wrote: ", out_file)