library(readr)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

in_file <- file.path(PATH_ORIGINAL, "supply", "supply_atmpc_imf.csv")   # change to .xlsx if needed

# read (csv)
df <- read_csv(in_file, show_col_types = FALSE, guess_max = 200000)
names(df) <- str_squish(names(df))

# small fixes if needed
fix_country <- function(x) {
  x <- str_squish(as.character(x))
  str_replace_all(x, "TÃ¼rkiye", "Türkiye")
}

custom_iso3 <- c(
  "Kosovo"  = "XKX",
  "Türkiye" = "TUR",
  "Haïti"   = "HTI",
  "Saint Martin" = "MAF",
  
  # ---- IMF naming variants to keep ----
  "Kosovo, Republic of" = "XKX",
  "Hong Kong Special Administrative Region, People's Republic of China" = "HKG",
  "Macao Special Administrative Region, People's Republic of China"     = "MAC",
  "Aruba, Kingdom of the Netherlands"                                   = "ABW"
)

out <- df %>%
  filter(FREQUENCY == "Annual") %>%   # keep annual only
  transmute(
    Year        = as.integer(TIME_PERIOD),
    CountryName = fix_country(COUNTRY),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3, nomatch = NA_character_),
    atmpc       = as.numeric(OBS_VALUE)
  ) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

# write
out_dir  <- file.path(PATH_FORMATTED, "supply")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "supply_atmpc.xlsx")

out %>% filter(is.na(Country)) %>% distinct(CountryName)

write_xlsx(out, out_file)
message("Wrote: ", out_file)