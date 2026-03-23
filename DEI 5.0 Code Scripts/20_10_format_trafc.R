library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- hard-coded file + indicator ----
driver    <- "supply"
indicator <- "trafc"

in_file <- file.path(PATH_ORIGINAL, driver, "supply_trafc_numbeo.xlsx")

# small common fixes (add more only if QA stops)
custom_iso3 <- c(
  "Türkiye"  = "TUR",
  "TÃ¼rkiye" = "TUR",
  "Kosovo"   = "XKX"
)

df <- read_excel(in_file)
names(df) <- str_squish(names(df))

tmp <- df %>%
  mutate(
    CountryName = str_squish(as.character(Country)),
    Year        = as.integer(Year),
    Country     = countrycode(CountryName, "country.name", "iso3c",
                              custom_match = custom_iso3,
                              nomatch = NA_character_)
  )

bad <- tmp %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) stop("Unmatched country names:\n", paste(bad, collapse = ", "))

out <- tmp %>%
  transmute(
    Year,
    Country,
    CountryName,
    !!indicator := as.numeric(`Traffic Index`)
  ) %>%
  distinct() %>%
  arrange(Country, Year)

out_dir  <- file.path(PATH_FORMATTED, driver)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, paste0(driver, "_", indicator, ".xlsx"))

write_xlsx(out, out_file)
message("Wrote: ", out_file)