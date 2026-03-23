library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")

# ---- input ----
in_file  <- file.path(PATH_SOURCE_DB, "global_oc_index.xlsx")
if (!file.exists(in_file)) stop("Can't find global_oc_index.xlsx")

# ---- output ----
out_dir  <- file.path(PATH_FORMATTED, "institutions")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "institutions_glorgcm.xlsx")  # no source suffix
indicator <- "glorgcm"

# ---- helpers ----
fix_country <- function(x) {
  x <- str_squish(as.character(x))
  str_replace_all(x, "TÃ¼rkiye", "Türkiye")
}
custom_iso3 <- c("Kosovo"="XKX", "Türkiye"="TUR")

# ---- sheet -> year + value column hard-coded ----
spec <- tibble::tribble(
  ~sheet,        ~Year, ~value_col,
  "2025_dataset", 2025L, "Criminality avg.",
  "2023_dataset", 2023L, "Criminality avg.",
  "2021_dataset", 2021L, "Criminality avg,"
)

out <- bind_rows(lapply(seq_len(nrow(spec)), function(i) {
  sh  <- spec$sheet[i]
  yr  <- spec$Year[i]
  vc  <- spec$value_col[i]
  
  df <- read_excel(in_file, sheet = sh)
  names(df) <- str_replace_all(names(df), "\u00A0", " ")
  names(df) <- str_squish(names(df))
  
  if (!("Country" %in% names(df))) stop("Missing 'Country' column in sheet: ", sh)
  if (!(vc %in% names(df))) stop("Missing value column '", vc, "' in sheet: ", sh)
  
  df %>%
    transmute(
      Year        = yr,
      CountryName = fix_country(Country),
      Country     = countrycode(CountryName, "country.name", "iso3c",
                                custom_match = custom_iso3, nomatch = NA_character_),
      !!indicator := as.numeric(.data[[vc]])
    )
})) %>%
  distinct() %>%
  arrange(Country, Year)

# drop unmatched (print them)
bad <- out %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
if (length(bad) > 0) message("Dropping unmatched areas: ", paste(bad, collapse = ", "))
out <- out %>% filter(!is.na(Country))

write_xlsx(out, out_file)
message("Wrote: ", out_file)