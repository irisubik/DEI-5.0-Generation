# ============================================================
# ITU Regulatory Tracker 2024 -> extract 4 indicators to:
#   DEI 5.0 Data/Original/<driver>/<driver>_<indicator>_<source>.xlsx
# then format to:
#   DEI 5.0 Data/Formatted/<driver>/<driver>_<indicator>_<source>.csv
#
# Source folder (input):
#   Source_DB/ITU regulatory tracker 2024/<your file>.xlsx
#
# Notes:
# - source tag = "itureg" (NOT "itu")
# - driver = "institutions" 
# ============================================================

library(readxl)
library(dplyr)
library(stringr)
library(countrycode)
library(writexl)
library(readr)
library(fs)

# ---- paths (match your pipeline) ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")

driver <- "institutions"
source <- "itureg"

# ---- input file  ----
in_file <- file.path(PATH_SOURCE_DB, "ITU regulatory tracker 2024.csv")

stopifnot(file_exists(in_file))


# ---- indicator spec (4 ITU regulatory components) ----
# These should match the column names in your sheet (from your screenshot).
specs <- tibble::tribble(
  ~indicator,    ~value_col,
  "regauth",     "regulatoryAuthorityScore",
  "regman",     "regulatoryMandateScore",
  "regreg",      "regulatoryRegimeScore",
  "compf",   "competitionFrameworkScore"
)

# ---- helper: country mapping (simple) ----
country_to_iso3 <- function(country_name) {
  countrycode::countrycode(
    as.character(country_name),
    origin = "country.name",
    destination = "iso3c",
    nomatch = NA_character_
  )
}
  
# ---- read the full tracker sheet ----
raw <- read_csv(in_file, guess_max = 200000)

# normalize colnames a bit (sometimes Excel imports weird spacing)
names(raw) <- names(raw) %>%
  str_replace_all("\u00A0", "") %>%
  str_squish()

# sanity check required columns
needed_cols <- c("year", "country", specs$value_col)
missing_cols <- setdiff(needed_cols, names(raw))
if (length(missing_cols) > 0) {
  stop("Missing columns in input file: ", paste(missing_cols, collapse = ", "))
}

# ---- extraction + formatting loop ----
for (i in seq_len(nrow(specs))) {
  ind <- specs$indicator[i]
  val_col <- specs$value_col[i]
  
  # -------- Extract (Original) --------
  extracted <- raw %>%
    transmute(
      year    = as.integer(year),
      country = as.character(country),
      "{ind}" := suppressWarnings(as.numeric(.data[[val_col]]))  # <- shorthand col name
    )
  
  out_original <- file.path(PATH_ORIGINAL, driver, paste0(driver, "_", ind, "_", source, ".xlsx"))
  write_xlsx(extracted, out_original)
  
  # -------- Format (Formatted) --------
  formatted <- extracted %>%
    mutate(
      CountryName_raw = as.character(country),
      Country         = countrycode::countrycode(CountryName_raw, "country.name", "iso3c", nomatch = NA_character_),
      CountryName     = countrycode::countrycode(Country, "iso3c", "country.name", nomatch = NA_character_),
      CountryName     = ifelse(is.na(CountryName), CountryName_raw, CountryName),
      Year            = as.integer(year)
    ) %>%
    select(Country, CountryName, Year, all_of(ind)) %>%
    arrange(Country, Year)
  
  # quick QA warning on country mapping
  if (any(is.na(formatted$Country))) {
    bad <- extracted %>%
      mutate(Country = country_to_iso3(country)) %>%
      filter(is.na(Country)) %>%
      distinct(country) %>%
      pull(country)
    warning("Unmatched countries for ", ind, ": ", paste(bad, collapse = ", "))
  }
  
  out_formatted <- file.path(PATH_FORMATTED, driver, paste0(driver, "_", ind, ".xlsx"))
  write_xlsx(formatted, out_formatted)
}

message("Done. Wrote 4 files to Original/ and 4 files to Formatted/.")

formatted %>% filter(is.na(Country)) %>% distinct(CountryName) %>% print(n = Inf)