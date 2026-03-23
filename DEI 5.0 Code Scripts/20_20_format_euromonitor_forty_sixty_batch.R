library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

# ---- paths ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- core calc ----
calc_forty_sixty <- function(in_file, out_file, indicator_name) {
  df <- read_excel(in_file, sheet = 1, skip = 5)
  names(df) <- str_replace_all(names(df), "\u00A0", " ")
  names(df) <- str_squish(names(df))
  
  # expected columns
  if (!("Geography" %in% names(df))) stop("Missing column 'Geography' in: ", in_file)
  if (!("Categorization Type" %in% names(df))) stop("Missing 'Categorization Type' in: ", in_file)
  
  # year columns like 2012, 2013, ...
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
  if (length(year_cols) == 0) stop("No year columns found in: ", in_file)
  
  long <- df %>%
    mutate(across(all_of(year_cols), as.numeric)) %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = "value") %>%
    mutate(
      Year = as.integer(Year),
      CountryName = str_squish(as.character(Geography)),
      Country = countrycode(CountryName, "country.name", "iso3c", nomatch = NA_character_),
      `Categorization Type` = str_squish(as.character(`Categorization Type`))
    )
  
  poorest_40 <- long %>%
    filter(`Categorization Type` %in% c("Decile 1","Decile 2","Decile 3","Decile 4")) %>%
    group_by(Country, Year) %>%
    summarize(Poorest_40_Avg = mean(value, na.rm = TRUE), .groups = "drop")
  
  richest_60 <- long %>%
    filter(`Categorization Type` %in% c("Decile 5","Decile 6","Decile 7","Decile 8","Decile 9","Decile 10")) %>%
    group_by(Country, Year) %>%
    summarize(Richest_60_Avg = mean(value, na.rm = TRUE), .groups = "drop")
  
  out <- poorest_40 %>%
    left_join(richest_60, by = c("Country","Year")) %>%
    mutate(!!indicator_name := Poorest_40_Avg / Richest_60_Avg) %>%
    select(Country, Year, all_of(indicator_name)) %>%
    mutate(CountryName = countrycode(Country, "iso3c", "country.name", nomatch = NA_character_)) %>%
    relocate(Country, CountryName, Year) %>%
    distinct() %>%
    arrange(Country, Year)
  
  # drop unmatched / non-countries (print them)
  bad <- long %>% filter(is.na(Country)) %>% distinct(CountryName) %>% pull(CountryName)
  if (length(bad) > 0) message("Dropping unmatched areas in ", indicator_name, ": ", paste(bad, collapse = ", "))
  
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  write_xlsx(out, out_file)
  message("Wrote: ", out_file)
}

# ---- run 4 indicators (hard-coded filenames) ----
driver <- "demand"

indicators <- c(
  "brd_access_forty_sixty",
  "int_access_forty_sixty",
  "computer_forty_sixty",
  "mbl_phone_forty_sixty"
)

for (ind in indicators) {
  # input: xlsx only (already converted)
  in_file  <- file.path(PATH_ORIGINAL, driver, paste0("demand_", ind, "_euromonitorsp.xlsx"))
  
  # output: no source suffix
  out_file <- file.path(PATH_FORMATTED, driver, paste0("demand_", ind, ".xlsx"))
  
  calc_forty_sixty(in_file, out_file, ind)
}