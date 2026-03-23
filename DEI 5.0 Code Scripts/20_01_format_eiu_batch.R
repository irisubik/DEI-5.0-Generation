library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")


format_eiu_csv <- function(file, indicatorname,
                           geo_code_col = "Geography Code",
                           geo_name_col = "Geography",
                           freq_col = "Frequency") {
  
  df <- read_csv(file, show_col_types = FALSE, guess_max = 100000)
  
  # hard clean column names (NBSP etc.)
  names(df) <- str_replace_all(names(df), "\u00A0", "")
  names(df) <- str_squish(names(df))
  
  # year columns: allow "2024", "2024 ", "2024.1" etc
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}")]
  if (length(year_cols) == 0) stop("No year columns found in: ", file)
  
  # optional: keep only yearly
  if (freq_col %in% names(df)) {
    df <- df %>%
      mutate(.freq = str_to_lower(str_squish(as.character(.data[[freq_col]])))) %>%
      filter(is.na(.freq) | .freq %in% c("yearly", "annual")) %>%
      select(-.freq)
  }
  
  out <- df %>%
    mutate(
      iso2_raw = str_to_upper(str_squish(as.character(.data[[geo_code_col]]))),
      geo_name = str_squish(as.character(.data[[geo_name_col]])),
      
      # map ISO3 from BOTH sources
      iso3_from_iso2 = suppressWarnings(countrycode(iso2_raw, "iso2c", "iso3c", nomatch = NA_character_)),
      iso3_from_name = suppressWarnings(countrycode(geo_name, "country.name", "iso3c", nomatch = NA_character_)),
      
      # choose iso3: prefer iso2 mapping, fallback to name mapping
      Country = coalesce(iso3_from_iso2, iso3_from_name),
      
      # QA: detect rows where both exist but disagree (these are suspicious)
      .code_name_mismatch = !is.na(iso3_from_iso2) & !is.na(iso3_from_name) & iso3_from_iso2 != iso3_from_name
    ) %>%
    # drop non-countries (AP etc.)
    filter(!is.na(Country)) %>%
    # If you want to be extra safe, drop rows where code/name mismatch:
    filter(.code_name_mismatch == FALSE) %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = indicatorname) %>%
    mutate(
      Year = as.integer(str_extract(Year, "\\d{4}")),
      .raw = str_squish(as.character(.data[[indicatorname]])),
      .raw = na_if(.raw, ""),
      .raw = if_else(.raw %in% c("-", "–", "—"), NA_character_, .raw),
      !!indicatorname := suppressWarnings(as.numeric(str_replace_all(.raw, ",", "")))
    ) %>%
    filter(!is.na(.data[[indicatorname]])) %>%
    mutate(
      CountryName = coalesce(
        countrycode(Country, "iso3c", "country.name", nomatch = NA_character_),
        geo_name
      )
    ) %>%
    transmute(
      Year, Country, CountryName,
      !!indicatorname := .data[[indicatorname]]
    ) %>%
    distinct() %>%
    arrange(Country, Year)
  
  out
}

# ---- Batch runner: all *_eiu.csv under Original (skip Source_DB) ----
files <- list.files(PATH_ORIGINAL,
                    pattern = "_eiu\\.csv$",
                    full.names = TRUE, recursive = TRUE,
                    ignore.case = TRUE)

files <- files[!grepl("[/\\\\]Source_DB[/\\\\]", files, ignore.case = TRUE)]

for (f in files) {
  rel <- sub(paste0("^", PATH_ORIGINAL, "[/\\\\]?"), "", f)
  driver <- str_split(rel, "[/\\\\]+", simplify = TRUE)[1]
  
  stem <- tools::file_path_sans_ext(basename(f))  # e.g., supply_airts_eiu
  indicatorname <- sub("_eiu$", "", stem)         # supply_airts
  indicatorname <- sub(paste0("^", tolower(driver), "_"), "", indicatorname)  # airts
  
  out_dir <- file.path(PATH_FORMATTED, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  out_file <- file.path(out_dir, paste0(tolower(driver), "_", indicatorname, ".xlsx"))
  
  write_xlsx(format_eiu_csv(f, indicatorname), out_file)
  message("OK: ", rel, " -> ", file.path(driver, basename(out_file)))
}

