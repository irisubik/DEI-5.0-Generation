library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(countrycode)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# helper: country name -> iso3 with Kosovo fix
to_iso3 <- function(x) {
  countrycode(
    x,
    origin = "country.name",
    destination = "iso3c",
    custom_match = c(
      "Kosovo" = "XKX"
    ),
    nomatch = NA_character_
  )
}

# helper: iso3 -> country name with Kosovo fix
to_country_name <- function(x) {
  countrycode(
    x,
    origin = "iso3c",
    destination = "country.name",
    custom_match = c(
      "XKX" = "Kosovo"
    ),
    nomatch = NA_character_
  )
}


format_euromonitor <- function(file, indicatorname, skip_rows = 5, sheet = 1){
  
  df <- read_excel(file, sheet = sheet, skip = skip_rows, .name_repair = "unique")
  
  # detect geo column
  geo_col <- if ("Geography" %in% names(df)) "Geography" else
    if ("Country"   %in% names(df)) "Country"   else
      stop("No Geography/Country column in: ", file)
  
  # year columns can be "2010" or sometimes "X2010"
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}$|^X\\d{4}$")]
  if (length(year_cols) == 0) {
    stop("No year columns found after reading: ", file,
         "\nColumns are: ", paste(names(df), collapse = ", "))
  }
  
  # ---- REMOVE FOOTNOTES / TRAILING TEXT ROWS ----
  # 1) normalize geo text + drop blanks
  df <- df %>%
    mutate(.geo = str_squish(as.character(.data[[geo_col]]))) %>%
    filter(!is.na(.geo), .geo != "") %>%
    # 2) keep only rows where at least one year value is numeric (footnotes won't)
    mutate(.has_year_value = if_any(all_of(year_cols), ~ !is.na(suppressWarnings(as.numeric(.))))) %>%
    filter(.has_year_value) %>%
    select(-.has_year_value)
  
  df %>%
    mutate(across(all_of(year_cols), ~ round(suppressWarnings(as.numeric(.)), 2))) %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = indicatorname) %>%
    mutate(Year = as.integer(str_remove(Year, "^X"))) %>%
    # 3) drop NA values created during numeric conversion
    filter(!is.na(.data[[indicatorname]])) %>%
    transmute(
      Year = Year,
      Country = to_iso3(.geo),
      CountryName = to_country_name(Country),
      !!indicatorname := .data[[indicatorname]]
    ) %>%
    filter(!is.na(Country)) %>%   # also prevents “Research Sources” etc.
    arrange(Country, Year)
}

files <- list.files(PATH_ORIGINAL,
                    pattern = "_euromonitor\\.xlsx$",
                    full.names = TRUE, recursive = TRUE)

# skip Source_DB (works for / and \ )
files <- files[!grepl("[/\\\\]Source_DB[/\\\\]", files, ignore.case = TRUE)]

for (f in files){
  
  rel <- sub(paste0("^", PATH_ORIGINAL, "[/\\\\]?"), "", f)
  driver <- str_split(rel, "[/\\\\]+", simplify = TRUE)[1]
  
  stem <- tools::file_path_sans_ext(basename(f))
  indicatorname <- sub("_euromonitor$", "", stem)
  indicatorname <- sub(paste0("^", tolower(driver), "_"), "", indicatorname)
  
  out_dir <- file.path(PATH_FORMATTED, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # ✅ output name includes driver prefix
  out_file <- file.path(out_dir, paste0(tolower(driver), "_", indicatorname, ".xlsx"))
  
  write_xlsx(format_euromonitor(f, indicatorname, skip_rows = 5), out_file)
  message("OK: ", rel, " -> ", file.path(driver, basename(out_file)))
}
