library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- Helper: find the header row index (where "Country Name" appears) ----
find_wb_header_row <- function(file, sheet = 1, search_rows = 50) {
  preview <- read_excel(file, sheet = sheet, col_names = FALSE, n_max = search_rows)
  first_col <- as.character(preview[[1]])
  hit <- which(str_trim(first_col) == "Country Name")
  if (length(hit) == 0) stop("Could not find header row 'Country Name' in: ", file)
  hit[1]
}

# ---- Main formatter for one WB file ----
format_worldbank_wdi <- function(file, indicatorname, sheet = 1, drop_aggregates = TRUE) {
  
  header_row <- find_wb_header_row(file, sheet = sheet)
  
  df <- read_excel(
    file,
    sheet = sheet,
    skip = header_row - 1,
    .name_repair = "unique"
  )
  
  # Normalize names (sometimes extra spaces)
  names(df) <- str_squish(names(df))
  
  required <- c("Country Name", "Country Code", "Indicator Name", "Indicator Code")
  missing_req <- setdiff(required, names(df))
  if (length(missing_req) > 0) {
    stop("Missing expected columns in ", file, ": ", paste(missing_req, collapse = ", "))
  }
  
  # Year columns: 4-digit like 1960, 2023, etc.
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
  if (length(year_cols) == 0) {
    stop("No year columns found in: ", file, "\nColumns are: ", paste(names(df), collapse = ", "))
  }
  
  out <- df %>%
    # remove blank country rows / footers if any
    mutate(
      CountryName_raw = str_squish(as.character(.data[["Country Name"]])),
      Country = str_squish(as.character(.data[["Country Code"]]))
    ) %>%
    filter(!is.na(Country), Country != "", !is.na(CountryName_raw), CountryName_raw != "") %>%
    # optionally drop aggregates like "WLD", "AFE" etc. (many are 3 letters too, so we use a safer rule)
    # World Bank aggregates often have Indicator Name repeated but are regions; if you prefer keep them, set drop_aggregates=FALSE
    { if (drop_aggregates) filter(., !str_detect(.data[["Indicator Name"]], regex("^$"))) else . } %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = indicatorname) %>%
    mutate(
      Year = as.integer(Year),
      # numeric conversion; keep NA if blank
      !!indicatorname := suppressWarnings(as.numeric(.data[[indicatorname]]))
    ) %>%
    # remove rows with no value
    filter(!is.na(.data[[indicatorname]])) %>%
    transmute(
      Year = Year,
      Country = Country,                 # already ISO3 from WB export
      CountryName = CountryName_raw,
      !!indicatorname := .data[[indicatorname]]
    ) %>%
    arrange(Country, Year)
  
  out
}

# ---- Batch runner: format all *_wb.xlsx under Original (skip Source_DB) ----
files <- list.files(PATH_ORIGINAL,
                    pattern = "_wb\\.xlsx$",
                    full.names = TRUE, recursive = TRUE)

files <- files[!grepl("[/\\\\]Source_DB[/\\\\]", files, ignore.case = TRUE)]

for (f in files) {
  rel <- sub(paste0("^", PATH_ORIGINAL, "[/\\\\]?"), "", f)
  driver <- str_split(rel, "[/\\\\]+", simplify = TRUE)[1]
  
  stem <- tools::file_path_sans_ext(basename(f))       # e.g., supply_elec_access_wb
  indicatorname <- sub("_wb$", "", stem)               # supply_elec_access
  indicatorname <- sub(paste0("^", tolower(driver), "_"), "", indicatorname)  # elec_access
  
  out_dir <- file.path(PATH_FORMATTED, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # output name includes driver prefix 
  out_file <- file.path(out_dir, paste0(tolower(driver), "_", indicatorname, ".xlsx"))
  
  write_xlsx(format_worldbank_wdi(f, indicatorname, sheet = 1, drop_aggregates = FALSE), out_file)
  
  message("OK: ", rel, " -> ", file.path(driver, basename(out_file)))
}