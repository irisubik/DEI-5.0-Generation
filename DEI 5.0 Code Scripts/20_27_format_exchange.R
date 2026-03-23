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

# ---- Formatter for one WB WDI-style export ----
format_worldbank_wdi <- function(file, indicatorname, sheet = 1) {
  
  header_row <- find_wb_header_row(file, sheet = sheet)
  
  df <- read_excel(
    file,
    sheet = sheet,
    skip = header_row - 1,
    .name_repair = "unique"
  )
  
  names(df) <- str_squish(names(df))
  
  required <- c("Country Name", "Country Code", "Indicator Name", "Indicator Code")
  missing_req <- setdiff(required, names(df))
  if (length(missing_req) > 0) {
    stop("Missing expected columns in ", file, ": ", paste(missing_req, collapse = ", "))
  }
  
  year_cols <- names(df)[str_detect(names(df), "^\\d{4}$")]
  if (length(year_cols) == 0) {
    stop("No year columns found in: ", file, "\nColumns are: ", paste(names(df), collapse = ", "))
  }
  
  out <- df %>%
    mutate(
      CountryName_raw = str_squish(as.character(.data[["Country Name"]])),
      Country         = str_squish(as.character(.data[["Country Code"]]))
    ) %>%
    filter(!is.na(Country), Country != "", !is.na(CountryName_raw), CountryName_raw != "") %>%
    pivot_longer(all_of(year_cols), names_to = "Year", values_to = indicatorname) %>%
    mutate(
      Year = as.integer(Year),
      !!indicatorname := suppressWarnings(as.numeric(.data[[indicatorname]]))
    ) %>%
    filter(!is.na(.data[[indicatorname]])) %>%
    transmute(
      Year = Year,
      Country = Country,
      CountryName = CountryName_raw,
      !!indicatorname := .data[[indicatorname]]
    ) %>%
    arrange(Country, Year)
  
  out
}

# ---- Run ONLY for reference_exchange_wb.xlsx ----
in_file <- file.path(PATH_ORIGINAL, "Reference", "reference_exchange_wb.xlsx")
if (!file.exists(in_file)) stop("File not found: ", in_file)

out_dir  <- file.path(PATH_FORMATTED, "reference")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

out_file <- file.path(out_dir, "reference_exchange.xlsx")

write_xlsx(
  format_worldbank_wdi(in_file, indicatorname = "exchange", sheet = 1),
  out_file
)

message("OK: reference_exchange_wb.xlsx -> ", file.path("reference", basename(out_file)))