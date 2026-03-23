library(readr)
library(dplyr)
library(purrr)
library(janitor)
library(readxl)
library(writexl)
library(stringr)
# Project paths (relative to R project root)
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

input_dir  <- file.path(PATH_SOURCE_DB, "WGI")   
output_dir <- file.path(PATH_ORIGINAL, "Institutions")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
output_dir_fmt <- file.path(PATH_FORMATTED, "Institutions")
dir.create(output_dir_fmt, recursive = TRUE, showWarnings = FALSE)
# regql - rq; teror - pv; ctrlcrpt - cc; vanda - va

wgi_file <- file.path(input_dir, "wgidataset_with_sourcedata-2025.xlsx")
stopifnot(file.exists(wgi_file))

# Shorthand indicator code -> WGI sheet name
# regql - rq; teror - pv; ctrlcrpt - cc; vanda - va; govef - ge
wgi_specs <- tibble::tribble(
  ~indicator_code, ~sheet,
  "govef",        "ge",
  "regql",        "rq",
  "teror",        "pv",
  "ctrlcrpt",     "cc",
  "vanda",        "va"
)

# --- Helper: extract one sheet into standardized output ---
extract_wgi_sheet <- function(file, sheet, indicator_code) {
  
  df <- readxl::read_excel(file, sheet = sheet) %>% janitor::clean_names()
  
  nm <- names(df)
  
  # 1) exact match first (this is what your names(tmp) shows)
  if ("governance_estimate_approx_2_5_to_2_5" %in% nm) {
    estimate_col <- "governance_estimate_approx_2_5_to_2_5"
  } else {
    # 2) fallback: any governance_estimate*
    hits <- nm[grepl("^governance_estimate", nm)]
    estimate_col <- hits[1]
  }
  
  if (is.na(estimate_col) || is.null(estimate_col)) {
    message("DEBUG: columns on sheet = ", sheet)
    print(nm)
    stop("Could not find governance estimate column on sheet: ", sheet)
  }
  
  df %>%
    dplyr::transmute(
      Year    = as.integer(.data$year),
      Country = as.character(.data$economy_code),
      !!indicator_code := round(as.numeric(.data[[estimate_col]]), 4)
    )
}

# --- Helper: QA checks (year coverage + duplicates) ---
qa_checks <- function(df, label = "dataset") {
  message("\nQA: ", label)
  
  # year counts
  print(df %>% count(Year) %>% arrange(Year))
  
  # duplicates
  dups <- df %>%
    count(Year, Country) %>%
    filter(n > 1)
  
  if (nrow(dups) > 0) {
    message("WARNING: duplicates found (Year, Country):")
    print(dups)
  } else {
    message("OK: no duplicates by (Year, Country).")
  }
  
  invisible(df)
}

# --- Run: extract + write one CSV per indicator ---
results <- pmap(
  list(wgi_specs$indicator_code, wgi_specs$sheet),
  function(indicator_code, sheet) {
    df <- extract_wgi_sheet(wgi_file, sheet, indicator_code)
    
    out_name <- paste0("institutions_", indicator_code, "_wgi.csv")
    out_path <- file.path(output_dir, out_name)
    write_csv(df, out_path)
    out_xlsx_name <- paste0("institutions_", indicator_code, ".xlsx")  # no source suffix
    out_xlsx_path <- file.path(output_dir_fmt, out_xlsx_name)
    writexl::write_xlsx(df, out_xlsx_path)
    qa_checks(df, label = out_name)
    
    df
  }
)


