# ------------------------------------------------------------
# Batch formatter: UNESCO (scan Original folder)
#
# INPUT:  DEI 5.0 Data/Original/**/**  files named like:
#         <driver>_<indicator_code>_unesco.xlsx
#         e.g., innovation_gde_rd_unesco.xlsx
#
# OUTPUT: DEI 5.0 Data/Formatted/<driver>_<indicator_code>.xlsx
#         (NO source suffix in formatted filename)
#
# EXPECTED DATA: a sheet "Data" (or first sheet) with columns like:
#         geoUnit / year / value   (names vary; we detect)
# ------------------------------------------------------------

library(readxl)
library(dplyr)
library(stringr)
library(writexl)
library(purrr)
library(countrycode)
library(rlang)

# ---- paths (your standard) ----
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

# ---- helpers ----
clean_names <- function(nm) {
  nm %>%
    str_replace_all("\u00A0", " ") %>%  # NBSP
    str_squish()
}

pick_col <- function(df_names, candidates) {
  hit <- intersect(candidates, df_names)
  if (length(hit) == 0) return(NA_character_)
  hit[[1]]
}

parse_driver_code_from_filename <- function(file) {
  base  <- tools::file_path_sans_ext(basename(file))
  parts <- str_split(base, "_")[[1]]
  parts <- parts[parts != ""]
  if (length(parts) < 3) stop("Bad filename (need driver_code_source): ", basename(file))
  
  driver <- parts[[1]]
  source <- parts[[length(parts)]]
  code   <- paste(parts[2:(length(parts) - 1)], collapse = "_")
  
  list(driver = driver, code = code, source = source)
}

read_unesco_sheet <- function(file) {
  sheets <- excel_sheets(file)
  sh <- if ("Data" %in% sheets) "Data" else sheets[[1]]
  df <- read_xlsx(file, sheet = sh)
  names(df) <- clean_names(names(df))
  df
}

format_one_unesco <- function(file) {
  message("Processing: ", basename(file))
  
  meta <- parse_driver_code_from_filename(file)
  if (tolower(meta$source) != "unesco") return(invisible(NULL))
  
  raw <- read_unesco_sheet(file)
  
  geo_col  <- pick_col(names(raw), c("geoUnit", "GeoUnit", "REF_AREA", "ref_area", "ISO3", "iso3", "Country", "country"))
  year_col <- pick_col(names(raw), c("year", "Year", "TIME_PERIOD", "time_period"))
  val_col  <- pick_col(names(raw), c("value", "Value", "OBS_VALUE", "obs_value"))
  
  if (any(is.na(c(geo_col, year_col, val_col)))) {
    stop("Missing required cols in ", basename(file),
         "\nFound cols: ", paste(names(raw), collapse = ", "))
  }
  
  code_sym <- rlang::sym(meta$code)
  
  out <- raw %>%
    dplyr::transmute(
      Country = toupper(as.character(.data[[geo_col]])),
      Year    = suppressWarnings(as.integer(.data[[year_col]])),
      !!code_sym := suppressWarnings(as.numeric(.data[[val_col]]))
    ) %>%
    dplyr::filter(!is.na(Year)) %>%
    dplyr::filter(stringr::str_detect(Country, "^[A-Z]{3}$")) %>%
    dplyr::group_by(Country, Year) %>%
    dplyr::summarise(!!code_sym := mean(.data[[meta$code]], na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(
      CountryName = dplyr::coalesce(
        countrycode::countrycode(Country, "iso3c", "country.name", nomatch = NA_character_),
        Country
      )
    ) %>%
    dplyr::arrange(Country, Year)
  
  # ---- base column ordering (no dplyr::select) ----
  keep <- c("Country", "CountryName", "Year", meta$code)
  miss <- setdiff(keep, names(out))
  if (length(miss) > 0) {
    stop("After transform, missing cols: ", paste(miss, collapse = ", "),
         "\nHave cols: ", paste(names(out), collapse = ", "),
         "\nFile: ", basename(file))
  }
  out <- out[, keep]
  
  out_dir <- file.path(PATH_FORMATTED, meta$driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  out_path <- file.path(out_dir, paste0(meta$driver, "_", meta$code, ".xlsx"))
  writexl::write_xlsx(out, out_path)
  
  message("OK: ", basename(file), " -> ", basename(out_path), " | rows: ", nrow(out))
}

# ---- batch run: scan Original recursively ----
unesco_files <- list.files(
  PATH_ORIGINAL,
  pattern = "_unesco\\.xlsx$",
  full.names = TRUE,
  recursive = TRUE,
  ignore.case = TRUE
)

if (length(unesco_files) == 0) {
  stop("No *_unesco.xlsx files found under: ", PATH_ORIGINAL)
}

purrr::walk(unesco_files, format_one_unesco)