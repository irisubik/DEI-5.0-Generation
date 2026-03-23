library(readxl)
library(dplyr)
library(stringr)
library(readr)
library(tibble)
library(writexl)

# -----------------------------
# Paths
# -----------------------------
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")

BREADY_2024_FILE <- file.path(PATH_SOURCE_DB, "businessready", "01_B-READY-2024-PILLAR-TOPIC-SCORES-2024.xlsx")
BREADY_2025_FILE <- file.path(PATH_SOURCE_DB, "businessready", "01_B-READY-2025-PILLAR-TOPIC-SCORES-2025.xlsx")

# -----------------------------
# Helpers
# -----------------------------
clean_names_basic <- function(x) {
  x <- as.character(x)
  x %>%
    str_replace_all("\u00A0", " ") %>%
    str_replace_all("\r|\n", " ") %>%
    str_squish()
}

read_sheet_clean_simple <- function(path, sheet) {
  df <- read_xlsx(path, sheet = sheet)
  names(df) <- clean_names_basic(names(df))
  df
}

# Topic tabs are "report-layout"; read without headers, find true header row, then assign names
read_bready_topic_table <- function(path, sheet, header_keys = c("EconomyCode", "Economy Code")) {
  raw <- read_xlsx(path, sheet = sheet, col_names = FALSE)
  
  raw_chr <- raw %>%
    mutate(across(everything(), ~ clean_names_basic(.x)))
  
  # Find row containing ANY of the header keys (substring match, not exact)
  header_row <- which(apply(raw_chr, 1, function(r) {
    any(vapply(header_keys, function(k) any(str_detect(r, fixed(k))), logical(1)))
  }))[1]
  
  if (is.na(header_row)) {
    stop("Cannot find header row with Economy code fields in sheet: ", sheet)
  }
  
  header_vals <- as.character(unlist(raw_chr[header_row, ], use.names = FALSE))
  header_vals <- ifelse(is.na(header_vals) | header_vals == "", NA_character_, header_vals)
  
  # fill blanks by carrying left value across (merged cells)
  for (j in seq_along(header_vals)) {
    if (is.na(header_vals[j]) && j > 1) header_vals[j] <- header_vals[j - 1]
  }
  
  header_vals <- make.unique(header_vals, sep = "...") %>% clean_names_basic()
  
  df <- raw[(header_row + 1):nrow(raw), , drop = FALSE]
  names(df) <- header_vals
  df
}

# pick first existing column from candidate list (exact after cleaning)
pick_col <- function(df, candidates) {
  nms <- clean_names_basic(names(df))
  cand <- clean_names_basic(candidates)
  hit <- cand[cand %in% nms][1]
  if (is.na(hit)) return(NA_character_)
  hit
}

# Extract: Country, Year, value (no pivot)
extract_metric_year <- function(df, metric_candidates, year, code) {
  names(df) <- clean_names_basic(names(df))
  
  code_col <- pick_col(df, c("Economy Code", "EconomyCode"))
  name_col <- pick_col(df, c("EconomyName", "Economy", "Economy Name"))
  metric_col <- pick_col(df, metric_candidates)
  
  if (is.na(metric_col)) {
    stop(
      "Metric column not found. Tried: ",
      paste(clean_names_basic(metric_candidates), collapse = " OR "),
      "\nAvailable columns include:\n- ",
      paste(head(names(df), 80), collapse = "\n- ")
    )
  }
  if (is.na(code_col) | is.na(name_col)) {
    stop("Cannot find Economy code/name columns.")
  }
  
  out <- df %>%
    transmute(
      Country     = as.character(.data[[code_col]]),
      CountryName = as.character(.data[[name_col]]),
      Year        = as.integer(year),
      val         = suppressWarnings(as.numeric(.data[[metric_col]]))
    ) %>%
    mutate(Country = str_squish(Country)) %>%
    filter(!is.na(Country) & Country != "")
  
  # rename val -> <code>
  names(out)[names(out) == "val"] <- code
  out
}

write_original_indicator <- function(df, driver, code, source_suffix = "bready") {
  out_dir <- file.path(PATH_ORIGINAL, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(out_dir, paste0(driver, "_", code, "_", source_suffix, ".csv"))
  write_csv(df, out_path, na = "")
  out_path
}

write_formatted_indicator <- function(df, driver, code) {
  out_dir <- file.path(PATH_FORMATTED, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  out_path <- file.path(out_dir, paste0(driver, "_", code, ".xlsx"))
  
  df_xlsx <- df %>%
    select(Country, Year, all_of(code)) %>%
    arrange(Country, Year)
  
  write_xlsx(df_xlsx, out_path)
  out_path
}

# -----------------------------
# Mapping
# -----------------------------
TAB_PILLAR <- "00_B-READY_Pillar_Score"

SPECS <- tribble(
  ~driver,        ~indicator_code, ~sheet,                  ~metric_candidates,
  "institutions", "regframe",      TAB_PILLAR,              c("Pillar 1 Regulatory Framework"),
  "institutions", "pubsrvic",      TAB_PILLAR,              c("Pillar 2 Public Services"),
  "institutions", "opeffi",        TAB_PILLAR,              c("Pillar 3 Operational Efficiency"),
  
  "supply",       "credi",         "05_Financial_Services", c("Pillar 2 Overall", "Pillar II Overall"),
  "innovation",   "loans",         "05_Financial_Services", c("Category 3.1 Overall"),
  "innovation",   "opeffi_buz",    "01_Business_Entry",     c("Pillar 3 Overall", "Pillar III Overall"),
  "innovation",   "labor",         "04_Labor",              c("Labor Overall")
)

# -----------------------------
# Run
# -----------------------------
message("B-READY: extract 2024 + 2025, add Year, write original(csv) + formatted(xlsx)")

for (i in seq_len(nrow(SPECS))) {
  drv   <- SPECS$driver[i]
  code  <- SPECS$indicator_code[i]
  sheet <- SPECS$sheet[i]
  mcan  <- SPECS$metric_candidates[[i]]
  
  message("Processing: ", drv, " / ", code, " | tab: ", sheet)
  
  # read raw tables
  if (sheet == TAB_PILLAR) {
    df24_raw <- read_sheet_clean_simple(BREADY_2024_FILE, sheet)
    df25_raw <- read_sheet_clean_simple(BREADY_2025_FILE, sheet)
  } else {
    df24_raw <- read_bready_topic_table(BREADY_2024_FILE, sheet)
    df25_raw <- read_bready_topic_table(BREADY_2025_FILE, sheet)
  }
  
  df24 <- extract_metric_year(df24_raw, mcan, 2024, code)
  df25 <- extract_metric_year(df25_raw, mcan, 2025, code)
  
  df <- bind_rows(df24, df25) %>%
    distinct(Country, Year, .keep_all = TRUE) %>%
    arrange(Country, Year)
  
  p1 <- write_original_indicator(df, drv, code, "bready")
  p2 <- write_formatted_indicator(df, drv, code)
  
  message("  wrote original : ", p1)
  message("  wrote formatted: ", p2)
}

message("Done.")