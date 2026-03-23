# ============================================================
# 10_extract_bigdb.R
# Purpose: Extract indicator-level files from large source DBs
# Layer:   DEI 5.0 – Layer 1 (Data preparation)
# ============================================================

library(tidyverse)
library(readxl)
library(writexl)

# ---- Paths -------------------------------------------------
path_source <- "DEI 5.0 Data/Original/Source_DB"
path_output <- "DEI 5.0 Data/Original/Demand"
path_config <- "DEI 5.0 Config"

# ---- Load mapping (Excel) ----------------------------------
findex_map <- read_excel(
  file.path(path_config, "findex_indicator_map.xlsx")
) %>%
  filter(source == "findex")

# ---- Load Findex master once -------------------------------
findex_raw <- read_excel(
  file.path(path_source, "GlobalFindexDatabase2025.xlsx"),
  sheet = unique(findex_map$sheet)
)

# ---- Core extraction loop ----------------------------------
for (i in seq_len(nrow(findex_map))) {
  
  driver         <- findex_map$driver[i]
  indicator_code <- findex_map$indicator_code[i]
  fin_col        <- findex_map$fin_col[i]
  
  message("Extracting Findex indicator: ", indicator_code, " (", fin_col, ")")
  
  df_out <- findex_raw %>%
    select(
      Country  = codewb,
      Year = year,
      !!indicator_code := all_of(fin_col),
      group,
      group2
    ) %>%
    filter(
      group  == "all",
      group2 == "all"
    ) %>%
    select(Country, Year, all_of(indicator_code)) %>%
    arrange(Country, Year)
  
  # ---- Output file -----------------------------------------
  out_file <- paste0(driver, "_", indicator_code, "_findex.xlsx")
  
  df_out <- df_out %>%
    mutate(
      !!indicator_code := round(as.numeric(.data[[indicator_code]]), 4),
      Year = as.integer(Year)
    )
  
  write_xlsx(
    df_out,
    path = file.path(path_output, out_file)
  )
}

message("✔ Findex extraction complete.")

# ============================================================
# GSMA (Mobile Connectivity Index) extraction
# ============================================================

# ---- Load GSMA mapping -------------------------------------
gsma_map <- read_excel(
  file.path(path_config, "gsma_indicator_map.xlsx")
) %>%
  filter(source == "gsma")

# ---- Load GSMA master once ---------------------------------
# Note: GSMA file has header rows before the actual column names
gsma_raw <- read_excel(
  file.path(path_source, "MCI_data_2025.xlsx"),
  sheet = unique(gsma_map$sheet),
  skip = 2
)

# ---- Core extraction loop ----------------------------------
for (i in seq_len(nrow(gsma_map))) {
  
  driver         <- gsma_map$driver[i]
  indicator_code <- gsma_map$indicator_code[i]
  gsma_col       <- gsma_map$gsma_col[i]
  
  message("Extracting GSMA indicator: ", indicator_code, " (", gsma_col, ")")
  
  df_out <- gsma_raw %>%
    select(
      Country = `ISO Code`,
      Year    = Year,
      !!indicator_code := all_of(gsma_col)
    ) %>%
    arrange(Country, Year)
  
  # ---- Output file -----------------------------------------
  out_file <- paste0(driver, "_", indicator_code, "_gsma.xlsx")
  
  df_out <- df_out %>%
    mutate(
      !!indicator_code := round(as.numeric(.data[[indicator_code]]), 4),
      Year = as.integer(Year)
    )
  
  write_xlsx(
    df_out,
    path = file.path(path_output, out_file) #path needs to be changed here 
  )
}

message("✔ GSMA extraction complete.")

