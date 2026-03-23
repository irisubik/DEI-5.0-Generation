# =========================================================
# 0) Libraries
# =========================================================
library(tidyverse)
library(readxl)
library(stringr)



library(dplyr)
library(tidyr)

library(purrr)
# =========================================================
# 1) File paths
# =========================================================
bready_file <- "C:/Users/xniu02/Box/Digital Planet - Main/1 - Digital Intelligence Index/DII 5.0/2026 Updating/DEI 5.0 Generation/DEI 5.0 Data/Original/Source_DB/businessready/2025/B-READY_ALL_DATA_2025/01_B-READY-2025-PILLAR-TOPIC-SCORES.xlsx"

dii_file <- "C:/Users/xniu02/OneDrive - Tufts/Desktop/DII 4.0 Index Construction 240319/DII 4.0 Index Construction 240628 - all updates - git - full - ITU2 - PARw2/Database Prints/Index_Database_Long_no_Estimations_2024-07-23.xlsx"

bready <- read_excel(bready_file)
dii    <- read_excel(dii_file)


# =========================================================
# 2) Your replacement map
#    (Edit/extend this table as needed)
#    topic_sheet must match the Excel tab name exactly.
#    bready_pillar must match the pillar column name exactly.
# =========================================================
replacement_map <- tribble(
  ~Code,        ~topic_sheet,             ~bready_pillar,
  "credi",      "05_Financial_Services",  "Pillar 2: Accessibility Of Information In Credit Infrastructure",
  "enfct_cost", "08_Dispute_Resolution",  "Pillar 3: Ease Of Resolving A Commercial Dispute",
  "minpi",      "09_Market_Competition",  "Pillar 1: Quality Of Regulations That Promote Market Competition",
  "enfct_time", "08_Dispute_Resolution",  "Pillar 2: Public Services For Dispute Resolution",
  "ttppt",      "07_Taxation",            "Pillar 3: Operational Efficiency Of Tax System In Practice"
) %>%
  mutate(
    pillar_num = as.integer(str_match(bready_pillar, "Pillar\\s+(\\d)")[,2]),
    pillar_overall_col = paste0("Pillar ", pillar_num, " Overall")
  )



# =========================================================
# 3) Read DII long database
#    Expected columns: Country, Year, Code, value
# =========================================================
dii <- dii %>%
  mutate(
    Country = as.character(Country),
    Year    = as.numeric(Year),
    Code    = as.character(Code),
    value   = suppressWarnings(as.numeric(value))
  )

# =========================================================
# 4) Function to extract "pillar overall" scores from a topic sheet
#
#    Topic sheets have a couple blank/header rows. Empirically, data starts after 2 rows:
#    - We use skip = 2 to land on the header row with "Economy", "Economy Code", etc.
#    - We keep ONLY pillar columns without ".1", ".2" suffix (those are subcategories)
# =========================================================
read_bready_topic_overalls <- function(xlsx_path, sheet_name, search_n = 15) {
  
  # sniff for header row (merged rows problem)
  sniff <- read_excel(xlsx_path, sheet = sheet_name, n_max = search_n, col_names = FALSE)
  
  header_row <- which(
    apply(sniff, 1, function(r)
      any(str_detect(as.character(r), regex("Economy\\s*Code|ISO\\s*code|Country\\s*code", ignore_case = TRUE)))
    )
  )[1]
  
  if (is.na(header_row)) {
    stop(paste0("Could not detect header row in sheet ", sheet_name))
  }
  
  raw <- read_excel(xlsx_path, sheet = sheet_name, skip = header_row - 1)
  
  cn <- names(raw)
  
  # identify key columns
  code_col <- cn[str_detect(cn, regex("^Economy\\s*Code$|ISO\\s*Code|Country\\s*Code", ignore_case = TRUE))][1]
  name_col <- cn[str_detect(cn, regex("^Economy$|Country$|Economy\\s*Name|Country\\s*Name", ignore_case = TRUE))][1]
  
  if (is.na(code_col)) {
    stop(paste0("Cannot find Economy Code column in sheet ", sheet_name,
                ". Columns: ", paste(cn, collapse=" | ")))
  }
  
  # pillar overall columns in this file are "Pillar 1 Overall", etc.
  pillar_cols <- cn[str_detect(cn, "^Pillar\\s+[123]\\s+Overall$")]
  
  if (length(pillar_cols) == 0) {
    stop(paste0("No 'Pillar X Overall' columns found in sheet ", sheet_name,
                ". Columns: ", paste(cn, collapse=" | ")))
  }
  
  raw %>%
    transmute(
      Economy = if (!is.na(name_col)) as.character(.data[[name_col]]) else NA_character_,
      Country = as.character(.data[[code_col]]),
      across(all_of(pillar_cols), ~ suppressWarnings(as.numeric(.x)))
    ) %>%
    filter(!is.na(Country), Country != "") %>%
    pivot_longer(
      cols = all_of(pillar_cols),
      names_to = "pillar_overall_col",
      values_to = "bready_value"
    ) %>%
    mutate(topic_sheet = sheet_name) %>%
    filter(!is.na(bready_value))
}
# =========================================================
# 5) Read only the B-READY topic sheets you need (from map)
# =========================================================
topic_sheets_needed <- replacement_map %>% distinct(topic_sheet) %>% pull(topic_sheet)

bready_overalls_long <- map_dfr(
  topic_sheets_needed,
  ~ read_bready_topic_overalls(bready_file, .x)
)
# =========================================================
# 6) Build DII "recent window" measure (recommended)
#    Compare B-READY 2025 vs DII average 2019–2023
#    You can change the window if you want.
# =========================================================
dii <- read_excel(dii_file) %>%
  mutate(
    Country = as.character(Country),
    Year    = as.numeric(Year),
    Code    = as.character(Code),
    value   = suppressWarnings(as.numeric(value))
  )

# recent window average
window_start <- 2019
window_end   <- 2023

dii_recent <- dii %>%
  filter(Code %in% replacement_map$Code, Year >= window_start, Year <= window_end) %>%
  group_by(Country, Code) %>%
  summarise(
    dii_value = mean(value, na.rm = TRUE),
    n_years   = sum(!is.na(value)),
    .groups   = "drop"
  )

paired <- dii_recent %>%
  left_join(replacement_map, by = "Code") %>%
  inner_join(
    bready_overalls_long,
    by = c("Country", "topic_sheet", "pillar_overall_col")
  )

corr_results <- paired %>%
  group_by(Code, topic_sheet, bready_pillar, pillar_overall_col) %>%
  summarise(
    n_countries = n(),
    dii_years_median = median(n_years, na.rm = TRUE),
    pearson_r = cor(dii_value, bready_value, use="pairwise.complete.obs"),
    r_squared = pearson_r^2,
    spearman_rho = cor(dii_value, bready_value, use="pairwise.complete.obs", method="spearman"),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared))

print(corr_results)

# =========================================================
# 9) Optional: also run a "latest-year only" check
#    (If you want to see sensitivity using DII=2023 only)
# =========================================================
dii_2023 <- dii %>%
  filter(Code %in% replacement_map$Code, Year == 2023) %>%
  transmute(Country, Code, dii_value_2023 = suppressWarnings(as.numeric(value))) %>%
  filter(!is.na(dii_value_2023))

paired_2023 <- dii_2023 %>%
  left_join(replacement_map, by = "Code") %>%
  inner_join(
    bready_topic_long,
    by = c("Country", "topic_sheet", "bready_pillar")
  )

corr_results_2023 <- paired_2023 %>%
  group_by(Code, topic_sheet, bready_pillar) %>%
  summarise(
    n_countries = n(),
    pearson_r = cor(dii_value_2023, bready_value, use = "pairwise.complete.obs", method = "pearson"),
    r_squared = pearson_r^2,
    spearman_rho = cor(dii_value_2023, bready_value, use = "pairwise.complete.obs", method = "spearman"),
    .groups = "drop"
  ) %>%
  arrange(desc(r_squared))

print(corr_results_2023)

# =========================================================
# 10) Optional export
# =========================================================
# writexl::write_xlsx(
#   list(
#     corr_recent_window = corr_results,
#     corr_2023_only     = corr_results_2023,
#     paired_recent      = paired,
#     paired_2023        = paired_2023
#   ),
#   path = paste0("BREADY_vs_DII_R2_checks_", Sys.Date(), ".xlsx")
# )
