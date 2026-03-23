library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

# -----------------------------
# Paths
# -----------------------------
PATH_DATA <- "DEI 5.0 Data"
PATH_CONFIG <- "DEI 5.0 Config"
PATH_DII4_DATA <- file.path(PATH_CONFIG, "DII4 Data for comparison")

# -----------------------------
# Read DII4 booklet file
# -----------------------------
DII4 <- read_excel(
  file.path(PATH_DII4_DATA, "Booklet_w_regional_info_2024-07-23.xlsx")
)

# DII5 object must already exist in memory:
# Merged_State_Driver

if (!exists("Merged_State_Driver")) {
  stop("Merged_State_Driver not found. Run this script after 40_21_construct_Merge_Index_Driver.R")
}

# -----------------------------
# Helper: extract one year slice
# -----------------------------
get_slice <- function(df, year_value, suffix) {
  df %>%
    filter(IsCountry == 1, Year == year_value) %>%
    select(
      Country, CountryName,
      
      `Index Score`,
      `Index Score Momentum`,
      `Index Score Rank`,
      `Index Score Momentum Rank`,
      
      `Demand`,
      `Demand Momentum`,
      `Demand Rank`,
      `Demand Momentum Rank`,
      
      `Supply`,
      `Supply Momentum`,
      `Supply Rank`,
      `Supply Momentum Rank`,
      
      `Institutions`,
      `Institutions Momentum`,
      `Institutions Rank`,
      `Institutions Momentum Rank`,
      
      `Innovation`,
      `Innovation Momentum`,
      `Innovation Rank`,
      `Innovation Momentum Rank`
    ) %>%
    rename_with(
      ~ paste0(
        gsub(" ", "_", .x),
        "_",
        suffix
      ),
      -Country
    )
}

# -----------------------------
# Build comparison slices
# -----------------------------
dii4_2023 <- get_slice(DII4, 2023, "DII4_2023")
dei5_2023 <- get_slice(Merged_State_Driver, 2023, "DEI5_2023")
dei5_2025 <- get_slice(Merged_State_Driver, 2025, "DEI5_2025")

# -----------------------------
# Master comparison table
# -----------------------------
comparison_all <- dii4_2023 %>%
  full_join(dei5_2023, by = "Country") %>%
  full_join(dei5_2025, by = "Country") %>%
  mutate(
    CountryName = coalesce(
      CountryName_DEI5_2025,
      CountryName_DEI5_2023
    )
  )

# -----------------------------
# Helper functions
# -----------------------------
rank_change <- function(old_rank, new_rank) {
  old_rank - new_rank
}

score_change <- function(old_score, new_score) {
  new_score - old_score
}

# -----------------------------
# Add methodology / time / total deltas
# -----------------------------
comparison_all <- comparison_all %>%
  mutate(
    # ===== OVERALL SCORE =====
    Index_Score_Change_Method = score_change(Index_Score_DII4_2023, Index_Score_DEI5_2023),
    Index_Score_Change_Time   = score_change(Index_Score_DEI5_2023, Index_Score_DEI5_2025),
    Index_Score_Change_Total  = score_change(Index_Score_DII4_2023, Index_Score_DEI5_2025),
    
    Index_Momentum_Change_Method = score_change(Index_Score_Momentum_DII4_2023, Index_Score_Momentum_DEI5_2023),
    Index_Momentum_Change_Time   = score_change(Index_Score_Momentum_DEI5_2023, Index_Score_Momentum_DEI5_2025),
    Index_Momentum_Change_Total  = score_change(Index_Score_Momentum_DII4_2023, Index_Score_Momentum_DEI5_2025),
    
    Index_Rank_Change_Method = rank_change(Index_Score_Rank_DII4_2023, Index_Score_Rank_DEI5_2023),
    Index_Rank_Change_Time   = rank_change(Index_Score_Rank_DEI5_2023, Index_Score_Rank_DEI5_2025),
    Index_Rank_Change_Total  = rank_change(Index_Score_Rank_DII4_2023, Index_Score_Rank_DEI5_2025),
    
    Index_Momentum_Rank_Change_Method = rank_change(Index_Score_Momentum_Rank_DII4_2023, Index_Score_Momentum_Rank_DEI5_2023),
    Index_Momentum_Rank_Change_Time   = rank_change(Index_Score_Momentum_Rank_DEI5_2023, Index_Score_Momentum_Rank_DEI5_2025),
    Index_Momentum_Rank_Change_Total  = rank_change(Index_Score_Momentum_Rank_DII4_2023, Index_Score_Momentum_Rank_DEI5_2025),
    
    # ===== DEMAND =====
    Demand_Score_Change_Method = score_change(Demand_DII4_2023, Demand_DEI5_2023),
    Demand_Score_Change_Time   = score_change(Demand_DEI5_2023, Demand_DEI5_2025),
    Demand_Score_Change_Total  = score_change(Demand_DII4_2023, Demand_DEI5_2025),
    
    Demand_Momentum_Change_Method = score_change(Demand_Momentum_DII4_2023, Demand_Momentum_DEI5_2023),
    Demand_Momentum_Change_Time   = score_change(Demand_Momentum_DEI5_2023, Demand_Momentum_DEI5_2025),
    Demand_Momentum_Change_Total  = score_change(Demand_Momentum_DII4_2023, Demand_Momentum_DEI5_2025),
    
    Demand_Rank_Change_Method = rank_change(Demand_Rank_DII4_2023, Demand_Rank_DEI5_2023),
    Demand_Rank_Change_Time   = rank_change(Demand_Rank_DEI5_2023, Demand_Rank_DEI5_2025),
    Demand_Rank_Change_Total  = rank_change(Demand_Rank_DII4_2023, Demand_Rank_DEI5_2025),
    
    Demand_Momentum_Rank_Change_Method = rank_change(Demand_Momentum_Rank_DII4_2023, Demand_Momentum_Rank_DEI5_2023),
    Demand_Momentum_Rank_Change_Time   = rank_change(Demand_Momentum_Rank_DEI5_2023, Demand_Momentum_Rank_DEI5_2025),
    Demand_Momentum_Rank_Change_Total  = rank_change(Demand_Momentum_Rank_DII4_2023, Demand_Momentum_Rank_DEI5_2025),
    
    # ===== SUPPLY =====
    Supply_Score_Change_Method = score_change(Supply_DII4_2023, Supply_DEI5_2023),
    Supply_Score_Change_Time   = score_change(Supply_DEI5_2023, Supply_DEI5_2025),
    Supply_Score_Change_Total  = score_change(Supply_DII4_2023, Supply_DEI5_2025),
    
    Supply_Momentum_Change_Method = score_change(Supply_Momentum_DII4_2023, Supply_Momentum_DEI5_2023),
    Supply_Momentum_Change_Time   = score_change(Supply_Momentum_DEI5_2023, Supply_Momentum_DEI5_2025),
    Supply_Momentum_Change_Total  = score_change(Supply_Momentum_DII4_2023, Supply_Momentum_DEI5_2025),
    
    Supply_Rank_Change_Method = rank_change(Supply_Rank_DII4_2023, Supply_Rank_DEI5_2023),
    Supply_Rank_Change_Time   = rank_change(Supply_Rank_DEI5_2023, Supply_Rank_DEI5_2025),
    Supply_Rank_Change_Total  = rank_change(Supply_Rank_DII4_2023, Supply_Rank_DEI5_2025),
    
    Supply_Momentum_Rank_Change_Method = rank_change(Supply_Momentum_Rank_DII4_2023, Supply_Momentum_Rank_DEI5_2023),
    Supply_Momentum_Rank_Change_Time   = rank_change(Supply_Momentum_Rank_DEI5_2023, Supply_Momentum_Rank_DEI5_2025),
    Supply_Momentum_Rank_Change_Total  = rank_change(Supply_Momentum_Rank_DII4_2023, Supply_Momentum_Rank_DEI5_2025),
    
    # ===== INSTITUTIONS =====
    Institutions_Score_Change_Method = score_change(Institutions_DII4_2023, Institutions_DEI5_2023),
    Institutions_Score_Change_Time   = score_change(Institutions_DEI5_2023, Institutions_DEI5_2025),
    Institutions_Score_Change_Total  = score_change(Institutions_DII4_2023, Institutions_DEI5_2025),
    
    Institutions_Momentum_Change_Method = score_change(Institutions_Momentum_DII4_2023, Institutions_Momentum_DEI5_2023),
    Institutions_Momentum_Change_Time   = score_change(Institutions_Momentum_DEI5_2023, Institutions_Momentum_DEI5_2025),
    Institutions_Momentum_Change_Total  = score_change(Institutions_Momentum_DII4_2023, Institutions_Momentum_DEI5_2025),
    
    Institutions_Rank_Change_Method = rank_change(Institutions_Rank_DII4_2023, Institutions_Rank_DEI5_2023),
    Institutions_Rank_Change_Time   = rank_change(Institutions_Rank_DEI5_2023, Institutions_Rank_DEI5_2025),
    Institutions_Rank_Change_Total  = rank_change(Institutions_Rank_DII4_2023, Institutions_Rank_DEI5_2025),
    
    Institutions_Momentum_Rank_Change_Method = rank_change(Institutions_Momentum_Rank_DII4_2023, Institutions_Momentum_Rank_DEI5_2023),
    Institutions_Momentum_Rank_Change_Time   = rank_change(Institutions_Momentum_Rank_DEI5_2023, Institutions_Momentum_Rank_DEI5_2025),
    Institutions_Momentum_Rank_Change_Total  = rank_change(Institutions_Momentum_Rank_DII4_2023, Institutions_Momentum_Rank_DEI5_2025),
    
    # ===== INNOVATION =====
    Innovation_Score_Change_Method = score_change(Innovation_DII4_2023, Innovation_DEI5_2023),
    Innovation_Score_Change_Time   = score_change(Innovation_DEI5_2023, Innovation_DEI5_2025),
    Innovation_Score_Change_Total  = score_change(Innovation_DII4_2023, Innovation_DEI5_2025),
    
    Innovation_Momentum_Change_Method = score_change(Innovation_Momentum_DII4_2023, Innovation_Momentum_DEI5_2023),
    Innovation_Momentum_Change_Time   = score_change(Innovation_Momentum_DEI5_2023, Innovation_Momentum_DEI5_2025),
    Innovation_Momentum_Change_Total  = score_change(Innovation_Momentum_DII4_2023, Innovation_Momentum_DEI5_2025),
    
    Innovation_Rank_Change_Method = rank_change(Innovation_Rank_DII4_2023, Innovation_Rank_DEI5_2023),
    Innovation_Rank_Change_Time   = rank_change(Innovation_Rank_DEI5_2023, Innovation_Rank_DEI5_2025),
    Innovation_Rank_Change_Total  = rank_change(Innovation_Rank_DII4_2023, Innovation_Rank_DEI5_2025),
    
    Innovation_Momentum_Rank_Change_Method = rank_change(Innovation_Momentum_Rank_DII4_2023, Innovation_Momentum_Rank_DEI5_2023),
    Innovation_Momentum_Rank_Change_Time   = rank_change(Innovation_Momentum_Rank_DEI5_2023, Innovation_Momentum_Rank_DEI5_2025),
    Innovation_Momentum_Rank_Change_Total  = rank_change(Innovation_Momentum_Rank_DII4_2023, Innovation_Momentum_Rank_DEI5_2025)
  )

# -----------------------------
# Compact summary sheet
# -----------------------------
summary_wide <- comparison_all %>%
  select(
    Country, CountryName,
    
    Index_Score_DII4_2023,
    Index_Score_DEI5_2023,
    Index_Score_DEI5_2025,
    Index_Score_Change_Method,
    Index_Score_Change_Time,
    Index_Score_Change_Total,
    
    Index_Score_Rank_DII4_2023,
    Index_Score_Rank_DEI5_2023,
    Index_Score_Rank_DEI5_2025,
    Index_Rank_Change_Method,
    Index_Rank_Change_Time,
    Index_Rank_Change_Total,
    
    Index_Score_Momentum_DII4_2023,
    Index_Score_Momentum_DEI5_2023,
    Index_Score_Momentum_DEI5_2025,
    Index_Momentum_Change_Method,
    Index_Momentum_Change_Time,
    Index_Momentum_Change_Total,
    
    Index_Score_Momentum_Rank_DII4_2023,
    Index_Score_Momentum_Rank_DEI5_2023,
    Index_Score_Momentum_Rank_DEI5_2025,
    Index_Momentum_Rank_Change_Method,
    Index_Momentum_Rank_Change_Time,
    Index_Momentum_Rank_Change_Total
  ) %>%
  arrange(desc(Index_Rank_Change_Total), Country)

# -----------------------------
# Long version for easier filtering
# -----------------------------
make_long_block <- function(df, measure_prefix, label) {
  df %>%
    transmute(
      Country,
      CountryName,
      Measure = label,
      
      Value_DII4_2023 = .data[[paste0(measure_prefix, "_DII4_2023")]],
      Value_DEI5_2023 = .data[[paste0(measure_prefix, "_DEI5_2023")]],
      Value_DEI5_2025 = .data[[paste0(measure_prefix, "_DEI5_2025")]],
      
      Change_Method = .data[[paste0(label, "_Change_Method")]],
      Change_Time   = .data[[paste0(label, "_Change_Time")]],
      Change_Total  = .data[[paste0(label, "_Change_Total")]]
    )
}

# easier to construct directly instead of generic lookup for all names
summary_long <- bind_rows(
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Index Score Rank",
      Value_DII4_2023 = Index_Score_Rank_DII4_2023,
      Value_DEI5_2023 = Index_Score_Rank_DEI5_2023,
      Value_DEI5_2025 = Index_Score_Rank_DEI5_2025,
      Change_Method = Index_Rank_Change_Method,
      Change_Time   = Index_Rank_Change_Time,
      Change_Total  = Index_Rank_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Index Score",
      Value_DII4_2023 = Index_Score_DII4_2023,
      Value_DEI5_2023 = Index_Score_DEI5_2023,
      Value_DEI5_2025 = Index_Score_DEI5_2025,
      Change_Method = Index_Score_Change_Method,
      Change_Time   = Index_Score_Change_Time,
      Change_Total  = Index_Score_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Index Momentum Rank",
      Value_DII4_2023 = Index_Score_Momentum_Rank_DII4_2023,
      Value_DEI5_2023 = Index_Score_Momentum_Rank_DEI5_2023,
      Value_DEI5_2025 = Index_Score_Momentum_Rank_DEI5_2025,
      Change_Method = Index_Momentum_Rank_Change_Method,
      Change_Time   = Index_Momentum_Rank_Change_Time,
      Change_Total  = Index_Momentum_Rank_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Index Momentum",
      Value_DII4_2023 = Index_Score_Momentum_DII4_2023,
      Value_DEI5_2023 = Index_Score_Momentum_DEI5_2023,
      Value_DEI5_2025 = Index_Score_Momentum_DEI5_2025,
      Change_Method = Index_Momentum_Change_Method,
      Change_Time   = Index_Momentum_Change_Time,
      Change_Total  = Index_Momentum_Change_Total
    ),
  
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Demand Rank",
      Value_DII4_2023 = Demand_Rank_DII4_2023,
      Value_DEI5_2023 = Demand_Rank_DEI5_2023,
      Value_DEI5_2025 = Demand_Rank_DEI5_2025,
      Change_Method = Demand_Rank_Change_Method,
      Change_Time   = Demand_Rank_Change_Time,
      Change_Total  = Demand_Rank_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Supply Rank",
      Value_DII4_2023 = Supply_Rank_DII4_2023,
      Value_DEI5_2023 = Supply_Rank_DEI5_2023,
      Value_DEI5_2025 = Supply_Rank_DEI5_2025,
      Change_Method = Supply_Rank_Change_Method,
      Change_Time   = Supply_Rank_Change_Time,
      Change_Total  = Supply_Rank_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Institutions Rank",
      Value_DII4_2023 = Institutions_Rank_DII4_2023,
      Value_DEI5_2023 = Institutions_Rank_DEI5_2023,
      Value_DEI5_2025 = Institutions_Rank_DEI5_2025,
      Change_Method = Institutions_Rank_Change_Method,
      Change_Time   = Institutions_Rank_Change_Time,
      Change_Total  = Institutions_Rank_Change_Total
    ),
  comparison_all %>%
    transmute(
      Country, CountryName, Measure = "Innovation Rank",
      Value_DII4_2023 = Innovation_Rank_DII4_2023,
      Value_DEI5_2023 = Innovation_Rank_DEI5_2023,
      Value_DEI5_2025 = Innovation_Rank_DEI5_2025,
      Change_Method = Innovation_Rank_Change_Method,
      Change_Time   = Innovation_Rank_Change_Time,
      Change_Total  = Innovation_Rank_Change_Total
    )
) %>%
  arrange(Measure, desc(Change_Total), Country)

# -----------------------------
# Quick check tabs
# -----------------------------
top_method_gainers <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DII4_2023,
         Index_Score_Rank_DEI5_2023,
         Index_Rank_Change_Method) %>%
  arrange(desc(Index_Rank_Change_Method)) %>%
  slice_head(n = 20)

top_method_drops <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DII4_2023,
         Index_Score_Rank_DEI5_2023,
         Index_Rank_Change_Method) %>%
  arrange(Index_Rank_Change_Method) %>%
  slice_head(n = 20)

top_time_gainers <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DEI5_2023,
         Index_Score_Rank_DEI5_2025,
         Index_Rank_Change_Time) %>%
  arrange(desc(Index_Rank_Change_Time)) %>%
  slice_head(n = 20)

top_time_drops <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DEI5_2023,
         Index_Score_Rank_DEI5_2025,
         Index_Rank_Change_Time) %>%
  arrange(Index_Rank_Change_Time) %>%
  slice_head(n = 20)

top_total_gainers <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DII4_2023,
         Index_Score_Rank_DEI5_2025,
         Index_Rank_Change_Total) %>%
  arrange(desc(Index_Rank_Change_Total)) %>%
  slice_head(n = 20)

top_total_drops <- summary_wide %>%
  select(Country, CountryName,
         Index_Score_Rank_DII4_2023,
         Index_Score_Rank_DEI5_2025,
         Index_Rank_Change_Total) %>%
  arrange(Index_Rank_Change_Total) %>%
  slice_head(n = 20)

# -----------------------------
# Write out
# -----------------------------
dir.create("QA", showWarnings = FALSE)

write_xlsx(
  list(
    summary_wide = summary_wide,
    summary_long = summary_long,
    comparison_all = comparison_all,
    top_method_gainers = top_method_gainers,
    top_method_drops = top_method_drops,
    top_time_gainers = top_time_gainers,
    top_time_drops = top_time_drops,
    top_total_gainers = top_total_gainers,
    top_total_drops = top_total_drops
  ),
  file.path(
    "QA",
    paste0("DII4_2023_vs_DEI5_2023_2025_method_vs_time_", Sys.Date(), ".xlsx")
  )
)