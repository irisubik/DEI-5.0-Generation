library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
#RUN THIS AFTER40_21_construct_Merge_Index_Driver!!!!!!!!!!!!!!!!!!!!!!!!!
# -----------------------------
# Paths
# -----------------------------
PATH_DATA <- "DEI 5.0 Data"
PATH_ORIGINAL <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")
PATH_CONFIG <- "DEI 5.0 Config"
PATH_DII4_data <- file.path(PATH_CONFIG, "DII4 Data for comparison")

# -----------------------------
# Read DII4 booklet file
# -----------------------------
DII4 <- read_excel(
  file.path(PATH_DII4_data, "Booklet_w_regional_info_2024-07-23.xlsx")
)

# DEI5 object already exists:
# DEI_5_Scores_SSU_FULL

# -----------------------------
# DII4: keep 2023 country rows
# -----------------------------
dii4_2023 <- DII4 %>%
  filter(IsCountry == 1, Year == 2023) %>%
  select(
    Country,
    CountryName,
    `Index Score Rank`,
    `Index Score Momentum Rank`,
    `Demand Rank`,
    `Supply Rank`,
    `Institutions Rank`,
    `Innovation Rank`,
    `Demand Momentum Rank`,
    `Supply Momentum Rank`,
    `Institutions Momentum Rank`,
    `Innovation Momentum Rank`
  ) %>%
  rename(
    CountryName_DII4 = CountryName,
    Index_Rank_DII4 = `Index Score Rank`,
    Index_Momentum_Rank_DII4 = `Index Score Momentum Rank`,
    Demand_Rank_DII4 = `Demand Rank`,
    Supply_Rank_DII4 = `Supply Rank`,
    Institutions_Rank_DII4 = `Institutions Rank`,
    Innovation_Rank_DII4 = `Innovation Rank`,
    Demand_Momentum_Rank_DII4 = `Demand Momentum Rank`,
    Supply_Momentum_Rank_DII4 = `Supply Momentum Rank`,
    Institutions_Momentum_Rank_DII4 = `Institutions Momentum Rank`,
    Innovation_Momentum_Rank_DII4 = `Innovation Momentum Rank`
  )

# -----------------------------
# DEI5: keep 2025 country rows
# -----------------------------
dii5_2025 <- DEI_5_Scores_SSU_FULL %>%
  filter(IsCountry == 1, Year == 2025) %>%
  select(
    CountryCode3,
    CountryName,
    DEIRank,
    MOMRank,
    Demand_DEIRank,
    Supply_DEIRank,
    Institutions_DEIRank,
    Innovation_DEIRank,
    Demand_MOMRank,
    Supply_MOMRank,
    Institutions_MOMRank,
    Innovation_MOMRank
  ) %>%
  rename(
    Country = CountryCode3,
    CountryName_DII5 = CountryName,
    Index_Rank_DII5 = DEIRank,
    Index_Momentum_Rank_DII5 = MOMRank,
    Demand_Rank_DII5 = Demand_DEIRank,
    Supply_Rank_DII5 = Supply_DEIRank,
    Institutions_Rank_DII5 = Institutions_DEIRank,
    Innovation_Rank_DII5 = Innovation_DEIRank,
    Demand_Momentum_Rank_DII5 = Demand_MOMRank,
    Supply_Momentum_Rank_DII5 = Supply_MOMRank,
    Institutions_Momentum_Rank_DII5 = Institutions_MOMRank,
    Innovation_Momentum_Rank_DII5 = Innovation_MOMRank
  )

# -----------------------------
# Join + calculate rank change
# positive = moved up
# negative = moved down
# -----------------------------
rank_change_wide <- dii4_2023 %>%
  full_join(dii5_2025, by = "Country") %>%
  mutate(
    CountryName = coalesce(CountryName_DII5, CountryName_DII4),
    
    Index_Rank_Change = Index_Rank_DII4 - Index_Rank_DII5,
    Index_Momentum_Rank_Change = Index_Momentum_Rank_DII4 - Index_Momentum_Rank_DII5,
    
    Demand_Rank_Change = Demand_Rank_DII4 - Demand_Rank_DII5,
    Supply_Rank_Change = Supply_Rank_DII4 - Supply_Rank_DII5,
    Institutions_Rank_Change = Institutions_Rank_DII4 - Institutions_Rank_DII5,
    Innovation_Rank_Change = Innovation_Rank_DII4 - Innovation_Rank_DII5,
    
    Demand_Momentum_Rank_Change = Demand_Momentum_Rank_DII4 - Demand_Momentum_Rank_DII5,
    Supply_Momentum_Rank_Change = Supply_Momentum_Rank_DII4 - Supply_Momentum_Rank_DII5,
    Institutions_Momentum_Rank_Change = Institutions_Momentum_Rank_DII4 - Institutions_Momentum_Rank_DII5,
    Innovation_Momentum_Rank_Change = Innovation_Momentum_Rank_DII4 - Innovation_Momentum_Rank_DII5
  ) %>%
  select(
    Country, CountryName,
    
    Index_Rank_DII4, Index_Rank_DII5, Index_Rank_Change,
    Index_Momentum_Rank_DII4, Index_Momentum_Rank_DII5, Index_Momentum_Rank_Change,
    
    Demand_Rank_DII4, Demand_Rank_DII5, Demand_Rank_Change,
    Supply_Rank_DII4, Supply_Rank_DII5, Supply_Rank_Change,
    Institutions_Rank_DII4, Institutions_Rank_DII5, Institutions_Rank_Change,
    Innovation_Rank_DII4, Innovation_Rank_DII5, Innovation_Rank_Change,
    
    Demand_Momentum_Rank_DII4, Demand_Momentum_Rank_DII5, Demand_Momentum_Rank_Change,
    Supply_Momentum_Rank_DII4, Supply_Momentum_Rank_DII5, Supply_Momentum_Rank_Change,
    Institutions_Momentum_Rank_DII4, Institutions_Momentum_Rank_DII5, Institutions_Momentum_Rank_Change,
    Innovation_Momentum_Rank_DII4, Innovation_Momentum_Rank_DII5, Innovation_Momentum_Rank_Change
  )

# -----------------------------
# Long version for QA
# -----------------------------
rank_change_long <- rank_change_wide %>%
  pivot_longer(
    cols = -c(Country, CountryName),
    names_to = c("Measure", "Version"),
    names_pattern = "(.*)_(DII4|DII5|Change)$",
    values_to = "Value"
  ) %>%
  pivot_wider(
    names_from = Version,
    values_from = Value
  ) %>%
  rename(
    Rank_2023_DII4 = DII4,
    Rank_2025_DII5 = DII5,
    Rank_Change = Change
  ) %>%
  arrange(Measure, desc(Rank_Change), Country)

# -----------------------------
# Quick QA tabs
# -----------------------------
top_index_gainers <- rank_change_wide %>%
  select(Country, CountryName, Index_Rank_DII4, Index_Rank_DII5, Index_Rank_Change) %>%
  arrange(desc(Index_Rank_Change)) %>%
  slice_head(n = 20)

top_index_drops <- rank_change_wide %>%
  select(Country, CountryName, Index_Rank_DII4, Index_Rank_DII5, Index_Rank_Change) %>%
  arrange(Index_Rank_Change) %>%
  slice_head(n = 20)

top_mom_gainers <- rank_change_wide %>%
  select(Country, CountryName, Index_Momentum_Rank_DII4, Index_Momentum_Rank_DII5, Index_Momentum_Rank_Change) %>%
  arrange(desc(Index_Momentum_Rank_Change)) %>%
  slice_head(n = 20)

top_mom_drops <- rank_change_wide %>%
  select(Country, CountryName, Index_Momentum_Rank_DII4, Index_Momentum_Rank_DII5, Index_Momentum_Rank_Change) %>%
  arrange(Index_Momentum_Rank_Change) %>%
  slice_head(n = 20)

# -----------------------------
# Export
# -----------------------------
dir.create("QA", showWarnings = FALSE)

write_xlsx(
  list(
    rank_change_wide = rank_change_wide,
    rank_change_long = rank_change_long,
    top_index_gainers = top_index_gainers,
    top_index_drops = top_index_drops,
    top_momentum_gainers = top_mom_gainers,
    top_momentum_drops = top_mom_drops
  ),
  file.path(
    "QA",
    paste0("DII4_2023_vs_DEI5_2025_rank_change_", Sys.Date(), ".xlsx")
  )
)