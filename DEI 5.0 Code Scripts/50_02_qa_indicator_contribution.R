# ============================================================
# 50_02_qa_indicator_contribution.R
#
# PURPOSE:
#   Estimate each indicator's contribution to:
#   1) Index Score
#   2) Index Score Momentum
#
# METHOD:
#   Leave-one-indicator-out (LOO):
#   - rebuild the score pipeline without one indicator code
#   - compare baseline vs "without this indicator"
#
# INTERPRETATION:
#   Score_Contribution > 0      -> this indicator lifts the country's score
#   Score_Contribution < 0      -> this indicator drags the country's score down
#   Momentum_Contribution > 0   -> this indicator lifts the country's momentum
#   Momentum_Contribution < 0   -> this indicator drags the country's momentum down
#
# NOTE:
#   This is the most faithful QA approach for your methodology because
#   the pipeline re-scales multiple times and momentum is derived from
#   the annual score series.
#
# RUN AFTER:
#   40_17_construct_Aggregation.R
# ============================================================

library(tidyverse)
library(dplyr)
library(zoo)
library(scales)
library(writexl)

options(dplyr.summarise.inform = FALSE)

# -----------------------------
# User options
# -----------------------------
TARGET_COUNTRIES <- NULL   # example: c("IND", "THA")
TARGET_YEARS     <- NULL   # example: c(2023, 2025)
CODES_TO_RUN     <- NULL   # example: c("gov_mbl", "adlrt"); NULL = all codes
TOP_N            <- 15

# -----------------------------
# Basic checks
# -----------------------------
required_objects <- c(
  "Ex_Database_RTMI_LONG",
  "Index_Rebuild_Clusters",
  "Index_Rebuild_Components",
  "highbad"
)

missing_objects <- required_objects[!required_objects %in% ls()]
if (length(missing_objects) > 0) {
  stop(
    "Missing required objects in memory: ",
    paste(missing_objects, collapse = ", "),
    "\nRun this script after 40_17_construct_Aggregation.R in the same session."
  )
}

# -----------------------------
# Helper functions
# -----------------------------
stretch3add50 <- function(x) x * 3 + 50
subtract50divide3 <- function(x) (x - 50) / 3

safe_mean <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_abs_share <- function(x) {
  denom <- sum(abs(x), na.rm = TRUE)
  if (is.na(denom) || denom == 0) return(rep(NA_real_, length(x)))
  abs(x) / denom
}

safe_signed_share <- function(x) {
  denom <- sum(abs(x), na.rm = TRUE)
  if (is.na(denom) || denom == 0) return(rep(NA_real_, length(x)))
  x / denom
}

# -------------------------------------------------------
# Rebuild overall score from indicator long data
# Uses the same logic as 40_17 at the overall-score level
# -------------------------------------------------------
aggregate_index_from_long <- function(long_df,
                                      highbad,
                                      index_rebuild_clusters,
                                      index_rebuild_components) {
  
  meta_cols <- c("Country", "CountryName", "MC_Region", "WB_Region", "Income Group 2025", "Year")
  
  # 1) Indicator level: z-score by Code, then invert if needed
  indicators <- long_df %>%
    group_by(Code) %>%
    mutate(z_value = as.numeric(scale(value))) %>%
    ungroup() %>%
    mutate(
      z_value = ifelse(Code %in% highbad, z_value * -1, z_value),
      indicator_signal = z_value * Weight
    )
  
  # 2) Cluster level: mean(weighted indicator signal), then scale by Cluster
  clusters <- indicators %>%
    group_by(across(all_of(c(meta_cols, "Cluster")))) %>%
    summarise(value = safe_mean(indicator_signal), .groups = "drop") %>%
    group_by(Cluster) %>%
    mutate(value = as.numeric(scale(value))) %>%
    ungroup() %>%
    left_join(
      index_rebuild_clusters %>%
        select(Driver, Cluster, Component, ClusterWeight) %>%
        distinct(),
      by = "Cluster"
    )
  
  # 3) Component level: weight by ClusterWeight, mean, then scale by Component
  components <- clusters %>%
    mutate(value = value * ClusterWeight) %>%
    group_by(across(all_of(c(meta_cols, "Component")))) %>%
    summarise(value = safe_mean(value), .groups = "drop") %>%
    group_by(Component) %>%
    mutate(value = as.numeric(scale(value))) %>%
    ungroup() %>%
    left_join(
      index_rebuild_components %>%
        select(Component, CompWeight) %>%
        distinct(),
      by = "Component"
    )
  
  # 4) Overall score: weight by CompWeight, mean across components, then scale overall
  scores <- components %>%
    mutate(value = value * CompWeight) %>%
    group_by(across(all_of(meta_cols))) %>%
    summarise(`Index Score` = safe_mean(value), .groups = "drop") %>%
    mutate(`Index Score` = as.numeric(scale(`Index Score`))) %>%
    arrange(Country, Year)
  
  list(
    indicators = indicators,
    clusters   = clusters,
    components = components,
    scores     = scores
  )
}

# -------------------------------------------------------
# Rebuild overall score + momentum using 40_18 logic
# but only for Index Score / Index Score Momentum
# -------------------------------------------------------
build_score_momentum <- function(score_df) {
  
  out <- score_df %>%
    arrange(Country, Year) %>%
    group_by(Country) %>%
    mutate(
      .score_stretch = stretch3add50(`Index Score`),
      .base_2009 = rollmean(.score_stretch, 2, fill = 0, align = "right")[Year == 2009][1],
      t = Year - 2009,
      `Index Score Momentum` = case_when(
        t > 0 & !is.na(.base_2009) & .base_2009 != 0 ~ ((.score_stretch / .base_2009)^(1 / t) - 1) * 100,
        TRUE ~ NA_real_
      )
    ) %>%
    ungroup() %>%
    mutate(`Index Score` = subtract50divide3(.score_stretch)) %>%
    group_by(Country) %>%
    mutate(
      .mom_2010 = `Index Score Momentum`[Year == 2010][1],
      `Index Score Momentum` = case_when(
        Year %in% 2008:2010 & !is.na(.mom_2010) ~ .mom_2010,
        TRUE ~ as.numeric(`Index Score Momentum`)
      )
    ) %>%
    ungroup() %>%
    mutate(
      `Index Score` = rescale(`Index Score`, to = c(0, 100)),
      `Index Score Momentum` = rescale(`Index Score Momentum`, to = c(0, 100))
    ) %>%
    group_by(Year) %>%
    mutate(
      `Index Score Rank` = dense_rank(-`Index Score`),
      `Index Score Momentum Rank` = dense_rank(-`Index Score Momentum`)
    ) %>%
    ungroup() %>%
    select(
      Country, CountryName, MC_Region, WB_Region, `Income Group 2025`, Year,
      `Index Score`, `Index Score Momentum`,
      `Index Score Rank`, `Index Score Momentum Rank`
    )
  
  out
}

# -----------------------------
# Baseline rebuild
# -----------------------------
baseline_build <- aggregate_index_from_long(
  long_df = Ex_Database_RTMI_LONG,
  highbad = highbad,
  index_rebuild_clusters = Index_Rebuild_Clusters,
  index_rebuild_components = Index_Rebuild_Components
)

baseline_booklet <- build_score_momentum(baseline_build$scores)

# Quick diagnostic sheet:
# raw weighted indicator signal before higher-level re-scaling
baseline_indicator_signal <- baseline_build$indicators %>%
  select(
    Country, CountryName, MC_Region, WB_Region, `Income Group 2025`, Year,
    Code, Cluster, Component, Weight, z_value, indicator_signal
  ) %>%
  group_by(Country, Year, Cluster) %>%
  mutate(
    Cluster_Abs_Share    = safe_abs_share(indicator_signal),
    Cluster_Signed_Share = safe_signed_share(indicator_signal)
  ) %>%
  ungroup() %>%
  rename(
    Indicator_Z = z_value,
    Indicator_Signal = indicator_signal
  )

# -----------------------------
# Which codes to run
# -----------------------------
all_codes <- sort(unique(Ex_Database_RTMI_LONG$Code))

if (!is.null(CODES_TO_RUN)) {
  all_codes <- intersect(all_codes, CODES_TO_RUN)
}

if (length(all_codes) == 0) {
  stop("No indicator codes selected.")
}

code_lookup <- Ex_Database_RTMI_LONG %>%
  select(Code, Cluster, Component) %>%
  distinct()

# -----------------------------
# LOO contribution loop
# -----------------------------
contribution_list <- vector("list", length(all_codes))

for (i in seq_along(all_codes)) {
  
  code_i <- all_codes[i]
  message(sprintf("[%s/%s] Running %s", i, length(all_codes), code_i))
  
  cf_long <- Ex_Database_RTMI_LONG %>%
    filter(Code != code_i)
  
  cf_build <- aggregate_index_from_long(
    long_df = cf_long,
    highbad = highbad,
    index_rebuild_clusters = Index_Rebuild_Clusters,
    index_rebuild_components = Index_Rebuild_Components
  )
  
  cf_booklet <- build_score_momentum(cf_build$scores)
  
  contribution_list[[i]] <- baseline_booklet %>%
    left_join(
      cf_booklet %>%
        select(
          Country, Year,
          Score_without = `Index Score`,
          Momentum_without = `Index Score Momentum`,
          Score_Rank_without = `Index Score Rank`,
          Momentum_Rank_without = `Index Score Momentum Rank`
        ),
      by = c("Country", "Year")
    ) %>%
    mutate(
      Code = code_i,
      Score_Contribution = `Index Score` - Score_without,
      Momentum_Contribution = `Index Score Momentum` - Momentum_without,
      Score_Rank_Improvement = Score_Rank_without - `Index Score Rank`,
      Momentum_Rank_Improvement = Momentum_Rank_without - `Index Score Momentum Rank`
    ) %>%
    left_join(code_lookup, by = "Code") %>%
    select(
      Country, CountryName, MC_Region, WB_Region, `Income Group 2025`, Year,
      Code, Cluster, Component,
      `Index Score`, Score_without, Score_Contribution, Score_Rank_Improvement,
      `Index Score Momentum`, Momentum_without, Momentum_Contribution, Momentum_Rank_Improvement
    )
}

contributions_full <- bind_rows(contribution_list) %>%
  group_by(Country, Year) %>%
  mutate(
    Score_Abs_Share = safe_abs_share(Score_Contribution),
    Score_Signed_Share = safe_signed_share(Score_Contribution),
    Momentum_Abs_Share = safe_abs_share(Momentum_Contribution),
    Momentum_Signed_Share = safe_signed_share(Momentum_Contribution)
  ) %>%
  ungroup()

# -----------------------------
# Optional output filters
# IMPORTANT:
# We filter OUTPUTS only.
# We do NOT filter the input model, because that would change scaling.
# -----------------------------
contrib_out <- contributions_full
signal_out  <- baseline_indicator_signal
baseline_out <- baseline_booklet

if (!is.null(TARGET_COUNTRIES)) {
  contrib_out  <- contrib_out %>% filter(Country %in% TARGET_COUNTRIES)
  signal_out   <- signal_out %>% filter(Country %in% TARGET_COUNTRIES)
  baseline_out <- baseline_out %>% filter(Country %in% TARGET_COUNTRIES)
}

if (!is.null(TARGET_YEARS)) {
  contrib_out  <- contrib_out %>% filter(Year %in% TARGET_YEARS)
  signal_out   <- signal_out %>% filter(Year %in% TARGET_YEARS)
  baseline_out <- baseline_out %>% filter(Year %in% TARGET_YEARS)
}

latest_year <- max(baseline_out$Year, na.rm = TRUE)

latest_score_top_positive <- contrib_out %>%
  filter(Year == latest_year) %>%
  group_by(Country) %>%
  slice_max(order_by = Score_Contribution, n = TOP_N, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Country, desc(Score_Contribution))

latest_score_top_negative <- contrib_out %>%
  filter(Year == latest_year) %>%
  group_by(Country) %>%
  slice_min(order_by = Score_Contribution, n = TOP_N, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Country, Score_Contribution)

latest_momentum_top_positive <- contrib_out %>%
  filter(Year == latest_year) %>%
  group_by(Country) %>%
  slice_max(order_by = Momentum_Contribution, n = TOP_N, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Country, desc(Momentum_Contribution))

latest_momentum_top_negative <- contrib_out %>%
  filter(Year == latest_year) %>%
  group_by(Country) %>%
  slice_min(order_by = Momentum_Contribution, n = TOP_N, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Country, Momentum_Contribution)

country_year_summary <- contrib_out %>%
  group_by(Country, CountryName, Year) %>%
  summarise(
    Baseline_Score = first(`Index Score`),
    Baseline_Momentum = first(`Index Score Momentum`),
    Max_Positive_Score_Contribution = max(Score_Contribution, na.rm = TRUE),
    Max_Negative_Score_Contribution = min(Score_Contribution, na.rm = TRUE),
    Max_Positive_Momentum_Contribution = max(Momentum_Contribution, na.rm = TRUE),
    Max_Negative_Momentum_Contribution = min(Momentum_Contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Year), Country)

# -----------------------------
# Write outputs
# -----------------------------
dir.create("QA", showWarnings = FALSE)

out_file <- file.path(
  "QA",
  paste0("indicator_contribution_LOO_", Sys.Date(), ".xlsx")
)

write_xlsx(
  list(
    baseline_scores = baseline_out,
    baseline_indicator_signal = signal_out,
    contributions_full = contrib_out,
    latest_score_top_positive = latest_score_top_positive,
    latest_score_top_negative = latest_score_top_negative,
    latest_momentum_top_positive = latest_momentum_top_positive,
    latest_momentum_top_negative = latest_momentum_top_negative,
    country_year_summary = country_year_summary
  ),
  out_file
)

message("Done: ", out_file)