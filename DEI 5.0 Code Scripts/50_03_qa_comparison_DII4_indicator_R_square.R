library(readxl)
library(dplyr)
library(readr)
library(writexl)
library(tidyr)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")
PATH_CONFIG    <- "DEI 5.0 Config"
PATH_DII4_data <- file.path(PATH_CONFIG, "DII4 Data for comparison")
PATH_DATABASE  <- "Database Prints"
PATH_QA        <- "QA"

dir.create(PATH_QA, showWarnings = FALSE, recursive = TRUE)

# files
old_file <- file.path(PATH_DII4_data, "Index_Database_Long_no_Estimations_2024-07-23.xlsx")
new_file <- file.path(PATH_DATABASE, "Index_Database_Long_no_Estimations_2026-03-17.xlsx")

out_compare_csv  <- file.path(PATH_QA, "DEI_version_comparison_database_no_estimation.csv")
#out_matched_csv  <- file.path(PATH_QA, "DEI_version_comparison_matched_only.csv")
out_r2_xlsx      <- file.path(PATH_QA, "DEI_version_comparison_R2.xlsx")
#out_split_xlsx   <- file.path(PATH_QA, "DEI_version_comparison_database_no_estimation_split.xlsx")

# -----------------------------
# helper: standardize columns
# -----------------------------
standardize_long <- function(df, version_name) {
  nm <- names(df)
  
  if ("Country Name" %in% nm && !("CountryName" %in% nm)) {
    df <- df %>% rename(CountryName = `Country Name`)
  }
  if ("country_name" %in% nm && !("CountryName" %in% nm)) {
    df <- df %>% rename(CountryName = country_name)
  }
  if ("value" %in% nm && !("Value" %in% nm)) {
    df <- df %>% rename(Value = value)
  }
  
  needed <- c("Country", "CountryName", "Year", "Code", "Cluster", "Component", "Value")
  missing_cols <- setdiff(needed, names(df))
  
  if (length(missing_cols) > 0) {
    stop(
      version_name, " is missing columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  df %>%
    transmute(
      Country     = as.character(Country),
      CountryName = as.character(CountryName),
      Year        = as.integer(Year),
      Code        = as.character(Code),
      Cluster     = as.character(Cluster),
      Component   = as.character(Component),
      Value       = as.numeric(Value),
      Version     = version_name
    )
}

# -----------------------------
# helper: safe stats
# -----------------------------
safe_cor <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  
  if (length(x) < 2) return(NA_real_)
  if (sd(x) == 0 || sd(y) == 0) return(NA_real_)
  
  cor(x, y)
}

safe_r2 <- function(x, y) {
  r <- safe_cor(x, y)
  if (is.na(r)) return(NA_real_)
  r^2
}

safe_slope <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  
  if (length(x) < 2) return(NA_real_)
  if (sd(x) == 0) return(NA_real_)
  
  unname(coef(lm(y ~ x))[2])
}

safe_intercept <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  
  if (length(x) < 2) return(NA_real_)
  
  unname(coef(lm(y ~ x))[1])
}

# -----------------------------
# read
# -----------------------------
old <- read_xlsx(old_file)
new <- read_xlsx(new_file)

old2 <- standardize_long(old, "DII 4") %>%
  filter(Year <= 2023)

new2 <- standardize_long(new, "DEI 5")

# -----------------------------
# check duplicate keys
# -----------------------------
dupes_old <- old2 %>%
  count(Country, Year, Code) %>%
  filter(n > 1)

dupes_new <- new2 %>%
  count(Country, Year, Code) %>%
  filter(n > 1)

if (nrow(dupes_old) > 0) warning("DII 4 has duplicate Country-Year-Code rows.")
if (nrow(dupes_new) > 0) warning("DEI 5 has duplicate Country-Year-Code rows.")

# -----------------------------
# 1) full comparison for Tableau
#    write as CSV because Excel sheet limit is too small
# -----------------------------
comparison <- bind_rows(old2, new2)

write_csv(comparison, out_compare_csv)

# -----------------------------
# 2) matched rows only for QA
# -----------------------------
matched <- old2 %>%
  rename(
    CountryName_old = CountryName,
    Cluster_old     = Cluster,
    Component_old   = Component,
    Value_DII4      = Value
  ) %>%
  inner_join(
    new2 %>%
      rename(
        CountryName_new = CountryName,
        Cluster_new     = Cluster,
        Component_new   = Component,
        Value_DEI5      = Value
      ),
    by = c("Country", "Year", "Code")
  ) %>%
  mutate(
    CountryName = coalesce(CountryName_new, CountryName_old),
    Cluster     = coalesce(Cluster_new, Cluster_old),
    Component   = coalesce(Component_new, Component_old),
    Diff        = Value_DEI5 - Value_DII4,
    AbsDiff     = abs(Diff)
  ) %>%
  select(
    Country, CountryName, Year, Code, Cluster, Component,
    Value_DII4, Value_DEI5, Diff, AbsDiff
  )

#write_csv(matched, out_matched_csv)

# -----------------------------
# 3) R-squared by indicator
# -----------------------------
r2_by_indicator <- matched %>%
  group_by(Code, Cluster, Component) %>%
  summarise(
    n               = sum(is.finite(Value_DII4) & is.finite(Value_DEI5)),
    correlation     = safe_cor(Value_DII4, Value_DEI5),
    r_squared       = safe_r2(Value_DII4, Value_DEI5),
    slope           = safe_slope(Value_DII4, Value_DEI5),
    intercept       = safe_intercept(Value_DII4, Value_DEI5),
    mean_diff       = mean(Diff, na.rm = TRUE),
    mean_abs_diff   = mean(AbsDiff, na.rm = TRUE),
    median_abs_diff = median(AbsDiff, na.rm = TRUE),
    max_abs_diff    = max(AbsDiff, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(r_squared, desc(n), Code)

# wide one-row matrix version
r2_matrix <- r2_by_indicator %>%
  select(Code, r_squared) %>%
  arrange(Code) %>%
  mutate(metric = "r_squared") %>%
  pivot_wider(names_from = Code, values_from = r_squared) %>%
  relocate(metric)

# -----------------------------
# 4) QA workbook
# -----------------------------
write_xlsx(
  list(
    R2_by_indicator   = r2_by_indicator,
    R2_matrix         = r2_matrix,
    Lowest_R2_50      = r2_by_indicator %>% slice_head(n = 50),
    Duplicate_keys_DII4 = dupes_old,
    Duplicate_keys_DEI5 = dupes_new
  ),
  out_r2_xlsx
)

cat("comparison rows:", nrow(comparison), "\n")
#cat("matched rows:", nrow(matched), "\n")
cat("comparison csv:", out_compare_csv, "\n")
#cat("matched csv:", out_matched_csv, "\n")
cat("R2 workbook:", out_r2_xlsx, "\n")