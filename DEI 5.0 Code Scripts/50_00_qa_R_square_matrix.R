library(dplyr)
library(tidyr)
library(purrr)
library(writexl)
library(tibble)

# 1) reshape to year-level wide data
wide_by_year <- Ex_Database_RTMI_LONG_Indicators %>%
  select(Country, Year, Code, value) %>%
  group_by(Country, Year, Code) %>%
  summarise(value = first(value), .groups = "drop") %>%   # safety in case duplicates exist
  pivot_wider(names_from = Code, values_from = value)

# 2) get sorted year list
year_list <- sort(unique(wide_by_year$Year))

# 3) build R2 matrix workbook + suspect pair table
r2_sheets <- list()
suspect_pairs <- list()

for (yy in year_list) {
  
  df_year <- wide_by_year %>% filter(Year == yy)
  mat <- df_year %>% select(-Country, -Year)
  
  # keep only indicators with at least 2 non-NA values and non-zero sd
  keep <- sapply(mat, function(x) sum(!is.na(x)) >= 2 && sd(x, na.rm = TRUE) > 0)
  mat2 <- mat[, keep, drop = FALSE]
  
  # skip empty/single-column years
  if (ncol(mat2) >= 2) {
    r2_mat <- cor(mat2, use = "pairwise.complete.obs")^2
    
    # save matrix sheet, sheet name = year
    r2_sheets[[as.character(yy)]] <- as.data.frame(r2_mat) %>%
      rownames_to_column("Code")
    
    # tidy upper triangle only, so no duplicate pairs
    pair_df <- as.data.frame(as.table(r2_mat), stringsAsFactors = FALSE) %>%
      rename(Code1 = Var1, Code2 = Var2, R2 = Freq) %>%
      filter(Code1 < Code2) %>%              # keeps only one of each pair
      arrange(desc(R2)) %>%
      mutate(Year = yy, .before = 1)
    
    suspect_pairs[[as.character(yy)]] <- pair_df
  }
}

# 4) write R2 matrix workbook, each sheet named by year
write_xlsx(
  r2_sheets,
  paste0("QA/R2_Matrix_By_Year_", Sys.Date(), ".xlsx")
)

# 5) combine all suspect pairs and sort strongest first
suspect_pairs_all <- bind_rows(suspect_pairs) %>%
  arrange(desc(R2), Year, Code1, Code2)

write_xlsx(
  list(
    All_Suspect_Pairs = suspect_pairs_all,
    Top_200 = suspect_pairs_all %>% slice_head(n = 200)
  ),
  paste0("QA/R2_Suspect_Pairs_", Sys.Date(), ".xlsx")
)