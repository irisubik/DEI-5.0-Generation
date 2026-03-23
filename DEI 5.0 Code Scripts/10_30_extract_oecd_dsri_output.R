library(readr)
library(dplyr)
library(purrr)
library(janitor)

# Project paths (relative to R project root)
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")


input_dir  <- file.path(PATH_SOURCE_DB, "OECD_dsri")   
output_dir <- file.path(PATH_ORIGINAL, "Institutions")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Read all CSVs in the folder (works if it's just one file too)
files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)
stopifnot(length(files) > 0)

read_one <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    clean_names()
}

raw <- map_dfr(sort(files), read_one)

# Quick sanity: what measures exist?
raw %>% count(measure, sort = TRUE)

#  standard filters
raw_std <- raw %>%
  mutate(
    Year = as.integer(time_period),
    obs_value = as.numeric(obs_value)
  )

# 1) Main dataset: keep only the overall STRI
institutions_dsri_oecd <- raw_std %>%
  filter(measure == "STRI") %>%
  transmute(
    Country = ref_area,
    Year,
    dsri = obs_value
  ) %>%
  arrange(Year, Country)

institutions_dsri_oecd <- institutions_dsri_oecd %>%
  mutate(dsri = round(dsri, 4))

write_csv(institutions_dsri_oecd, file.path(output_dir, "institutions_dsri_oecd.csv"))

# QA checks
institutions_dsri_oecd %>% count(Year)
institutions_dsri_oecd %>% count(Year, Country) %>% filter(n > 1)