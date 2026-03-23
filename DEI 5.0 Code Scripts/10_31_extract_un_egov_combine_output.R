library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(janitor)


# Project paths (relative to R project root)
PATH_DATA <- "DEI 5.0 Data"
PATH_ORIGINAL <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")

input_dir  <- file.path(PATH_SOURCE_DB, "UN")
output_dir <- file.path(PATH_ORIGINAL, "Institutions")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

files <- list.files(input_dir, pattern = "^EGOV_DATA_\\d{4}\\.csv$", full.names = TRUE)
stopifnot(length(files) > 0)

input_dir
list.files(input_dir, pattern="^EGOV_DATA_\\d{4}\\.csv$")

read_one <- function(path) {
  read_csv(path, show_col_types = FALSE) %>% clean_names()
}

combined <- map_dfr(sort(files), read_one) %>%
  rename(
    egov_rank = any_of("e_government_rank"),
    egdi      = any_of("e_government_index"),
    epi       = any_of("e_participation_index"),
    osi       = any_of("online_service_index"),
    hci       = any_of("human_capital_index"),
    tii       = any_of("telecommunication_infrastructure_index")
  ) %>%
  arrange(survey_year, country_name)

# QA checks
combined %>% count(survey_year)
combined %>% count(survey_year, country_name) %>% filter(n > 1)  # duplicates

write_csv(combined, file.path(input_dir, "UN_combined.csv"))

#egovi
write_csv(combined, file.path(output_dir, "institutions_egovi_un.csv"))