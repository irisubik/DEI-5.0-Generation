library(readr)
library(dplyr)
library(stringr)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

format_itu_csv <- function(file, indicatorname,
                           keep_col = "Keep",
                           entity_iso_col = "entityIso",
                           entity_name_col = "entityName",
                           year_col = "dataYear",
                           value_col = "dataValue") {
  
  df <- read_csv(file, show_col_types = FALSE, guess_max = 100000)
  names(df) <- str_squish(names(df))
  
  required <- c(keep_col, entity_iso_col, entity_name_col, year_col, value_col)
  missing_req <- setdiff(required, names(df))
  if (length(missing_req) > 0) {
    stop("Missing columns in ", file, ": ", paste(missing_req, collapse = ", "))
  }
  
  keep_vec <- str_to_upper(str_squish(as.character(df[[keep_col]])))
  df <- df[keep_vec %in% c("Y", "YES", "TRUE", "1"), , drop = FALSE]
  
  Country     <- str_squish(as.character(df[[entity_iso_col]]))
  CountryName <- str_squish(as.character(df[[entity_name_col]]))
  Year        <- suppressWarnings(as.integer(df[[year_col]]))
  raw         <- str_squish(as.character(df[[value_col]]))
  
  value <- case_when(
    str_to_lower(raw) %in% c("yes", "y", "true")  ~ 1,
    str_to_lower(raw) %in% c("no",  "n", "false") ~ 0,
    TRUE ~ suppressWarnings(as.numeric(str_replace_all(raw, "[,%]", "")))
  )
  
  out <- tibble(
    Year = Year,
    Country = Country,
    CountryName = CountryName
  )
  out[[indicatorname]] <- value
  
  out %>%
    filter(!is.na(Country), Country != "", !is.na(Year)) %>%
    filter(!is.na(.data[[indicatorname]])) %>%   
    distinct() %>%
    arrange(Country, Year)
}

# ---- Batch runner ----
files <- list.files(PATH_ORIGINAL,
                    pattern = "_itu\\.csv$",
                    full.names = TRUE, recursive = TRUE)

files <- files[!grepl("[/\\\\]Source_DB[/\\\\]", files, ignore.case = TRUE)]

for (f in files) {
  rel <- sub(paste0("^", PATH_ORIGINAL, "[/\\\\]?"), "", f)
  driver <- str_split(rel, "[/\\\\]+", simplify = TRUE)[1]
  
  stem <- tools::file_path_sans_ext(basename(f))      # institutions_netneut_itu
  indicatorname <- sub("_itu$", "", stem)             # institutions_netneut
  indicatorname <- sub(paste0("^", tolower(driver), "_"), "", indicatorname)  # netneut
  
  out_dir <- file.path(PATH_FORMATTED, driver)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  out_file <- file.path(out_dir, paste0(tolower(driver), "_", indicatorname, ".xlsx"))
  
  write_xlsx(format_itu_csv(f, indicatorname), out_file)
  message("OK: ", rel, " -> ", file.path(driver, basename(out_file)))
}