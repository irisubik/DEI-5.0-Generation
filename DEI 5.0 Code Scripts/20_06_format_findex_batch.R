# ============================================================
# Copy only FINDEX files from Original -> Formatted as XLSX
# and remove "_findex" from the output filename.
# ============================================================

library(readxl)
library(fs)
library(stringr)
library(dplyr)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

drivers <- c("Demand", "Supply", "Institutions")  # edit if needed

for (drv in drivers) {
  
  in_dir  <- file.path(PATH_ORIGINAL, drv)
  out_dir <- file.path(PATH_FORMATTED, drv)
  
  if (!dir_exists(in_dir)) {
    message("Skip (no folder): ", in_dir)
    next
  }
  
  fin_files <- dir_ls(in_dir, regexp = "_findex\\.xlsx$", type = "file")
  
  if (length(fin_files) == 0) {
    message("Skip (no findex files): ", in_dir)
    next
  }
  
  dir_create(out_dir, recurse = TRUE)
  
  for (f in fin_files) {
    df <- read_xlsx(f)
    
    names(df) <- names(df) %>% str_replace_all("\u00A0", " ") %>% str_squish()
    if ("Year" %in% names(df)) df <- df %>% mutate(Year = as.integer(Year))
    
    base_no_source <- str_replace(path_ext_remove(path_file(f)), "_findex$", "")
    out_xlsx <- file.path(out_dir, paste0(base_no_source, ".xlsx"))
    
    message("Copy FINDEX: ", path_file(f), " -> ", path_file(out_xlsx))
    write_xlsx(df, out_xlsx)
  }
}

message("✔ FINDEX copy-only complete (xlsx, no _findex in name).")