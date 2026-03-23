library(stringr)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

copy_gsma_to_formatted <- function(PATH_ORIGINAL, PATH_FORMATTED, overwrite = FALSE) {
  
  files <- list.files(PATH_ORIGINAL,
                      pattern = "_gsma\\.(csv|xlsx|xls)$",
                      full.names = TRUE,
                      recursive = TRUE,
                      ignore.case = TRUE)
  
  # skip Source_DB (handles / and \ )
  files <- files[!grepl("[/\\\\]Source_DB[/\\\\]", files, ignore.case = TRUE)]
  
  if (length(files) == 0) {
    message("No GSMA files found under: ", PATH_ORIGINAL)
    return(invisible(NULL))
  }
  
  for (f in files) {
    rel   <- sub(paste0("^", PATH_ORIGINAL, "[/\\\\]?"), "", f)
    parts <- str_split(rel, "[/\\\\]+", simplify = TRUE)
    driver <- parts[1]
    
    base <- tools::file_path_sans_ext(basename(f))  # e.g., supply_download_gsma
    ext  <- tools::file_ext(basename(f))            # e.g., xlsx
    
    # --- remove trailing _gsma from base name ---
    base2 <- str_replace(base, regex("_gsma$", ignore_case = TRUE), "")  # supply_download
    
    # --- ensure output dir ---
    out_dir <- file.path(PATH_FORMATTED, driver)
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    
    # --- ensure driver prefix in output filename ---
    if (str_detect(tolower(base2), paste0("^", tolower(driver), "_"))) {
      out_name <- paste0(base2, ".", ext)  # already driver-prefixed
    } else {
      out_name <- paste0(tolower(driver), "_", base2, ".", ext)
    }
    
    out_path <- file.path(out_dir, out_name)
    
    # --- avoid overwriting unless overwrite=TRUE ---
    if (file.exists(out_path) && !overwrite) {
      i <- 2
      out_path2 <- file.path(out_dir, paste0(tools::file_path_sans_ext(out_name), "_v", i, ".", ext))
      while (file.exists(out_path2)) {
        i <- i + 1
        out_path2 <- file.path(out_dir, paste0(tools::file_path_sans_ext(out_name), "_v", i, ".", ext))
      }
      out_path <- out_path2
    }
    
    ok <- file.copy(f, out_path, overwrite = overwrite)
    if (!ok) warning("Failed to copy: ", f, " -> ", out_path)
    
    message("GSMA copied: ", rel, " -> ", file.path(driver, basename(out_path)))
  }
  
  invisible(NULL)
}

# RUN
copy_gsma_to_formatted(PATH_ORIGINAL, PATH_FORMATTED, overwrite = FALSE)