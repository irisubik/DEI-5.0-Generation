# Windows only (needs Excel installed)
#install.packages("RDCOMClient", repos = "http://www.omegahat.net/R", type = "win.binary")
library(RDCOMClient)

convert_xls_to_xlsx <- function(path_xls, path_xlsx) {
  stopifnot(file.exists(path_xls))
  dir.create(dirname(path_xlsx), recursive = TRUE, showWarnings = FALSE)
  
  xlApp <- COMCreate("Excel.Application")
  xlApp[["Visible"]] <- FALSE
  xlApp[["DisplayAlerts"]] <- FALSE
  
  on.exit({ try(xlApp$Quit(), silent = TRUE) }, add = TRUE)
  
  wb <- xlApp$Workbooks()$Open(normalizePath(path_xls, winslash = "\\"))
  on.exit({ try(wb$Close(FALSE), silent = TRUE) }, add = TRUE)
  
  wb$SaveAs(normalizePath(path_xlsx, winslash = "\\"), 51)  # 51 = .xlsx
  invisible(path_xlsx)
}

convert_all_xls_in_original <- function(PATH_ORIGINAL) {
  # PATH_ORIGINAL should point to .../Original
  xls_files <- list.files(
    PATH_ORIGINAL,
    pattern = "\\.xls$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  # --- skip anything under Original/Source_DB/ ---
  xls_files <- xls_files[!grepl("[/\\\\]Source_DB[/\\\\]", xls_files, ignore.case = TRUE)]
  
  if (length(xls_files) == 0) {
    message("No .xls files found (after excluding Source_DB) under: ", PATH_ORIGINAL)
    return(invisible(NULL))
  }
  
  converted <- 0
  skipped <- 0
  
  for (f in xls_files) {
    xlsx <- sub("\\.xls$", ".xlsx", f, ignore.case = TRUE)
    
    if (file.exists(xlsx)) {
      skipped <- skipped + 1
      next
    }
    
    message("Converting: ", f)
    convert_xls_to_xlsx(f, xlsx)
    converted <- converted + 1
  }
  
  message("Done. Converted: ", converted, " | Skipped (already had .xlsx): ", skipped)
  invisible(list(converted = converted, skipped = skipped, total_xls = length(xls_files)))
}

# run
convert_all_xls_in_original(PATH_ORIGINAL)