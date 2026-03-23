# ============================================
# 00_run_construct_pipeline.R
# Master runner for DEI 5.0 construct + QA
# ============================================

# ---- optional: start clean ----
# rm(list = ls())
gc()

# ---- set the script folder ----
# Option 1: if you are already in the script folder, use "."
SCRIPT_DIR <- "DEI 5.0 Code Scripts"

# Option 2: put your full path here
# SCRIPT_DIR <- "C:/Users/xniu02/Box/Digital Planet - Main/1 - Digital Intelligence Index/DII 5.0/2026 Updating/DEI 5.0 Generation/DEI 5.0 Code Scripts"

# ---- helper to run one script ----
run_script <- function(script_name) {
  script_path <- file.path(SCRIPT_DIR, script_name)
  
  if (!file.exists(script_path)) {
    stop("File not found: ", script_path)
  }
  
  message("\n==============================")
  message("Running: ", script_name)
  message("==============================\n")
  
  source(script_path, echo = TRUE)
  
  message("\nFinished: ", script_name, "\n")
}

# ---- run in order ----
scripts_to_run <- c(
  "40_10_construct_complete_database_long.R",
  "40_11_construct_RTMI_Round_1.R",
  "40_12_construct_RTMI_Round_2.R",
  "40_13_construct_RTMI_Round_3.R",
  "40_14_construct_RTMI_Round_4.R",
  "40_15_construct_RTMI_Filter.R",
  "40_16_construct_CONFIDENCE_SCORES.R",
  "40_17_construct_Aggregation.R",
  
  # must run here, because it uses 40_17 objects in memory
  "50_02_qa_indicator_contribution.R",
  
  "40_18_construct_BookletBuilder.R",
  "40_19_construct_Aggregation_Driver.R",
  "40_20_construct_BookletBuilder_Driver.R",
  "40_21_construct_Merge_Index_Driver.R",
  
  "50_01_qa_comparison_DII4_rank_change.R",
  
  # must run here
  "40_22_construct_ssu_component_file.R",
  
  #"40_23_construct_dashboard_checklist.R",
  
  # other QA scripts after main outputs exist
  "50_00_qa_R_square_matrix.R",
  
  "50_03_qa_comparison_DII4_indicator_R_square.R"
)

for (s in scripts_to_run) {
  run_script(s)
}

message("\nALL DONE.\n")