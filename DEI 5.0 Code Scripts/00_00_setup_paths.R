# 00_setup.R
# DEI 5.0 generation setup
# Do NOT use setwd()

# Load core libraries
library(dplyr)
library(readxl)
library(stringr)

# Project paths (relative to R project root)
PATH_DATA <- "DEI 5.0 Data"
PATH_ORIGINAL <- file.path(PATH_DATA, "Original")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")

message("DEI 5.0 setup loaded")
