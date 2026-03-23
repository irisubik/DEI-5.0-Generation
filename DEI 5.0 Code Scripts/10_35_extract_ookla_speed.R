# ============================================================
# Ookla Speedtest (country_annual_2019_2025.csv)
# - avgbw = Akamai(2008–2015 from archive) + NEW Ookla (latest)
# - avgmx = NEW Ookla only
#
# Paths:
PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")
PATH_SOURCE_DB <- file.path(PATH_ORIGINAL, "Source_DB")
# ============================================================

library(readxl)
library(readr)
library(dplyr)
library(stringr)
library(writexl)
library(fs)

driver <- "Supply"
source <- "ookla"

dir_create(file.path(PATH_ORIGINAL,  driver), recurse = TRUE)
dir_create(file.path(PATH_FORMATTED, driver), recurse = TRUE)

# ---- inputs (from Source_DB under Original) ----
ookla_csv <- file.path(PATH_SOURCE_DB, "Ookla Speedtest", "country_annual_2019_2025.csv")
akamai_archive_avgbw <- file.path(PATH_SOURCE_DB, "Ookla Speedtest", "archive", "supply_avgbw_DII4.xlsx")

stopifnot(file_exists(ookla_csv))
stopifnot(file_exists(akamai_archive_avgbw))

# ---- read NEW Ookla once ----
ookla_raw <- read_csv(ookla_csv, show_col_types = FALSE)
names(ookla_raw) <- names(ookla_raw) %>% str_replace_all("\u00A0", " ") %>% str_squish()

need <- c("service", "ADM0_A3", "year", "avg_d_kbps", "peak_d_kbps")
miss <- setdiff(need, names(ookla_raw))
if (length(miss) > 0) stop("Missing columns in Ookla CSV: ", paste(miss, collapse = ", "))

ookla_fixed <- ookla_raw %>%
  filter(service == "fixed") %>%
  transmute(
    Country = as.character(ADM0_A3),
    Year    = as.integer(year),
    avgbw   = suppressWarnings(as.numeric(avg_d_kbps)),
    avgmx   = suppressWarnings(as.numeric(peak_d_kbps))
  ) %>%
  filter(!is.na(Country), Country != "") %>%
  arrange(Country, Year)

# ============================================================
# 1) AVGBW = Akamai(2008–2015) + NEW Ookla
# ============================================================
akamai_2008_2015 <- read_xlsx(akamai_archive_avgbw) %>%
  rename_with(~ str_squish(str_replace_all(.x, "\u00A0", " "))) %>%
  transmute(
    Country = as.character(Country),
    Year    = as.integer(Year),
    avgbw   = suppressWarnings(as.numeric(avgbw))
  ) %>%
  filter(Year >= 2008, Year <= 2015)

ookla_avgbw_new <- ookla_fixed %>% select(Country, Year, avgbw)

avgbw_combined <- bind_rows(
  akamai_2008_2015 %>% mutate(prio = 1),
  ookla_avgbw_new  %>% mutate(prio = 2)
) %>%
  arrange(Country, Year, prio) %>%
  group_by(Country, Year) %>%
  slice_tail(n = 1) %>%   # if overlap, keep prio=2 (Ookla)
  ungroup() %>%
  select(Country, Year, avgbw) %>%
  mutate(avgbw = round(avgbw, 4)) %>%
  arrange(Country, Year)

# Original WITH source suffix
write_xlsx(avgbw_combined, file.path(PATH_ORIGINAL, driver, paste0("supply_avgbw_", source, ".xlsx")))
# Formatted as Excel (no source suffix)
write_xlsx(avgbw_combined, file.path(PATH_FORMATTED, driver, "supply_avgbw.xlsx"))

# ============================================================
# 2) AVGMX = NEW Ookla only (no combine)
# ============================================================
avgmx_new <- ookla_fixed %>%
  select(Country, Year, avgmx) %>%
  mutate(avgmx = round(avgmx, 4)) %>%
  arrange(Country, Year)

# Original WITH source suffix
write_xlsx(avgmx_new, file.path(PATH_ORIGINAL, driver, paste0("supply_avgmx_", source, ".xlsx")))
# Formatted as Excel (no source suffix)
write_xlsx(avgmx_new, file.path(PATH_FORMATTED, driver, "supply_avgmx.xlsx"))

message("✔ Done: avgbw (Akamai 2008–2015 + NEW Ookla) and avgmx (NEW Ookla).")