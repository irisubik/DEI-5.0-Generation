suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(tidyr)
  library(tibble)
})

# ----------------------------
# Settings
# ----------------------------
year_min <- 2008
year_max <- 2026
years_tbl <- tibble(year = year_min:year_max)

pch_url_active <- "https://www.pch.net/api/ixp/directory/Active?format=csv"

# ----------------------------
# 1) Pull PCH Active directory
# ----------------------------
ixp_raw <- read_csv(
  pch_url_active,
  show_col_types = FALSE,
  progress = FALSE,
  locale = locale(encoding = "UTF-8"),
  na = c("", "NA", "N/A", "null", "NULL", "-", "0000-00-00")
)

# Optional: freeze a snapshot for reproducibility
# write_csv(ixp_raw, paste0("IXPs_PCH_Active_", Sys.Date(), ".csv"))

# ----------------------------
# 2) Robustly parse established YEAR from PCH `date`
# ----------------------------
parse_pch_est_year <- function(x) {
  x_num <- suppressWarnings(as.numeric(x))
  x_chr <- sprintf("%08.0f", x_num)  # handles scientific notation safely
  x_chr[x_chr %in% c("00000000")] <- NA_character_
  
  yr <- suppressWarnings(as.integer(substr(x_chr, 1, 4)))
  yr[!is.na(yr) & (yr < 1980 | yr > year(Sys.Date()) + 1)] <- NA_integer_
  yr
}

ixp_clean <- ixp_raw %>%
  transmute(
    pch_id = id,
    country = str_squish(ctry),
    city = cit,
    region = reg,
    ixp_name = name,
    status = str_squish(stat),      # should be "Active"
    established_raw = date,
    established_year = parse_pch_est_year(date),
    updated_date = updt
  )

# ----------------------------
# 3) QA / Coverage (country level)
# ----------------------------
coverage_by_country <- ixp_clean %>%
  group_by(country) %>%
  summarise(
    ixp_active_today = n(),
    known_year = sum(!is.na(established_year)),
    missing_year = sum(is.na(established_year)),
    pct_missing_year = round(100 * missing_year / ixp_active_today, 1),
    .groups = "drop"
  )


# ----------------------------
# 4) Backcast series, with years clamped into [year_min, year_max]
#     So cumulative at year_max == known_year for each country
# ----------------------------
ixp_births_active_known <- ixp_clean %>%
  filter(!is.na(established_year)) %>%
  mutate(year = pmin(pmax(established_year, year_min), year_max)) %>%
  count(country, year, name = "ixp_new_active_known")

countries <- coverage_by_country %>% select(country) %>% arrange(country)

ixp_country_year <- crossing(countries, years_tbl) %>%
  left_join(ixp_births_active_known, by = c("country", "year")) %>%
  mutate(ixp_new_active_known = replace_na(ixp_new_active_known, 0L)) %>%
  group_by(country) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(ixp_active_now_backcast_cum_known = cumsum(ixp_new_active_known)) %>%
  ungroup() %>%
  left_join(coverage_by_country, by = "country") %>%
  mutate(
    share_of_active_today_covered = if_else(
      ixp_active_today > 0,
      ixp_active_now_backcast_cum_known / ixp_active_today,
      NA_real_
    )
  )

# ----------------------------
# 5) Validation-ready view (just filter year == 2026)
# ----------------------------
ixp_2026 <- ixp_country_year %>% filter(year == 2026)

# Example: US check
ixp_2026 %>% filter(country == "United States")

# ----------------------------
# 6) Exports
# ----------------------------
write_csv(ixp_country_year, "pch_ixp_active_country_year_2008_2026_backcast_known.csv")
# write_csv(coverage_by_country, "pch_ixp_active_today_coverage_by_country.csv")