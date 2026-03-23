library(readr)
library(dplyr)
library(stringr)
library(writexl)

PATH_DATA      <- "DEI 5.0 Data"
PATH_ORIGINAL  <- file.path(PATH_DATA, "Original")
PATH_FORMATTED <- file.path(PATH_DATA, "Formatted")

in_dir  <- file.path(PATH_ORIGINAL, "demand")
out_dir <- file.path(PATH_FORMATTED, "demand")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

get_year <- function(x) {
  d <- as.Date(as.character(x), tryFormats = c("%m/%d/%Y", "%d/%m/%Y", "%Y-%m-%d"))
  as.integer(format(d, "%Y"))
}

# ---- dgg_internet ----
df1 <- read_csv(file.path(in_dir, "demand_dgg_internet_oxford.csv"),
                show_col_types = FALSE, guess_max = 200000)
names(df1) <- str_squish(names(df1))

out1 <- df1 %>%
  filter(outcome == "internet_fm_ratio") %>%
  mutate(
    Year        = get_year(date),
    Country     = str_squish(as.character(gid_0)),
    CountryName = str_squish(as.character(country)),
    predicted   = as.numeric(predicted)
  ) %>%
  group_by(Country, CountryName, Year) %>%
  summarize(dgg_internet = mean(predicted, na.rm = TRUE), .groups = "drop") %>% #just one value for a year for now 
  select(Year, Country, CountryName, dgg_internet) %>%
  distinct() %>%
  arrange(Country, Year)

write_xlsx(out1, file.path(out_dir, "demand_dgg_internet.xlsx"))

# ---- dgg_mobile ----
df2 <- read_csv(file.path(in_dir, "demand_dgg_mobile_oxford.csv"),
                show_col_types = FALSE, guess_max = 200000)
names(df2) <- str_squish(names(df2))

out2 <- df2 %>%
  filter(outcome == "mobile_fm_ratio") %>%
  mutate(
    Year        = get_year(date),
    Country     = str_squish(as.character(gid_0)),
    CountryName = str_squish(as.character(country)),
    predicted   = as.numeric(predicted)
  ) %>%
  group_by(Country, CountryName, Year) %>%
  summarize(dgg_mobile = mean(predicted, na.rm = TRUE), .groups = "drop") %>%
  select(Year, Country, CountryName, dgg_mobile) %>%
  distinct() %>%
  arrange(Country, Year)

write_xlsx(out2, file.path(out_dir, "demand_dgg_mobile.xlsx"))

message("Done: wrote demand_dgg_internet.xlsx and demand_dgg_mobile.xlsx")