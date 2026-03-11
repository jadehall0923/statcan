# =============================================================================
# ON CSD Adjusted Population Estimates, 2016–2024
#
# Purpose:  Interpolate/extrapolate Census subdivision (CSD) populations from
#           the 2016 and 2021 Censuses, then anchor each year to Statistics
#           Canada's Census Division (CD) population estimates.
#
# Inputs:
#   data/raw/census_2016_csd.csv   – 2016 Census profile, CSD level
#   data/raw/census_2021_csd.csv   – 2021 Census profile, CSD level
#   data/raw/cd_2016_2024.csv      – CD-level annual estimates 
#   data/raw/CD.csv                – CD name–UID lookup
#
# Output:
#   outputs/CSD_2016_2024_ON_reported_adjusted.csv
#
# Author:  Jade Hall
# Date:    2026-03-11
# =============================================================================

library(tidyverse)

# File paths

csd_2016_file <- "data/raw/census_2016_csd.csv"
csd_2021_file <- "data/raw/census_2021_csd.csv"
cd_file       <- "data/raw/cd_2016_2024.csv"
cd_lookup_file <- "data/raw/CD.csv"

# Age groups
# age_input: age groups available in the 2016 and 2021 census files
# age_levels: age groups available in the CD population estimate files

age_input <- c(
  "0 to 4 years",   "5 to 9 years",   "10 to 14 years",
  "15 to 19 years", "20 to 24 years",  "25 to 29 years",
  "30 to 34 years", "35 to 39 years",  "40 to 44 years",
  "45 to 49 years", "50 to 54 years",  "55 to 59 years",
  "60 to 64 years", "65 to 69 years",  "70 to 74 years",
  "75 to 79 years", "80 to 84 years",  "85 to 89 years",
  "90 to 94 years", "95 to 99 years",  "100 years and over"
)

age_levels <- c(
  "0 to 4 years",   "5 to 9 years",   "10 to 14 years",
  "15 to 19 years", "20 to 24 years",  "25 to 29 years",
  "30 to 34 years", "35 to 39 years",  "40 to 44 years",
  "45 to 49 years", "50 to 54 years",  "55 to 59 years",
  "60 to 64 years", "65 to 69 years",  "70 to 74 years",
  "75 to 79 years", "80 to 84 years",  "85 to 89 years",
  "90 years and older"
)

# Clean population strings

parse_pop <- function(x) parse_number(as.character(x))

# Read census files

clean_census <- function(df, year) {
  df %>%
    pivot_longer(cols = c(male, female), names_to = "sex", values_to = "population") %>%
    mutate(
      csd        = as.character(csd),
      cd         = substr(csd, 1, 4),
      sex        = recode(sex, male = "M", female = "F"),
      age_group  = str_squish(age_group),
      age_group  = case_when(
        age_group %in% c("90 to 94 years", "95 to 99 years", "100 years and over") ~ "90 years and older",
        TRUE ~ age_group
      ),
      population = parse_pop(population),
      year       = year
    ) %>%
    group_by(csd, cd, sex, year, age_group) %>%
    summarize(population = sum(population, na.rm = TRUE), .groups = "drop")
}

csd_2016_long <- read_csv(csd_2016_file, show_col_types = FALSE) %>%
  select(
    csd       = `GEO_CODE (POR)`,
    age_group = `DIM: Profile of Census Subdivisions (2247)`,
    male      = `Dim: Sex (3): Member ID: [2]: Male`,
    female    = `Dim: Sex (3): Member ID: [3]: Female`
  ) %>%
  filter(age_group %in% age_input) %>%
  clean_census(year = 2016L)

csd_2021_long <- read_csv(csd_2021_file, show_col_types = FALSE, na = c("", "NA")) %>%
  select(
    csd       = ALT_GEO_CODE,
    age_group = CHARACTERISTIC_NAME,
    male      = `C2_COUNT_MEN+`,
    female    = `C3_COUNT_WOMEN+`
  ) %>%
  filter(age_group %in% age_input) %>%
  clean_census(year = 2021L)

# Interpolate/extrapolate CSD populations

csd_all <- bind_rows(csd_2016_long, csd_2021_long)

csd_slopes <- csd_all %>%
  pivot_wider(names_from = year, values_from = population) %>%
  mutate(slope = (`2021` - `2016`) / 5)

csd_reported_all <- expand_grid(
  year = 2016:2024,
  csd_slopes %>% select(csd, cd, age_group, sex, `2016`, `2021`, slope)
) %>%
  mutate(
    # If the 2021 census population is blank/NA, do not interpolate or extrapolate
    reported_population = case_when(
      year == 2016                  ~ `2016`,
      is.na(`2021`) | `2021` == 0  ~ NA_real_,
      year == 2021                  ~ `2021`,
      TRUE                          ~ `2016` + slope * (year - 2016)
    ),
    age_group = factor(age_group, levels = age_levels, ordered = TRUE)
  ) %>%
  select(csd, cd, age_group, sex, year, reported_population)

# Read CD annual estimates
# The raw file has a multi-row header; we reconstruct column names by
# forward-filling the gender and age rows, then pivoting to long form

cd_raw <- read_csv(
  cd_file,
  skip      = 8,
  col_names = FALSE,
  col_types = cols(.default = col_character())
)

fill_header_row <- function(row) {
  tibble(val = unlist(row, use.names = FALSE)) %>%
    mutate(val = na_if(val, "")) %>%
    fill(val) %>%
    pull(val)
}

hdr_gender <- fill_header_row(cd_raw[1, ])
hdr_age    <- fill_header_row(cd_raw[2, ])
hdr_year   <- as.character(unlist(cd_raw[3, ], use.names = FALSE))

names(cd_raw) <- if_else(
  hdr_year == "Geography",
  "geography",
  paste(hdr_gender, hdr_age, hdr_year, sep = "__")
)

cd_est <- cd_raw[-c(1:4), ] %>%
  mutate(geography = str_squish(geography)) %>%
  filter(
    geography != "",
    geography != "Persons",
    !str_detect(geography, "^Footnotes|^How to cite|^[0-9]+$")
  ) %>%
  pivot_longer(
    cols      = -geography,
    names_to  = c("sex_raw", "age_group", "year"),
    names_sep = "__",
    values_to = "cd_population"
  ) %>%
  mutate(
    geography    = str_remove(geography, ", Ontario$"),
    sex          = recode(sex_raw, `Men+` = "M", `Women+` = "F"),
    age_group    = str_squish(age_group),
    year         = as.integer(year),
    cd_population = parse_pop(cd_population)
  ) %>%
  filter(
    !is.na(sex),
    age_group %in% age_levels,
    year %in% 2016:2024
  ) %>%
  
  # Join CD name → UID lookup
  left_join(
    read_csv(cd_lookup_file, show_col_types = FALSE) %>%
      transmute(cd = as.character(CDuid), geography = str_squish(CDname)),
    by = "geography"
  ) %>%
  filter(
    !is.na(cd),
    cd %in% unique(csd_reported_all$cd)
  ) %>%
  mutate(age_group = factor(age_group, levels = age_levels, ordered = TRUE)) %>%
  select(cd, year, age_group, sex, cd_population) %>%
  distinct()

# Anchor CSD estimates to CD totals

final_long <- csd_reported_all %>%
  left_join(cd_est, by = c("cd", "year", "age_group", "sex")) %>%
  group_by(cd, year, age_group, sex) %>%
  mutate(
    # Sum only CSDs with a valid reported population so the scale denominator
    # is not inflated by NA rows
    csd_sum_reported    = sum(reported_population, na.rm = TRUE),
    scale               = if_else(csd_sum_reported > 0, cd_population / csd_sum_reported, NA_real_),
    adjusted_population = if_else(!is.na(reported_population), round(reported_population * scale), NA_real_)
  ) %>%
  ungroup() %>%
  transmute(
    csd, cd,
    age_group = as.character(age_group),
    sex, year,
    reported_population,
    adjusted_population
  ) %>%
  arrange(csd, sex, factor(age_group, levels = age_levels, ordered = TRUE), year)

# Validation: adjusted CSD sums should equal CD totals

anchor_check <- final_long %>%
  group_by(cd, year, age_group, sex) %>%
  summarize(csd_sum_adj = sum(adjusted_population, na.rm = TRUE), .groups = "drop") %>%
  left_join(cd_est, by = c("cd", "year", "age_group", "sex")) %>%
  mutate(diff = csd_sum_adj - cd_population)

print(summary(anchor_check$diff))

# Write output

write_csv(final_long, "outputs/CSD_2016_2024_ON_reported_adjusted.csv")