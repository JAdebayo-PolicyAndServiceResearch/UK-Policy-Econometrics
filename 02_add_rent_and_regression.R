# ==============================================================================
# FINAL SCRIPT 02: CLEAN ONS PIPR RENT + ASHE EARNINGS & RUN PAPER 1 REGRESSION
# Author: Joshua Adebayo | Project: UK-Policy-Econometrics
# ==============================================================================

library(tidyverse)
library(readxl)
library(fixest)
library(modelsummary)

setwd("C:/Users/User/Downloads/JA - MPA -- PhD/UK-Policy-Econometrics")

# 1. Load clean health panel from Script 01
panel <- read_csv("data_clean/01_england_health_panel.csv", show_col_types = FALSE)
lad_lookup <- panel %>% distinct(lad_code, lad_name)

# 2. Clean Nomis ASHE Weekly Gross Earnings (2015-2024)
earn_raw <- read_excel("data_raw/ons_earnings.xlsx", sheet = 1, skip = 7)

earn_clean <- earn_raw %>%
  rename(lad_name = 1) %>%
  mutate(lad_name = str_trim(as.character(lad_name))) %>%
  inner_join(lad_lookup, by = "lad_name") %>%
  select(lad_code, starts_with("20")) %>%
  pivot_longer(cols = -lad_code, names_to = "year", values_to = "weekly_pay") %>%
  mutate(
    year = as.numeric(year),
    weekly_pay = suppressWarnings(as.numeric(weekly_pay))
  ) %>%
  filter(!is.na(weekly_pay))

print(paste("Clean earnings rows:", nrow(earn_clean)))

# 3. Automatically find & clean the Local Authority Rental Price sheet in ons_rent_pipr.xlsx
sheets <- excel_sheets("data_raw/ons_rent_pipr.xlsx")
price_sheet <- sheets[str_detect(tolower(sheets), "price|table 1|index")]
if (is.na(price_sheet)) price_sheet <- sheets[length(sheets)]

print(paste("Reading rent data from sheet:", price_sheet))

rent_raw <- read_excel("data_raw/ons_rent_pipr.xlsx", sheet = price_sheet, skip = 2) %>%
  rename_with(tolower)

rent_clean <- rent_raw %>%
  select(lad_code = `area code`, period = `time period`, monthly_rent = `rental price`) %>%
  filter(str_detect(lad_code, "^E0[6-9]")) %>%
  
  mutate(
    year = suppressWarnings(as.numeric(str_extract(as.character(period), "20[0-9]{2}"))),
    monthly_rent = suppressWarnings(as.numeric(monthly_rent))
  ) %>%
  filter(!is.na(year), year >= 2015, year <= 2024, !is.na(monthly_rent)) %>%
  group_by(lad_code, year) %>%
  summarise(monthly_rent = mean(monthly_rent, na.rm = TRUE), .groups = "drop")

print(paste("Clean annual rent rows:", nrow(rent_clean)))

# 4. Merge Health + Rent + Earnings & compute Rent-to-Earnings Ratio (%)
paper1_panel <- panel %>%
  inner_join(rent_clean, by = c("lad_code", "year")) %>%
  inner_join(earn_clean, by = c("lad_code", "year")) %>%
  mutate(
    annual_rent = monthly_rent * 12,
    annual_pay = weekly_pay * 52,
    rent_afford_ratio = (annual_rent / annual_pay) * 100,
    log_wage = log(weekly_pay)
  ) %>%
  arrange(lad_code, year)

write_csv(paper1_panel, "data_clean/02_paper1_rent_health_panel.csv")
print(paste("Merged Paper 1 Panel rows:", nrow(paper1_panel)))

# 5. Run Two-Way Fixed Effects (TWFE) Panel Regressions
models <- list(
  "Mental Health Crisis (t)" = feols(
    mh_crisis_rate ~ l(rent_afford_ratio, 1) + log_wage | lad_code + year,
    data = paper1_panel,
    panel.id = ~lad_code + year,
    cluster = ~lad_code
  ),
  "Respiratory Emerg. (t)" = feols(
    resp_admit_rate ~ l(rent_afford_ratio, 1) + log_wage | lad_code + year,
    data = paper1_panel,
    panel.id = ~lad_code + year,
    cluster = ~lad_code
  )
)

print("SUCCESS! PAPER 1 REGRESSION RESULTS:")
print(etable(models, tex = FALSE))

dir.create("output", showWarnings = FALSE)
modelsummary(models, stars = TRUE, output = "output/Paper1_Initial_Results.html")

