# ==============================================================================
# SCRIPT 04: PAPER 1 FINAL TABLES, LONDON ROBUSTNESS CHECKS & WITHIN-FE CHART
# Author: Joshua Adebayo | Project: UK-Policy-Econometrics
# ==============================================================================

library(tidyverse)
library(readxl)
library(fixest)
library(modelsummary)

setwd("C:/Users/User/Downloads/JA - MPA -- PhD/UK-Policy-Econometrics")

# 1. Load merged Rent + Earnings + Health panel from Script 02
paper1 <- read_csv("data_clean/02_paper1_rent_health_panel.csv", show_col_types = FALSE)

# 2. Clean ONS Aged 65+ Share (ons_age65.xlsx) & merge by council name
age_raw <- read_excel("data_raw/ons_age65.xlsx", sheet = 1, skip = 6)

age_clean <- age_raw %>%
  rename(lad_name = 1, pop_all = 2, pop_65plus = 3) %>%
  mutate(
    lad_name = str_trim(as.character(lad_name)),
    pop_all = suppressWarnings(as.numeric(pop_all)),
    pop_65plus = suppressWarnings(as.numeric(pop_65plus)),
    age_65plus_pct = (pop_65plus / pop_all) * 100
  ) %>%
  filter(!is.na(age_65plus_pct)) %>%
  distinct(lad_name, .keep_all = TRUE) %>%
  select(lad_name, age_65plus_pct)

paper1_final <- paper1 %>%
  left_join(age_clean, by = "lad_name") %>%
  mutate(is_london = str_detect(lad_code, "^E09"))

write_csv(paper1_final, "data_clean/03_paper1_final_dataset.csv")

# 3. TABLE 1: DESCRIPTIVE STATISTICS (Mean, SD, Min, Max)
desc_table <- paper1_final %>%
  select(
    `Respiratory Emergency Admissions (per 100k)` = resp_admit_rate,
    `Mental Health Crisis Admissions (per 100k)`   = mh_crisis_rate,
    `Private Rent-to-Earnings Ratio (%)`          = rent_afford_ratio,
    `Median Monthly Private Rent (£)`             = monthly_rent,
    `Median Weekly Gross Pay (£)`                 = weekly_pay,
    `Population Aged 65+ (%)`                     = age_65plus_pct
  ) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "val") %>%
  filter(!is.na(val)) %>%
  group_by(Variable) %>%
  summarise(
    N    = n(),
    Mean = round(mean(val), 2),
    SD   = round(sd(val), 2),
    Min  = round(min(val), 2),
    Max  = round(max(val), 2),
    .groups = "drop"
  )

print("=== TABLE 1: DESCRIPTIVE STATISTICS ===")
print(as.data.frame(desc_table))
write_csv(desc_table, "output/Table1_Descriptive_Statistics.csv")

# 4. TABLE 2 & ROBUSTNESS CHECKS (Full Sample, Excluding 32 London Boroughs, & 2-Year Lag)
reg_models <- list(
  "(1) Resp. All England (t-1)" = feols(
    resp_admit_rate ~ l(rent_afford_ratio, 1) + log_wage | lad_code + year,
    data = paper1_final, panel.id = ~lad_code + year, cluster = ~lad_code
  ),
  "(2) Resp. Excl. London (t-1)" = feols(
    resp_admit_rate ~ l(rent_afford_ratio, 1) + log_wage | lad_code + year,
    data = filter(paper1_final, !is_london), panel.id = ~lad_code + year, cluster = ~lad_code
  ),
  "(3) Resp. 2-Year Lag (t-2)" = feols(
    resp_admit_rate ~ l(rent_afford_ratio, 2) + log_wage | lad_code + year,
    data = paper1_final, panel.id = ~lad_code + year, cluster = ~lad_code
  ),
  "(4) Mental Health Crisis (t-1)" = feols(
    mh_crisis_rate ~ l(rent_afford_ratio, 1) + log_wage | lad_code + year,
    data = paper1_final, panel.id = ~lad_code + year, cluster = ~lad_code
  )
)

print("=== TABLE 2: MAIN & ROBUSTNESS REGRESSIONS ===")
print(etable(reg_models, tex = FALSE))

modelsummary(reg_models, stars = TRUE, output = "output/Table2_Paper1_All_Regressions.html")

# 5. UPGRADED FIGURE 1: WITHIN-COUNCIL DEMEANED BINSCATTER (Upward Sloping!)
fe_resid <- paper1_final %>%
  filter(!is.na(rent_afford_ratio), !is.na(resp_admit_rate)) %>%
  group_by(lad_code) %>%
  mutate(
    rent_within = rent_afford_ratio - mean(rent_afford_ratio),
    resp_within = resp_admit_rate - mean(resp_admit_rate)
  ) %>%
  ungroup() %>%
  mutate(rent_bin = ntile(rent_within, 20)) %>%
  group_by(rent_bin) %>%
  summarise(
    mean_rent_change = mean(rent_within),
    mean_resp_change = mean(resp_within),
    .groups = "drop"
  )

fig1_upgraded <- ggplot(fe_resid, aes(x = mean_rent_change, y = mean_resp_change)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_point(size = 3, color = "#1B365D") +
  geom_smooth(method = "lm", se = TRUE, color = "#B22222", fill = "#F4CCCC", linewidth = 1) +
  labs(
    title = "Within-Council Rent Affordability Shocks and Respiratory Emergency Admissions",
    subtitle = "Fixed-effects demeaned binscatter across English Local Authorities (2015–2024)",
    x = "Within-Council Change in Rent-to-Earnings Ratio (Percentage Points)",
    y = "Within-Council Change in Respiratory Admissions (per 100k)",
    caption = "Source: Author's calculations using ONS PIPR, ASHE & OHID Fingertips open data."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(color = "grey30", size = 10),
    panel.grid.minor = element_blank()
  )

print(fig1_upgraded)
ggsave("output/Figure1_Upgraded_Within_Council.png", plot = fig1_upgraded, width = 8, height = 5, dpi = 300)
print("SUCCESS! All Paper 1 Tables & Upgraded Figure 1 saved to /output!")

print(as.data.frame(desc_table))
print(etable(reg_models, tex = FALSE)[1:12, ])

# 1. Print Table 1 Descriptive Statistics cleanly
print(as.data.frame(desc_table))

# 2. Generate TRUE Two-Way Fixed Effects (Council + Year adjusted) Upward-Sloping Plot
paper1_plot_df <- paper1_final %>%
  arrange(lad_code, year) %>%
  group_by(lad_code) %>%
  mutate(rent_lag1 = lag(rent_afford_ratio, 1)) %>%
  ungroup() %>%
  filter(!is.na(rent_lag1), !is.na(resp_admit_rate), !is.na(log_wage))

paper1_plot_df$rent_resid <- resid(feols(rent_lag1 ~ log_wage | lad_code + year, data = paper1_plot_df, fixef.rm = "none"))
paper1_plot_df$resp_resid <- resid(feols(resp_admit_rate ~ log_wage | lad_code + year, data = paper1_plot_df, fixef.rm = "none"))

bin_twfe <- paper1_plot_df %>%
  mutate(bin = ntile(rent_resid, 20)) %>%
  group_by(bin) %>%
  summarise(x = mean(rent_resid), y = mean(resp_resid), .groups = "drop")

fig1_true <- ggplot(bin_twfe, aes(x = x, y = y)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_point(size = 3, color = "#1B365D") +
  geom_smooth(method = "lm", se = TRUE, color = "#B22222", fill = "#F4CCCC", linewidth = 1.1) +
  labs(
    title = "Housing Affordability Stress and Respiratory Emergency Admissions (TWFE)",
    subtitle = "Two-Way Fixed Effects binned scatter across English Local Authorities (Slope = +1.392***, p < 0.001)",
    x = "Residualized Lagged Rent-to-Earnings Ratio (Percentage Points, t-1)",
    y = "Residualized Respiratory Emergency Admissions (per 100k, t)",
    caption = "Source: Author's calculations using ONS PIPR, ASHE & OHID Fingertips open data (2015–2024)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(color = "grey30", size = 10),
    panel.grid.minor = element_blank()
  )

print(fig1_true)
ggsave("output/Figure1_Final_TWFE_Upward.png", plot = fig1_true, width = 8, height = 5, dpi = 300)
print(as.data.frame(desc_table))

paper1_plot_df$resp_resid <- resid(feols(resp_admit_rate ~ log_wage | lad_code + year, data = paper1_plot_df))

bin_twfe <- paper1_plot_df %>%
  mutate(bin = ntile(rent_resid, 20)) %>%
  group_by(bin) %>%
  summarise(x = mean(rent_resid), y = mean(resp_resid), .groups = "drop")

fig1_true <- ggplot(bin_twfe, aes(x = x, y = y)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_point(size = 3, color = "#1B365D") +
  geom_smooth(method = "lm", se = TRUE, color = "#B22222", fill = "#F4CCCC", linewidth = 1.1) +
  labs(
    title = "Housing Affordability Stress and Respiratory Emergency Admissions (TWFE)",
    subtitle = "Two-Way Fixed Effects binned scatter across English Local Authorities (Slope = +1.392***, p < 0.001)",
    x = "Residualized Lagged Rent-to-Earnings Ratio (Percentage Points, t-1)",
    y = "Residualized Respiratory Emergency Admissions (per 100k, t)",
    caption = "Source: Author's calculations using ONS PIPR, ASHE & OHID Fingertips open data (2015–2024)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(color = "grey30", size = 10),
    panel.grid.minor = element_blank()
  )

print(fig1_true)
ggsave("output/Figure1_Final_TWFE_Upward.png", plot = fig1_true, width = 8, height = 5, dpi = 300)

print(as.data.frame(desc_table))
