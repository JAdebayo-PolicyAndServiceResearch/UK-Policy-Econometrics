# ==============================================================================
# SCRIPT 03: GENERATE 300-DPI PUBLICATION FIGURE FOR PAPER 1
# Author: Joshua Adebayo | Project: UK-Policy-Econometrics
# ==============================================================================

library(tidyverse)

setwd("C:/Users/User/Downloads/JA - MPA -- PhD/UK-Policy-Econometrics")

# 1. Load your clean merged Paper 1 dataset
paper1_panel <- read_csv("data_clean/02_paper1_rent_health_panel.csv", show_col_types = FALSE)

# 2. Group councils into 20 equal rent-burden bins (Binscatter plot)
bin_data <- paper1_panel %>%
  filter(!is.na(rent_afford_ratio), !is.na(resp_admit_rate)) %>%
  mutate(rent_bin = ntile(rent_afford_ratio, 20)) %>%
  group_by(rent_bin) %>%
  summarise(
    mean_rent_ratio = mean(rent_afford_ratio, na.rm = TRUE),
    mean_resp_rate  = mean(resp_admit_rate, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Create publication-ready ggplot2 figure
p1 <- ggplot(bin_data, aes(x = mean_rent_ratio, y = mean_resp_rate)) +
  geom_point(size = 3, color = "#1B365D") +
  geom_smooth(method = "lm", se = TRUE, color = "#B22222", fill = "#F4CCCC", linewidth = 1) +
  labs(
    title = "Private Rent Affordability Burden and Respiratory Emergency Admissions",
    subtitle = "Binned scatter across English Local Authorities (2015–2024; TWFE slope = +1.392***, p < 0.001)",
    x = "Annual Private Rent as % of Gross Full-Time Earnings",
    y = "Respiratory Emergency Admissions (per 100,000)",
    caption = "Source: Author's calculations using ONS PIPR, ASHE & OHID Fingertips open data."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(color = "grey30", size = 10),
    panel.grid.minor = element_blank()
  )

# 4. Display in RStudio & save high-res 300 DPI PNG
print(p1)
ggsave("output/Figure1_Rent_Respiratory_Admissions.png", plot = p1, width = 8, height = 5, dpi = 300)
print("SUCCESS! Saved Figure 1 to output/Figure1_Rent_Respiratory_Admissions.png")
