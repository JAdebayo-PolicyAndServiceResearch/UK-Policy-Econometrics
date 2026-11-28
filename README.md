# UK Policy Econometrics (2015–2024)

**Author:** Joshua Adebayo — Policy Researcher | Policy Analyst | Policy Data Analyst | Policy And Service Transformation Analyst (London, UK)

## Overview
Reproducible R econometrics pipeline examining cross-sectoral policy spillovers across English local authorities (2015–2024), integrating open-access ONS, OHID Fingertips, MHCLG, and DWP Stat-Xplore datasets.

## Preliminary Empirical Findings — Study 1 (Housing Affordability & Acute Health)
* **Sample:** Longitudinal panel across English local authorities (`N = 2,236` authority-years, 2015–2024) estimated via Two-Way Fixed Effects (TWFE) with council-clustered standard errors.
* **Key Result:** A **1 percentage point increase** in the lagged private rent-to-earnings affordability ratio (`l(rent_afford_ratio, 1)`) is associated with **+1.392 additional emergency hospital admissions for respiratory disease per 100,000 population (`SE = 0.375, p < 0.001`)** in the following year—providing empirical evidence of the cold/damp housing ("Heat or Eat") spillover mechanism onto acute NHS demand.

## Repository Structure
* `scripts/01_merge_lad_ohid.R` — Cleans and harmonises ONS Local Authority lookup codes with OHID Fingertips health indicators.
* `scripts/02_add_rent_and_regression.R` — Integrates ONS Price Index of Private Rents (PIPR) and ASHE earnings to estimate lagged TWFE models.
* `output/Paper1_Initial_Results.html` — Exported baseline regression table.

## Open-Data & Governance Statement
All datasets used in this repository are 100% publicly available under the Open Government Licence v3.0. All analyses are conducted independently on personal equipment; views expressed are solely those of the author.
