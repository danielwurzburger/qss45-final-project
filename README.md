# QSS45 Final Project: MLB Free Agent Market, 2021-2025

Do MLB teams pay free agents in line with projected WAR? This repo holds the data
pipeline, the analysis and paper figures, and the exports behind the website.

## Layout

```
QSS45_Final_Project_R/
  code/         numbered R scripts, run 01 to 12
  data_raw/     FanGraphs ZiPS/Steamer projections, salary trackers, 1947-2025 actuals
  data_clean/   cleaned projection and salary files (from 01-04)
  output/       contract datasets, analysis figures, and paper figures (from 05-11)
    for_website/  CSVs the site reads (from 12)
website/        React + Vite site (deployed on Vercel)
paper/          compiled paper (PDF)
```

## Running

Run the scripts in order from `QSS45_Final_Project_R/`. All paths are relative to that
folder. The chain is linear: 01-04 clean the raw data, 05-06 build the contract datasets,
07-11 analyze them, 12 exports for the website.

Packages: tidyverse, scales, broom, patchwork, readxl, xgboost, shapviz, randomForest.

## Scripts

Each script lists its inputs, what it does, and its outputs.

### Clean the raw data (01-04)

**`01_merging_cleaning_projections_hitter.R`** combines the yearly hitter projection files.
- in: yearly ZiPS (2010-2026) and Steamer (2012-2026) hitter files in `data_raw/`
- out: `data_clean/zips-2010-2025-hitter.csv`, `data_clean/steamer-2012-2025-hitter.csv`

**`02_merging_cleaning_salaries_hitter.R`** merges and cleans the hitter salary trackers (dedup, league-minimum filter, crowdsource columns, per-year AAV).
- in: yearly hitter salary trackers (`.xlsx`) in `data_raw/`
- out: `data_clean/free_agent_salaries_clean_hitter_2021_2025.csv`

**`03_merging_cleaning_projections_pitcher.R`** combines the yearly pitcher projection files.
- in: yearly ZiPS and Steamer (2021-2025) pitcher files in `data_raw/`
- out: `data_clean/zips-2021-2025-pitcher.csv`, `data_clean/steamer-2021-2025-pitcher.csv`

**`04_merging_cleaning_salaries_pitcher.R`** merges and cleans the pitcher salary trackers (SP/RP role, dedup, league-minimum filter, crowdsource columns).
- in: yearly pitcher salary trackers (`.xlsx`) in `data_raw/`
- out: `data_clean/free_agent_salaries_clean_pitcher_2021_2025.csv`

### Build the contract datasets (05-06)

**`05_salary_proj_aging_hitter.R`** merges hitter salaries with ZiPS, tags offense vs defense, and applies the aging model for total projected WAR.
- in: `data_clean/free_agent_salaries_clean_hitter_2021_2025.csv`, `data_clean/zips-2010-2025-hitter.csv`
- out: `output/salary_proj_aging_zips.csv`

**`06_salary_proj_aging_pitcher.R`** merges pitcher salaries with Steamer, applies the aging model, and runs an SP/RP check.
- in: `data_clean/free_agent_salaries_clean_pitcher_2021_2025.csv`, `data_clean/steamer-2021-2025-pitcher.csv`
- out: `output/salary_proj_aging_pitcher.csv`

### Analysis (07-11)

**`07_hw2_initial_analysis.R`** first-pass analysis: EDA, OLS, and XGBoost with SHAP. The R-squared comparison and SHAP table print to the console.
- in: `output/salary_proj_aging_zips.csv`, `output/salary_proj_aging_pitcher.csv`
- out: `output/hw2_*.png` (6 figures)

**`08_off_def_analysis.R`** hitter exploration: crowdsource vs WAR-rate prediction and $/WAR by WAR bucket.
- in: `output/salary_proj_aging_zips.csv`
- out: none saved (figures shown in-session)

**`09_pitcher_analysis.R`** pitcher exploration: SP vs RP $/WAR and role splits.
- in: `output/salary_proj_aging_pitcher.csv`
- out: none saved (figures shown in-session)

**`10_retirement_model.R`** logistic exit-risk model for a hitter losing regular status, plus a projected-AVG vs salary check.
- in: `output/salary_proj_aging_zips.csv`, `data_raw/actual-1947-2025-hitter.csv`
- out: `output/hw_survival_exit_risk.png`, `output/hw_avg_vs_salary.png`

**`11_final_figures_and_tests.R`** the paper figures and statistical tests, one section per finding. The `_full` figures are the paper figure plus a separate fit line per group.
- in: `output/salary_proj_aging_zips.csv`, `output/salary_proj_aging_pitcher.csv`, `data_raw/actual-1947-2025-hitter.csv`, `data_raw/actual-1947-2025-pitcher.csv`
- out: 11 figures in `output/`: `offense_vs_defense.png` (+ `_full`), `obp_premium.png`, `rp_vs_sp.png`, `rp_vs_sp_capped.png` (+ `_full`), `going_rate_vs_crowd.png`, `projected_vs_actual_war.png`, `overpay_odds_forest.png`, `war_explains_salary.png`, `shap_overperformance.png`

### Website export (12)

**`12_website_exports.R`** recomputes each finding and writes the CSVs the site reads: per-chart data and precomputed `_stats` (p-values, R-squared values, coefficients, and rates).
- in: `output/salary_proj_aging_zips.csv`, `output/salary_proj_aging_pitcher.csv`, `data_raw/actual-1947-2025-hitter.csv`, `data_raw/actual-1947-2025-pitcher.csv`
- out: 15 CSVs in `output/for_website/`
