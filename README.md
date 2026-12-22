# Forecasting real residential property prices in the UK with random forests

Replication files for a seminar paper on forecasting quarterly real house price growth in the United Kingdom.

## How to reproduce the results

1. Open `forecasting_property_prices.Rproj` in RStudio.
2. Install the package versions used in the paper (only needed once):
   ```r
   renv::restore()
   ```
3. Run all scripts:
   ```r
   source("run_all.R")
   ```

## Structure

| Folder / file | Content |
|---|---|
| `data/raw/` | Raw data as downloaded; sources are listed in `data/raw/README.md` |
| `data/processed/` | Cleaned quarterly dataset (created by `scripts/01_clean_data.R`) |
| `scripts/01_clean_data.R` | Reads the raw data, converts to quarterly frequency, builds target and predictors |
| `scripts/02_descriptive_statistics.R` | Time-series figures, descriptive statistics table and variable overview table (source, transformation, group) |
| `scripts/03_forecast.R` | Rolling-window direct forecasts (h = 1, 4, 8) with a random forest and an AR(1) benchmark, for the main model and the robustness checks |
| `scripts/04_evaluate.R` | Relative RMSE and Diebold-Mariano tests (main model and robustness checks), forecast plot |
| `scripts/05_shap.R` | SHAP values of the random forest forecasts and importance plots (per predictor and per group) |
| `scripts/forecast_setup.R` | Settings, specifications (main model, robustness checks), data preparation and models shared by scripts 03-05 |
| `scripts/variable_info.R` | Label, group, source and transformation of every variable (used by scripts 02-05) |
| `scripts/theme_paper.R` | Common figure style |
| `output/forecasts/` | All forecasts and the hyperparameter tuning results |
| `output/shap/` | SHAP values of every forecast |
| `output/figures/` | Figures (`.pdf` for LaTeX, `.png` for quick viewing) |
| `output/tables/` | Tables (`.tex` for LaTeX, `.html` to view in a browser, `.csv`) |
| `run_all.R` | Runs all scripts in order |
