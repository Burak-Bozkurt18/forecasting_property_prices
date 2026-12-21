# =============================================================================
# run_all.R
#
# Reproduces all results of the paper from the raw data in data/raw/.
# Open forecasting_property_prices.Rproj in RStudio (so that the working
# directory is the project folder), then run:
#
#   renv::restore()       # once: installs the package versions in renv.lock
#   source("run_all.R")
#
# Output: data/processed/ (datasets), output/forecasts/, output/shap/, output/figures/,
#         output/tables/
# =============================================================================

scripts <- c(
  "scripts/01_clean_data.R",
  "scripts/02_descriptive_statistics.R",
  "scripts/03_forecast.R",              # takes about 20 minutes
  "scripts/04_evaluate.R",
  "scripts/05_shap.R"                   # takes a few minutes
)

for (s in scripts) {
  message("\n=== Running ", s, " ===")
  # local = new.env(): each script starts from a clean workspace
  source(s, local = new.env())
}

message("\nDone. Figures: output/figures/, tables: output/tables/ ",
        "(the .html tables open in any web browser).")
