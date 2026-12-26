# =============================================================================
# variable_info.R
#
# One row per variable that enters the forecasts (target, main-model
# predictors and the predictors of robustness checks A and B):
#   label          -- name with unit, used in the data-section tables/figures
#   group          -- predictor group (also used for grouped SHAP values)
#   source         -- data source and series code (see data/raw/README.md);
#                     abbreviations are explained in the note of the
#                     variable overview table (02_descriptive_statistics.R)
#   transformation -- how the variable is built from the raw series, kept
#                     short so the table fits on one page (details in
#                     01_clean_data.R and forecast_setup.R)
#
# Sourced by 02_descriptive_statistics.R and forecast_setup.R, so that
# groups, sources and transformations are defined in one place only.
# Text is kept free of LaTeX special characters other than % (escaped when
# the tables are written).
# =============================================================================

variable_info <- tibble::tribble(
  ~variable, ~label, ~group, ~source, ~transformation,
  
  "hp_growth", "Real house price growth, q/q (%)", "Target",
  "OECD AHPI (RHP)",
  "q/q log growth",
  
  "hp_lag0", "Real house price growth, t (%)", "Momentum",
  "OECD AHPI (RHP)",
  "Target at t",
  
  "hp_lag1", "Real house price growth, t-1 (%)", "Momentum",
  "OECD AHPI (RHP)",
  "Target at t-1",
  
  "price_income_g4", "Price-to-income ratio, y/y (%)", "Valuation",
  "OECD AHPI (HPI); ONS (CRXS)",
  "Prices / income; y/y log growth",
  
  "real_rent_g4", "Real rents, y/y (%)", "Valuation",
  "OECD AHPI (RPI); OECD KEI (CPI)",
  "Rents / CPI; y/y log growth",
  
  "real_income_g4", "Real disposable income p.c., y/y (%)", "Income and labour market",
  "ONS (CRXX)",
  "y/y log growth",
  
  "real_gdp_pc_g4", "Real GDP p.c., y/y (%)", "Income and labour market",
  "OECD QNA (B1GQ); ONS (EBAQ)",
  "GDP minus population growth",
  
  "population_g4", "Population, y/y (%)", "Income and labour market",
  "ONS (EBAQ)",
  "y/y log growth",
  
  "unemployment", "Unemployment rate (%)", "Income and labour market",
  "ONS (MGSX)",
  "None (level)",
  
  "unemployment_d4", "Unemployment rate, y/y change (pp)", "Income and labour market",
  "ONS (MGSX)",
  "y/y change",
  
  "inflation", "CPI inflation, y/y (%)", "Interest rates and inflation",
  "OECD KEI (CPI)",
  "y/y log growth",
  
  "real_short_rate", "Real 3-month rate (%)", "Interest rates and inflation",
  "FRED (IR3TIB01GBM156N); OECD KEI (CPI)",
  "3-month rate minus inflation",
  
  "short_rate_d4", "3-month rate, y/y change (pp)", "Interest rates and inflation",
  "FRED (IR3TIB01GBM156N)",
  "y/y change",
  
  "long_rate_d4", "10-year yield, y/y change (pp)", "Interest rates and inflation",
  "OECD KEI (IRLT)",
  "y/y change",
  
  "term_spread", "Term spread (pp)", "Interest rates and inflation",
  "OECD KEI (IRLT); FRED (IR3TIB01GBM156N)",
  "10-year minus 3-month rate",
  
  "mortgage_lending_g4", "Secured lending, y/y (%)", "Credit",
  "BoE (LPQB3SE)",
  "y/y log growth",
  
  "mortgage_rate_d4", "Mortgage rate, y/y change (pp)", "Credit",
  "FRED (HVMRUKQ)",
  "y/y change",
  
  "mortgage_spread", "Mortgage spread (pp)", "Credit",
  "FRED (HVMRUKQ, IR3TIB01GBM156N)",
  "Mortgage minus 3-month rate",
  
  "corp_spread", "Corporate borrowing spread (pp)", "Credit",
  "FRED (CBSLUKQ)",
  "None (level)",
  
  "share_g4", "Share prices, y/y (%)", "Financial markets",
  "OECD KEI (SHARE)",
  "None (published y/y growth)",
  
  "usd_gbp_g4", "USD/GBP rate, y/y (%)", "Financial markets",
  "FRED (EXUSUK)",
  "y/y log growth",
  
  "starts_g4", "Housing starts, y/y (%)", "Housing supply",
  "ONS IHB",
  "y/y log growth",
  
  "completions_g4", "Housing completions, y/y (%)", "Housing supply",
  "ONS IHB",
  "y/y log growth",
  
  "starts_completions_ratio", "Starts-to-completions ratio", "Housing supply",
  "ONS IHB",
  "Ratio of 4-quarter sums"
)
