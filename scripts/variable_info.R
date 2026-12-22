# =============================================================================
# variable_info.R
#
# One row per variable that enters the forecasts (target, main-model
# predictors and the predictors of robustness checks A and B):
#   label          -- name with unit, used in the data-section tables/figures
#   group          -- predictor group (also used for grouped SHAP values)
#   source         -- data source and series code (see data/raw/README.md)
#   transformation -- how the variable is built from the raw series
#                     (see 01_clean_data.R and forecast_setup.R)
#
# Sourced by 02_descriptive_statistics.R and forecast_setup.R, so that
# groups, sources and transformations are defined in one place only.
# Text is kept free of LaTeX special characters other than % (escaped when
# the tables are written).
# =============================================================================

variable_info <- tibble::tribble(
  ~variable, ~label, ~group, ~source, ~transformation,

  "hp_growth", "Real house price growth, q/q (%)", "Target",
  "OECD house price indicators (RHP)",
  "Quarter-on-quarter log growth (%)",

  "hp_lag0", "Real house price growth, t (%)", "Momentum",
  "OECD house price indicators (RHP)",
  "Target at the forecast origin t",

  "hp_lag1", "Real house price growth, t-1 (%)", "Momentum",
  "OECD house price indicators (RHP)",
  "Target lagged by one quarter",

  "price_income_g4", "Price-to-income ratio, y/y (%)", "Valuation",
  "OECD house price indicators (HPI); ONS (CRXS)",
  "Nominal house prices / nominal disposable income per head; y/y log growth (%)",

  "real_rent_g4", "Real rents, y/y (%)", "Valuation",
  "OECD house price indicators (RPI); OECD KEI (CPI)",
  "Rent index / CPI; y/y log growth (%)",

  "real_income_g4", "Real disposable income p.c., y/y (%)", "Income and labour market",
  "ONS (CRXX)",
  "Y/y log growth (%)",

  "real_gdp_pc_g4", "Real GDP p.c., y/y (%)", "Income and labour market",
  "OECD quarterly national accounts (B1GQ); ONS (EBAQ)",
  "Real GDP growth (published y/y, converted to log growth) minus population growth (%)",

  "population_g4", "Population, y/y (%)", "Income and labour market",
  "ONS (EBAQ)",
  "Y/y log growth (%)",

  "unemployment", "Unemployment rate (%)", "Income and labour market",
  "ONS (MGSX)",
  "None (level)",

  "unemployment_d4", "Unemployment rate, y/y change (pp)", "Income and labour market",
  "ONS (MGSX)",
  "Y/y change (pp)",

  "inflation", "CPI inflation, y/y (%)", "Interest rates and inflation",
  "OECD KEI (CPI)",
  "Y/y log growth (%)",

  "real_short_rate", "Real 3-month rate (%)", "Interest rates and inflation",
  "FRED/OECD (IR3TIB01GBM156N); OECD KEI (CPI)",
  "Quarterly average of monthly 3-month rate minus CPI inflation (ex post)",

  "short_rate_d4", "3-month rate, y/y change (pp)", "Interest rates and inflation",
  "FRED/OECD (IR3TIB01GBM156N)",
  "Quarterly average of monthly values; y/y change (pp)",

  "long_rate_d4", "10-year yield, y/y change (pp)", "Interest rates and inflation",
  "OECD KEI (IRLT)",
  "Y/y change (pp)",

  "term_spread", "Term spread (pp)", "Interest rates and inflation",
  "OECD KEI (IRLT); FRED/OECD (IR3TIB01GBM156N)",
  "10-year yield minus 3-month rate (pp)",

  "mortgage_lending_g4", "Secured lending, y/y (%)", "Credit",
  "Bank of England (LPQB3SE)",
  "Amounts outstanding; y/y log growth (%)",

  "mortgage_rate_d4", "Mortgage rate, y/y change (pp)", "Credit",
  "FRED (HVMRUKQ)",
  "Y/y change (pp)",

  "mortgage_spread", "Mortgage spread (pp)", "Credit",
  "FRED (HVMRUKQ); FRED/OECD (IR3TIB01GBM156N)",
  "Variable mortgage rate minus 3-month rate (pp)",

  "corp_spread", "Corporate borrowing spread (pp)", "Credit",
  "FRED (CBSLUKQ)",
  "None (level)",

  "share_g4", "Share prices, y/y (%)", "Financial markets",
  "OECD KEI (SHARE)",
  "None (published as y/y growth, %)",

  "usd_gbp_g4", "USD/GBP rate, y/y (%)", "Financial markets",
  "FRED (EXUSUK)",
  "Quarterly average of monthly values; y/y log growth (%)",

  "starts_g4", "Housing starts, y/y (%)", "Housing supply",
  "ONS indicators of house building",
  "Y/y log growth (%); UK total imputed for 2020Q2-2022Q1 (Wales missing)",

  "completions_g4", "Housing completions, y/y (%)", "Housing supply",
  "ONS indicators of house building",
  "Y/y log growth (%); UK total imputed for 2020Q2-2022Q1 (Wales missing)",

  "starts_completions_ratio", "Starts-to-completions ratio", "Housing supply",
  "ONS indicators of house building",
  "Starts over the last four quarters / completions over the last four quarters"
)
