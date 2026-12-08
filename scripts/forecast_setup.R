# =============================================================================
# forecast_setup.R
#
# Settings, data preparation and model definitions shared by
# 03_forecast.R and 05_shap.R, so that both use exactly the same design.
# The design and the choice of predictors are documented in 03_forecast.R.
# =============================================================================

library(tidyverse)
library(tidymodels)
tidymodels_prefer()

# --- Settings ----------------------------------------------------------------

horizons      <- c(1, 4, 8)
sample_start  <- as.Date("1979-01-01")
first_origin  <- as.Date("2005-10-01")   # 2005Q4
window        <- 100                     # rolling window, in quarters
num_trees     <- 500
retune_every  <- 8                       # origins (= quarters) between tunings
seed          <- 20261208

# Rolling-origin cross-validation inside each training window:
# the last cv_blocks * cv_block_size observations are split into consecutive
# validation blocks; each block is predicted by a forest trained on the
# cv_window observations before it whose targets are already observed.
cv_blocks     <- 5
cv_block_size <- 4
cv_window     <- 60

predictors <- c(
  "price_income_g4", "real_rent_g4",
  "real_income_g4", "real_gdp_pc_g4", "population_g4",
  "unemployment", "unemployment_d4",
  "inflation", "real_short_rate", "short_rate_d4", "long_rate_d4", "term_spread",
  "share_g4", "usd_gbp_g4",
  "starts_g4", "completions_g4", "starts_completions_ratio",
  "hp_lag0", "hp_lag1"                   # hp_growth(t), hp_growth(t-1)
)
p <- length(predictors)

grid <- expand_grid(
  mtry  = unique(pmax(1, round(p * c(0.1, 0.2, 1/3, 0.5, 0.75, 1)))),
  min_n = c(2, 5, 10, 20)
)

# --- Data ----------------------------------------------------------------------

data <- read_csv("data/processed/uk_model_data.csv", show_col_types = FALSE) |>
  arrange(date) |>
  mutate(real_short_rate = short_rate - inflation,
         hp_lag0 = hp_growth,
         hp_lag1 = lag(hp_growth, 1))

# Design for horizon h: target y = hp_growth(t+h), predictors dated t
make_design <- function(h) {
  data |>
    mutate(y = lead(hp_growth, h),
           target_date = lead(date, h)) |>
    filter(date >= sample_start) |>
    select(date, target_date, y, all_of(predictors)) |>
    filter(if_all(all_of(predictors), \(x) !is.na(x)))
}

# Only the target and the predictors enter the models
model_columns <- function(d) select(d, y, all_of(predictors))

# Template with the model columns (identical for all horizons) for the recipe
recipe_template <- model_columns(make_design(1))

# Rolling training window at a forecast origin: pairs whose target is
# observed by the origin (t + h <= origin), the last `window` of them
training_window <- function(design, origin) {
  train <- design |> filter(target_date <= origin) |> slice_tail(n = window)
  stopifnot(nrow(train) == window)
  train
}

# --- Models ----------------------------------------------------------------------

# Random forest workflow. The engine seed makes every fit reproducible
# (parsnip would otherwise draw a random seed for ranger).
rf_workflow <- function(seed) {
  spec <- rand_forest(mtry = tune(), min_n = tune(), trees = num_trees) |>
    set_mode("regression") |>
    set_engine("ranger", seed = seed, num.threads = 1)
  workflow() |>
    add_recipe(recipe(y ~ ., data = recipe_template)) |>
    add_model(spec)
}

# AR(1) benchmark: OLS of y on hp_growth(t)
ar1_workflow <- workflow() |>
  add_formula(y ~ hp_lag0) |>
  add_model(linear_reg() |> set_engine("lm"))

# Rolling-origin resamples inside a training window (rows sorted by date).
# The last cv_blocks * cv_block_size rows form consecutive validation blocks.
# A validation row s may only be predicted by a model whose training targets
# are observed by then: training rows i with i <= s - h (last cv_window rows).
inner_resamples <- function(train, h) {
  n <- nrow(train)
  starts <- n - cv_blocks * cv_block_size + 1 + cv_block_size * (0:(cv_blocks - 1))
  splits <- map(starts, function(s) {
    make_splits(list(analysis   = as.integer(max(1, s - h - cv_window + 1):(s - h)),
                     assessment = as.integer(s:(s + cv_block_size - 1))),
                data = train)
  })
  manual_rset(splits, ids = paste0("Block", seq_along(splits)))
}

# --- Predictor labels and groups (for interpretation, e.g. grouped SHAP) --------
# Correlated predictors share a group, so their joint contribution can be
# reported even where the split between them is not well determined.

predictor_info <- tribble(
  ~variable,                  ~label,                                ~group,
  "hp_lag0",                  "House price growth, t",               "Momentum",
  "hp_lag1",                  "House price growth, t-1",             "Momentum",
  "price_income_g4",          "Price-to-income ratio, y/y",          "Valuation",
  "real_rent_g4",             "Real rents, y/y",                     "Valuation",
  "real_income_g4",           "Real disposable income p.c., y/y",    "Income and labour market",
  "real_gdp_pc_g4",           "Real GDP p.c., y/y",                  "Income and labour market",
  "population_g4",            "Population, y/y",                     "Income and labour market",
  "unemployment",             "Unemployment rate",                   "Income and labour market",
  "unemployment_d4",          "Unemployment rate, y/y change",       "Income and labour market",
  "inflation",                "CPI inflation, y/y",                  "Interest rates and inflation",
  "real_short_rate",          "Real 3-month rate",                   "Interest rates and inflation",
  "short_rate_d4",            "3-month rate, y/y change",            "Interest rates and inflation",
  "long_rate_d4",             "10-year yield, y/y change",           "Interest rates and inflation",
  "term_spread",              "Term spread",                         "Interest rates and inflation",
  "share_g4",                 "Share prices, y/y",                   "Financial markets",
  "usd_gbp_g4",               "USD/GBP rate, y/y",                   "Financial markets",
  "starts_g4",                "Housing starts, y/y",                 "Housing supply",
  "completions_g4",           "Housing completions, y/y",            "Housing supply",
  "starts_completions_ratio", "Starts-to-completions ratio",         "Housing supply"
)
stopifnot(setequal(predictor_info$variable, predictors))
