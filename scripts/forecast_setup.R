# =============================================================================
# forecast_setup.R
#
# Settings, specifications (main model and robustness checks), data
# preparation and model definitions shared by 03_forecast.R and 05_shap.R,
# so that both use exactly the same design. The design and the choice of
# predictors are documented in 03_forecast.R.
# =============================================================================

library(tidyverse)
library(tidymodels)

# --- Settings ----------------------------------------------------------------

horizons      <- c(1, 4, 8)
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

# Predictors of the main model
predictors <- c(
  "price_income_g4", "real_rent_g4",
  "real_income_g4", "real_gdp_pc_g4", "population_g4",
  "unemployment", "unemployment_d4",
  "inflation", "real_short_rate", "short_rate_d4", "long_rate_d4", "term_spread",
  "share_g4", "usd_gbp_g4",
  "starts_g4", "completions_g4", "starts_completions_ratio",
  "hp_lag0", "hp_lag1"                   # hp_growth(t), hp_growth(t-1)
)

# --- Specifications: main model and robustness checks --------------------------
# Each specification sets its predictors, the start of the data, the rolling
# window (quarters) and the range of forecast origins.
#   check      groups the specifications that are compared with each other
#   extra      predictors added to the main predictors
#   last_origin NA = last quarter with complete predictors and observed target
#
# A  Mortgage lending (available from 1987Q4): with and without it, both on a
#    65-quarter window (all data available at the first origin for h = 8).
# B  Series ending in 2016Q4 (mortgage-rate change, mortgage spread, corporate
#    borrowing spread): with and without them, origins up to 2016Q4.
# C  Start of the evaluation period: first origin 2010Q4 (100-quarter window)
#    and 2000Q4 (80-quarter window, the longest possible with data from 1979).
# Building permits are not used: their growth correlates 0.99 with housing
# starts growth in 1979-2005.

spec <- function(name, check, label, extra = character(),
                 sample_start = "1979-01-01", window = 100,
                 first_origin = "2005-10-01", last_origin = NA) {
  list(name = name, check = check, label = label,
       predictors = c(predictors, extra),
       sample_start = as.Date(sample_start), window = window,
       first_origin = as.Date(first_origin), last_origin = as.Date(last_origin))
}

series_2016 <- c("mortgage_rate_d4", "mortgage_spread", "corp_spread")

specs <- list(
  spec("main", "Main", "Main model"),
  spec("lending_without", "A", "Without mortgage lending",
       sample_start = "1987-10-01", window = 65),
  spec("lending_with", "A", "With mortgage lending", extra = "mortgage_lending_g4",
       sample_start = "1987-10-01", window = 65),
  spec("series2016_without", "B", "Without series ending 2016",
       last_origin = "2016-10-01"),
  spec("series2016_with", "B", "With series ending 2016", extra = series_2016,
       last_origin = "2016-10-01"),
  spec("start_2000", "C", "First origin 2000Q4", window = 80,
       first_origin = "2000-10-01"),
  spec("start_2010", "C", "First origin 2010Q4", first_origin = "2010-10-01")
)
names(specs) <- map_chr(specs, "name")

# Tuning grid: mtry as shares of the number of predictors
make_grid <- function(n_predictors) {
  expand_grid(
    mtry  = unique(pmax(1, round(n_predictors * c(0.1, 0.2, 1/3, 0.5, 0.75, 1)))),
    min_n = c(2, 5, 10, 20)
  )
}

# --- Data ----------------------------------------------------------------------

data <- read_csv("data/processed/uk_model_data.csv", show_col_types = FALSE) |>
  arrange(date) |>
  mutate(real_short_rate = short_rate - inflation,
         hp_lag0 = hp_growth,
         hp_lag1 = lag(hp_growth, 1))

# Design for horizon h: target y = hp_growth(t+h), predictors dated t;
# only quarters in which all predictors of the specification are available
make_design <- function(h, spec) {
  data |>
    mutate(y = lead(hp_growth, h),
           target_date = lead(date, h)) |>
    filter(date >= spec$sample_start) |>
    select(date, target_date, y, all_of(spec$predictors)) |>
    filter(if_all(all_of(spec$predictors), \(x) !is.na(x)))
}

# Forecast origins: from first_origin (to last_origin), predictors known and
# target observed
forecast_origins <- function(design, spec) {
  design |>
    filter(date >= spec$first_origin,
           is.na(spec$last_origin) | date <= spec$last_origin,
           !is.na(y)) |>
    pull(date)
}

# Only the target and the predictors enter the models
model_columns <- function(d, predictors) select(d, y, all_of(predictors))

# Rolling training window at a forecast origin: pairs whose target is
# observed by the origin (t + h <= origin), the last `window` of them
training_window <- function(design, origin, window) {
  train <- design |> filter(target_date <= origin) |> slice_tail(n = window)
  stopifnot(nrow(train) == window)
  train
}

# --- Models ----------------------------------------------------------------------

# Random forest workflow. The engine seed makes every fit reproducible
# (parsnip would otherwise draw a random seed for ranger). `template` holds
# the model columns (target and predictors) for the recipe.
rf_workflow <- function(seed, template) {
  spec <- rand_forest(mtry = tune(), min_n = tune(), trees = num_trees) |>
    set_mode("regression") |>
    set_engine("ranger", seed = seed, num.threads = 1)
  workflow() |>
    add_recipe(recipe(y ~ ., data = template)) |>
    add_model(spec)
}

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

# Tune mtry and min_n: returns the CV results and the best combination
tune_forest <- function(train, h, seed, predictors) {
  cols  <- model_columns(train, predictors)
  tuned <- tune_grid(rf_workflow(seed, cols),
                     resamples = inner_resamples(cols, h),
                     grid      = make_grid(length(predictors)),
                     metrics   = metric_set(rmse))
  list(cv     = collect_metrics(tuned) |> select(mtry, min_n, cv_rmse = mean),
       params = select_best(tuned, metric = "rmse") |> select(mtry, min_n))
}

# Fit the forest with given hyperparameters (a fitted workflow)
fit_forest <- function(train, params, seed, predictors) {
  cols <- model_columns(train, predictors)
  rf_workflow(seed, cols) |>
    finalize_workflow(params) |>
    fit(cols)
}

# AR(1) benchmark: OLS of y on hp_growth(t)
fit_ar1 <- function(train) {
  workflow() |>
    add_formula(y ~ hp_lag0) |>
    add_model(linear_reg() |> set_engine("lm")) |>
    fit(select(train, y, hp_lag0))
}

forecast_with <- function(fit, newdata) predict(fit, newdata)$.pred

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
# Labels for the predictors that only robustness checks use
predictor_info_extra <- tribble(
  ~variable,             ~label,                            ~group,
  "mortgage_lending_g4", "Secured lending, y/y",            "Credit",
  "mortgage_rate_d4",    "Mortgage rate, y/y change",       "Credit",
  "mortgage_spread",     "Mortgage spread",                 "Credit",
  "corp_spread",         "Corporate borrowing spread",      "Credit"
)
stopifnot(setequal(predictor_info$variable, predictors))
