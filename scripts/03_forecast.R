# =============================================================================
# 03_forecast.R
#
# Pseudo out-of-sample forecasts of real house price growth (q/q, %) with a
# random forest and an AR(1) benchmark.
#
# Design
#   * Direct forecasts: hp_growth(t+h) is regressed on predictors known at t,
#     one model per horizon h = 1, 4, 8 quarters.
#   * Predictors at t: the macro-financial variables below plus two lags of
#     house price growth, hp_growth(t) and hp_growth(t-1).
#   * Rolling estimation window of 100 quarters (25 years). Data start in
#     1979Q1 (first quarter with housing starts growth). The first forecast
#     origin is 2005Q4, so the first training window is 1979Q1-2005Q4 for
#     h = 8 (target dates up to 2005Q4) and correspondingly later for h < 8.
#   * Forecast origins: 2005Q4 to the last quarter with complete predictors
#     and an observed target.
#   * Random forest (tidymodels: parsnip rand_forest with the ranger engine):
#     500 trees. mtry and min_n are tuned with tune_grid() on rolling-origin
#     resamples inside the training window (built with rsample); tuning is
#     repeated every 8 origins (two years). In between, the forest is
#     re-estimated every quarter with the latest tuned values.
#   * AR(1): hp_growth(t+h) = a + b * hp_growth(t) + e, estimated by OLS
#     (parsnip linear_reg) on the same rolling window.
#   * Training and test sets are built with explicit row indices
#     (rsample::make_splits / manual_rset). The standard rolling_origin()
#     cannot leave the gap of h quarters that direct forecasts need: a
#     training pair (X_t, y_t+h) may only be used once y_t+h is observed.
#
# Predictor choice regarding correlation (|r| > 0.8 in the first training
# sample 1979-2005): predictors that are (almost) exact linear combinations
# of others are removed or re-expressed:
#   * long_rate is dropped:     long_rate = short_rate + term_spread
#   * price_rent_g4 is dropped: ~ price_income_g4 + real_income_g4 - real_rent_g4
#                               (R^2 = 0.99 in 1979-2005)
#   * short_rate is replaced by the real short rate (short_rate - inflation),
#     which removes its correlation with inflation (0.85)
#   No remaining pair of predictors has |r| > 0.8 in 1979-2005.
#   Mortgage lending (from 1987) and the series ending in 2016/2020 (mortgage
#   rate, mortgage spread, corporate spread, building permits) are excluded.
#
# Output
#   output/forecasts/forecasts.csv  -- one row per horizon and origin
#   output/forecasts/tuning.csv     -- CV error of every grid point at each tuning
# =============================================================================

library(tidyverse)
library(tidymodels)
tidymodels_prefer()

out_dir <- "output/forecasts"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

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

# --- Forecast loop -----------------------------------------------------------------

forecasts <- list()
tuning    <- list()

for (h in horizons) {
  design  <- make_design(h)
  # Origins: predictors known and target observed
  origins <- design |> filter(date >= first_origin, !is.na(y)) |> pull(date)
  message("h = ", h, ": ", length(origins), " forecasts, origins ",
          format(min(origins)), " to ", format(max(origins)))

  params <- NULL
  for (k in seq_along(origins)) {
    origin <- origins[k]

    # Training pairs: targets observed by the origin (t + h <= origin),
    # last `window` of them
    train <- design |> filter(target_date <= origin) |> slice_tail(n = window)
    stopifnot(nrow(train) == window)
    test  <- design |> filter(date == origin)

    if ((k - 1) %% retune_every == 0) {
      tuned <- tune_grid(rf_workflow(seed + k),
                         resamples = inner_resamples(model_columns(train), h),
                         grid      = grid,
                         metrics   = metric_set(rmse))
      tuning[[length(tuning) + 1]] <- collect_metrics(tuned) |>
        transmute(h = h, origin = origin, mtry, min_n, cv_rmse = mean)
      params <- select_best(tuned, metric = "rmse")
      message("  ", format(origin), " tuned: mtry = ", params$mtry,
              ", min_n = ", params$min_n)
    }

    rf_seed <- seed + 1000 * h + k
    rf_fit  <- rf_workflow(rf_seed) |>
      finalize_workflow(params) |>
      fit(model_columns(train))
    ar1_fit <- fit(ar1_workflow, model_columns(train))

    forecasts[[length(forecasts) + 1]] <- tibble(
      h           = h,
      origin      = origin,
      target_date = test$target_date,
      actual      = test$y,
      ar1         = predict(ar1_fit, test)$.pred,
      rf          = predict(rf_fit,  test)$.pred,
      train_start = min(train$date),
      train_end   = max(train$date),
      mtry        = params$mtry,
      min_n       = params$min_n,
      rf_seed     = rf_seed          # allows refitting the same forest (SHAP)
    )
  }
}

forecasts <- list_rbind(forecasts)
tuning    <- list_rbind(tuning)

write_csv(forecasts, file.path(out_dir, "forecasts.csv"))
write_csv(tuning,    file.path(out_dir, "tuning.csv"))
