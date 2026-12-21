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
#   Mortgage lending (from 1987) and the series ending in 2016 (mortgage
#   rate, mortgage spread, corporate spread) are excluded from the main model
#   and used in robustness checks. Building permits (ending 2020) are not used:
#   their growth correlates 0.99 with housing starts growth.
#
# Robustness checks (specifications in forecast_setup.R)
#   A  with / without mortgage lending (data from 1987Q4, 65-quarter window)
#   B  with / without the series ending in 2016 (origins up to 2016Q4)
#   C  first forecast origin 2000Q4 (80-quarter window) and 2010Q4
#   Each specification is run with the same procedure as the main model.
#   Set run_specs below to run only some of them (all take ~20 minutes).
#
# Output
#   output/forecasts/forecasts.csv  -- one row per specification, horizon and origin
#   output/forecasts/tuning.csv     -- CV error of every grid point at each tuning
# =============================================================================

source("scripts/forecast_setup.R")

out_dir <- "output/forecasts"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Specifications to run (names as in forecast_setup.R)
run_specs <- names(specs)

# --- Forecast loop -----------------------------------------------------------------

forecasts <- list()
tuning    <- list()

for (sp in specs[run_specs]) {
  message("\n=== ", sp$label, " (", length(sp$predictors), " predictors, window ",
          sp$window, ") ===")

  for (h in horizons) {
    design  <- make_design(h, sp)
    origins <- forecast_origins(design, sp)
    message("h = ", h, ": ", length(origins), " forecasts, origins ",
            format(min(origins)), " to ", format(max(origins)))

    params <- NULL
    for (k in seq_along(origins)) {
      origin <- origins[k]
      train  <- training_window(design, origin, sp$window)
      test   <- design |> filter(date == origin)

      if ((k - 1) %% retune_every == 0) {
        tuned  <- tune_forest(train, h, seed + k, sp$predictors)
        params <- tuned$params
        tuning[[length(tuning) + 1]] <- tuned$cv |>
          mutate(spec = sp$name, h = h, origin = origin, .before = 1)
        message("  ", format(origin), " tuned: mtry = ", params$mtry,
                ", min_n = ", params$min_n)
      }

      rf_seed <- seed + 1000 * h + k
      rf_fit  <- fit_forest(train, params, rf_seed, sp$predictors)
      ar1_fit <- fit_ar1(train)

      forecasts[[length(forecasts) + 1]] <- tibble(
        spec        = sp$name,
        h           = h,
        origin      = origin,
        target_date = test$target_date,
        actual      = test$y,
        ar1         = forecast_with(ar1_fit, test),
        rf          = forecast_with(rf_fit,  test),
        train_start = min(train$date),
        train_end   = max(train$date),
        mtry        = params$mtry,
        min_n       = params$min_n,
        rf_seed     = rf_seed          # allows refitting the same forest (SHAP)
      )
    }
  }
}

forecasts <- list_rbind(forecasts)
tuning    <- list_rbind(tuning)

write_csv(forecasts, file.path(out_dir, "forecasts.csv"))
write_csv(tuning,    file.path(out_dir, "tuning.csv"))
