# =============================================================================
# 04_evaluate.R
#
# Evaluates the forecasts from 03_forecast.R:
#   * RMSE of the AR(1) and the random forest, relative RMSE (RF / AR(1);
#     values below 1 mean the random forest is more accurate)
#   * Diebold-Mariano test with the Harvey-Leybourne-Newbold small-sample
#     correction (main test; with a rolling window it is valid for nested
#     models, see Giacomini & White 2006)
#   * Clark-West test for nested models (robustness)
#   Both tests are one-sided: H1 = the random forest is more accurate.
#   Long-run variances use Newey-West with h - 1 lags.
#
# Robustness checks (see forecast_setup.R): the same measures for every
# specification, and for checks A and B a direct comparison of the forest
# with and without the additional predictors (Clark-West, since the forest
# without them is nested in the forest with them).
#
# Output
#   output/tables/forecast_accuracy.*     -- main model
#   output/tables/robustness_accuracy.*   -- all specifications vs. AR(1)
#   output/tables/robustness_predictors.* -- checks A and B: RF with vs. without
#   output/figures/forecasts.pdf / .png   -- main model
# =============================================================================

library(tidyverse)
library(modelsummary)
source("scripts/forecast_setup.R")   # specifications and their labels
source("scripts/theme_paper.R")

forecasts <- read_csv("output/forecasts/forecasts.csv", show_col_types = FALSE)

# --- Tests ---------------------------------------------------------------------

# Newey-West long-run variance of x with Bartlett weights
nw_variance <- function(x, lags) {
  x <- x - mean(x)
  n <- length(x)
  v <- sum(x^2) / n
  for (l in seq_len(lags)) {
    v <- v + 2 * (1 - l / (lags + 1)) * sum(x[(l + 1):n] * x[1:(n - l)]) / n
  }
  v
}

# Diebold-Mariano with HLN correction; loss differential d > 0 favours the RF
dm_test <- function(e_bench, e_model, h) {
  d    <- e_bench^2 - e_model^2
  n    <- length(d)
  stat <- mean(d) / sqrt(nw_variance(d, h - 1) / n)
  stat <- stat * sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  c(stat = stat, p = pt(stat, df = n - 1, lower.tail = FALSE))
}

# Clark-West: adjusts for the noise the larger model adds under the null
cw_test <- function(e_bench, e_model, f_bench, f_model, h) {
  f    <- e_bench^2 - (e_model^2 - (f_bench - f_model)^2)
  n    <- length(f)
  stat <- mean(f) / sqrt(nw_variance(f, h - 1) / n)
  c(stat = stat, p = pnorm(stat, lower.tail = FALSE))
}

# --- Accuracy of every specification against the AR(1) ------------------------

spec_info <- tibble(spec  = map_chr(specs, "name"),
                    check = map_chr(specs, "check"),
                    label = map_chr(specs, "label"))

accuracy <- forecasts |>
  group_by(spec, h) |>
  group_modify(function(d, key) {
    h  <- key$h
    e_ar <- d$actual - d$ar1
    e_rf <- d$actual - d$rf
    dm <- dm_test(e_ar, e_rf, h)
    cw <- cw_test(e_ar, e_rf, d$ar1, d$rf, h)
    tibble(
      first_target  = min(d$target_date),
      last_target   = max(d$target_date),
      n             = nrow(d),
      rmse_ar1      = sqrt(mean(e_ar^2)),
      rmse_rf       = sqrt(mean(e_rf^2)),
      relative_rmse = rmse_rf / rmse_ar1,
      dm_stat       = dm[["stat"]],
      dm_p          = dm[["p"]],
      cw_stat       = cw[["stat"]],
      cw_p          = cw[["p"]]
    )
  }) |>
  ungroup() |>
  left_join(spec_info, by = "spec") |>
  mutate(spec = factor(spec, levels = spec_info$spec)) |>
  arrange(spec, h) |>
  relocate(check, label, .after = spec)

write_csv(accuracy, file.path("output/tables", "robustness_accuracy.csv"))
write_csv(filter(accuracy, spec == "main") |> select(-spec, -check, -label),
          file.path("output/tables", "forecast_accuracy.csv"))
print(accuracy, n = Inf, width = Inf)

write_table <- function(d, file) {
  for (ext in c("tex", "html")) {
    datasummary_df(d, fmt = 3, output = file.path("output/tables", paste0(file, ".", ext)))
  }
}

# Main model
accuracy |>
  filter(spec == "main") |>
  transmute(`Horizon (quarters)` = as.character(h),
            `N`                  = as.character(n),
            `RMSE AR(1)`         = rmse_ar1,
            `RMSE RF`            = rmse_rf,
            `Relative RMSE`      = relative_rmse,
            `DM statistic`       = dm_stat,
            `DM p-value`         = dm_p,
            `CW statistic`       = cw_stat,
            `CW p-value`         = cw_p) |>
  write_table("forecast_accuracy")

# All specifications
accuracy |>
  transmute(`Check`              = check,
            `Specification`      = label,
            `h`                  = as.character(h),
            `N`                  = as.character(n),
            `Evaluation period`  = paste(format(first_target, "%Y"), "-",
                                         format(last_target, "%Y")),
            `RMSE AR(1)`         = rmse_ar1,
            `RMSE RF`            = rmse_rf,
            `Relative RMSE`      = relative_rmse,
            `DM p-value`         = dm_p,
            `CW p-value`         = cw_p) |>
  write_table("robustness_accuracy")

# --- Checks A and B: forest with vs. without the additional predictors ---------

compare_pairs <- tribble(
  ~check, ~without,             ~with,
  "A",    "lending_without",    "lending_with",
  "B",    "series2016_without", "series2016_with"
)

predictor_comparison <- compare_pairs |>
  filter(without %in% forecasts$spec, with %in% forecasts$spec) |>
  pmap(function(check, without, with) {
    inner_join(filter(forecasts, spec == without) |> select(h, origin, actual, rf_without = rf),
               filter(forecasts, spec == with)    |> select(h, origin, rf_with = rf),
               by = c("h", "origin")) |>
      group_by(h) |>
      group_modify(function(d, key) {
        e_without <- d$actual - d$rf_without
        e_with    <- d$actual - d$rf_with
        dm <- dm_test(e_without, e_with, key$h)
        cw <- cw_test(e_without, e_with, d$rf_without, d$rf_with, key$h)
        tibble(n             = nrow(d),
               rmse_without  = sqrt(mean(e_without^2)),
               rmse_with     = sqrt(mean(e_with^2)),
               relative_rmse = rmse_with / rmse_without,
               dm_p          = dm[["p"]],
               cw_p          = cw[["p"]])
      }) |>
      ungroup() |>
      mutate(check = check, .before = 1)
  }) |>
  list_rbind()

if (nrow(predictor_comparison) > 0) {
  write_csv(predictor_comparison, file.path("output/tables", "robustness_predictors.csv"))
  print(predictor_comparison, width = Inf)

  predictor_comparison |>
    transmute(`Check`                      = if_else(check == "A", "A: mortgage lending",
                                                     "B: series ending 2016"),
              `h`                          = as.character(h),
              `N`                          = as.character(n),
              `RMSE RF without`            = rmse_without,
              `RMSE RF with`               = rmse_with,
              `Relative RMSE (with/without)` = relative_rmse,
              `DM p-value`                 = dm_p,
              `CW p-value`                 = cw_p) |>
    write_table("robustness_predictors")
}

# --- Figure: actual values and forecasts ---------------------------------------

plot_data <- forecasts |>
  filter(spec == "main") |>
  select(h, target_date, Actual = actual, `AR(1)` = ar1, `Random forest` = rf) |>
  pivot_longer(c(Actual, `AR(1)`, `Random forest`), names_to = "series") |>
  mutate(series = factor(series, levels = c("Actual", "AR(1)", "Random forest")),
         h = factor(paste0("h = ", h), levels = paste0("h = ", sort(unique(forecasts$h)))))

p <- ggplot(plot_data, aes(target_date, value, colour = series, linetype = series)) +
  geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey60") +
  geom_line(linewidth = 0.45) +
  facet_wrap(~ h, ncol = 1) +
  scale_colour_manual(values = c("Actual" = "grey20", "AR(1)" = "#c26a00",
                                 "Random forest" = line_colour)) +
  scale_linetype_manual(values = c("Actual" = "solid", "AR(1)" = "dashed",
                                   "Random forest" = "solid")) +
  labs(x = NULL, y = "Real house price growth, q/q (%)", colour = NULL, linetype = NULL) +
  theme_paper(base_size = 9) +
  theme(legend.position = "top")

for (ext in c("pdf", "png")) {
  ggsave(file.path("output/figures", paste0("forecasts.", ext)), p,
         width = 17, height = 18, units = "cm", dpi = 300)
}
