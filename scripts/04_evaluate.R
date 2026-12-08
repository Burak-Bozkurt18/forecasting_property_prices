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
# Output
#   output/tables/forecast_accuracy.csv / .tex / .html
#   output/figures/forecasts.pdf / .png
# =============================================================================

library(tidyverse)
library(modelsummary)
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

# --- Accuracy table ------------------------------------------------------------

accuracy <- forecasts |>
  group_by(h) |>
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
  ungroup()

write_csv(accuracy, file.path("output/tables", "forecast_accuracy.csv"))
print(accuracy, width = Inf)

accuracy_table <- accuracy |>
  transmute(`Horizon (quarters)` = as.character(h),
            `N`                  = as.character(n),
            `RMSE AR(1)`         = rmse_ar1,
            `RMSE RF`            = rmse_rf,
            `Relative RMSE`      = relative_rmse,
            `DM statistic`       = dm_stat,
            `DM p-value`         = dm_p,
            `CW statistic`       = cw_stat,
            `CW p-value`         = cw_p)

for (ext in c("tex", "html")) {
  datasummary_df(accuracy_table, fmt = 3,
                 output = file.path("output/tables", paste0("forecast_accuracy.", ext)))
}

# --- Figure: actual values and forecasts ---------------------------------------

plot_data <- forecasts |>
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
