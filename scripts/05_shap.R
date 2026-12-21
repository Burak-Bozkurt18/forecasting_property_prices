# =============================================================================
# 05_shap.R
#
# SHAP decomposition of the random forest forecasts from 03_forecast.R.
#
# For every horizon and forecast origin, the forest that produced the
# forecast is re-estimated (same training window, hyperparameters and seed,
# hence the identical forest; this is checked). TreeSHAP (package treeshap)
# then splits the forecast into contributions of the predictors:
#
#   forecast = baseline + sum of SHAP values of all predictors
#
# where the baseline is the forest's average prediction over its training
# window. SHAP values are in percentage points of q/q real house price growth.
# treeshap computes path-dependent TreeSHAP with the training window as
# reference data.
#
# Correlated predictors: SHAP values of individual correlated predictors are
# not well identified (the forest can use either), so the main results are
# grouped SHAP values, i.e. the sum over the predictors of a group (SHAP
# values are additive, so this is exact). Groups: see predictor_info in
# forecast_setup.R.
#
# Output
#   output/shap/shap_values.csv               -- one row per forecast and predictor
#   output/tables/shap_importance.csv         -- mean |SHAP| per predictor / group
#   output/figures/shap_importance_groups.*   -- mean |SHAP| per group and horizon
#   output/figures/shap_importance_predictors.* -- mean |SHAP| per predictor
#   output/figures/shap_decomposition.*       -- grouped SHAP of every forecast over time
#   output/figures/shap_dependence.*          -- SHAP value vs predictor value
# =============================================================================

source("scripts/forecast_setup.R")
source("scripts/theme_paper.R")
library(treeshap)

shap_dir <- "output/shap"
dir.create(shap_dir, showWarnings = FALSE, recursive = TRUE)

# SHAP is computed for the main model only
main      <- specs$main
forecasts <- read_csv("output/forecasts/forecasts.csv", show_col_types = FALSE) |>
  filter(spec == "main") |>
  select(-spec)

# --- 1. SHAP values for every forecast -----------------------------------------

shap_one <- function(row, design) {
  train <- training_window(design, row$origin, main$window)
  test  <- design |> filter(date == row$origin)

  # Re-estimate the forest exactly as in 03_forecast.R
  fit <- fit_forest(train, tibble(mtry = row$mtry, min_n = row$min_n),
                    row$rf_seed, main$predictors)
  prediction <- forecast_with(fit, test)
  if (abs(prediction - row$rf) > 1e-8) {
    stop("Re-estimated forest differs from 03_forecast.R at h = ", row$h,
         ", origin ", row$origin, ". Re-run 03_forecast.R first.")
  }

  forest  <- extract_fit_engine(fit)
  x_train <- as.data.frame(select(train, all_of(predictors)))
  x_test  <- as.data.frame(select(test,  all_of(predictors)))

  shap     <- treeshap(ranger.unify(forest, x_train), x_test, verbose = FALSE)$shaps
  baseline <- mean(predict(forest, x_train)$predictions)

  # Additivity check: baseline + SHAP values = forecast
  if (abs(baseline + sum(shap) - prediction) > 1e-6) {
    stop("SHAP values do not add up to the forecast at h = ", row$h,
         ", origin ", row$origin)
  }

  tibble(h = row$h, origin = row$origin, target_date = row$target_date,
         actual = row$actual, forecast = prediction, baseline = baseline,
         variable = predictors,
         value = unlist(x_test[1, predictors]),     # predictor value at origin
         shap  = unlist(shap[1, predictors]))
}

shap_values <- forecasts |>
  group_by(h) |>
  group_modify(function(rows, key) {
    message("SHAP for h = ", key$h, " (", nrow(rows), " forecasts)")
    design <- make_design(key$h, main)
    rows |>
      mutate(h = key$h) |>
      split(seq_len(nrow(rows))) |>
      map(\(row) shap_one(row, design)) |>
      list_rbind() |>
      select(-h)
  }) |>
  ungroup() |>
  left_join(predictor_info, by = "variable")

write_csv(shap_values, file.path(shap_dir, "shap_values.csv"))

# --- 2. Importance: mean absolute SHAP value ------------------------------------

horizon_label <- function(h) factor(paste0("h = ", h), levels = paste0("h = ", sort(unique(h))))
group_levels  <- unique(predictor_info$group)

# Grouped: first sum within group for each forecast, then average |.|
importance_groups <- shap_values |>
  group_by(h, origin, group) |>
  summarise(shap = sum(shap), .groups = "drop") |>
  group_by(h, group) |>
  summarise(mean_abs_shap = mean(abs(shap)), .groups = "drop")

importance_predictors <- shap_values |>
  group_by(h, variable, label, group) |>
  summarise(mean_abs_shap = mean(abs(shap)), .groups = "drop")

bind_rows(
  importance_groups     |> mutate(level = "group", name = group),
  importance_predictors |> mutate(level = "predictor", name = label)
) |>
  select(level, name, group, h, mean_abs_shap) |>
  pivot_wider(names_from = h, names_prefix = "h", values_from = mean_abs_shap) |>
  write_csv(file.path("output/tables", "shap_importance.csv"))

# Bar charts: one panel per horizon; ordered by the average over horizons
importance_plot <- function(d, name_col, file, height) {
  d <- d |>
    mutate(name = fct_reorder({{ name_col }}, mean_abs_shap, .fun = mean),
           h = horizon_label(h))
  p <- ggplot(d, aes(mean_abs_shap, name)) +
    geom_col(fill = line_colour, width = 0.7) +
    facet_wrap(~ h, nrow = 1) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Mean absolute SHAP value (pp)", y = NULL) +
    theme_paper(base_size = 9) +
    theme(panel.grid.major.y = element_blank(),
          panel.spacing = unit(1, "lines"))
  for (ext in c("pdf", "png")) {
    ggsave(file.path("output/figures", paste0(file, ".", ext)), p,
           width = 17, height = height, units = "cm", dpi = 300)
  }
}

importance_plot(importance_groups,     group, "shap_importance_groups",     6)
importance_plot(importance_predictors, label, "shap_importance_predictors", 12)

# --- 3. Decomposition of every forecast over time (grouped) ---------------------
# Bars: contribution of each group; line: forecast minus baseline (= sum of bars)

group_colours <- setNames(
  c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17"),
  group_levels)

decomposition <- shap_values |>
  group_by(h, target_date, group) |>
  summarise(shap = sum(shap), forecast = first(forecast),
            baseline = first(baseline), .groups = "drop") |>
  mutate(group = factor(group, levels = group_levels), h = horizon_label(h))

deviation <- decomposition |> distinct(h, target_date, forecast, baseline)

p <- ggplot(decomposition, aes(target_date, shap)) +
  geom_col(aes(fill = group), width = 80, colour = "white", linewidth = 0.1) +
  geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey40") +
  geom_line(data = deviation, aes(y = forecast - baseline,
                                  linetype = "Forecast minus baseline"),
            linewidth = 0.45, colour = "grey10") +
  facet_wrap(~ h, ncol = 1) +
  scale_fill_manual(values = group_colours) +
  labs(x = NULL, y = "Contribution to forecast (pp)", fill = NULL, linetype = NULL) +
  guides(fill = guide_legend(nrow = 2, order = 1), linetype = guide_legend(order = 2)) +
  theme_paper(base_size = 9) +
  theme(legend.position = "top")

for (ext in c("pdf", "png")) {
  ggsave(file.path("output/figures", paste0("shap_decomposition.", ext)), p,
         width = 17, height = 19, units = "cm", dpi = 300)
}

# --- 4. Dependence: SHAP value against predictor value ---------------------------
# For the four predictors with the largest mean |SHAP| over all horizons

top_predictors <- importance_predictors |>
  group_by(label) |>
  summarise(m = mean(mean_abs_shap)) |>
  slice_max(m, n = 4) |>
  pull(label)

p <- shap_values |>
  filter(label %in% top_predictors) |>
  mutate(label = factor(label, levels = top_predictors), h = horizon_label(h)) |>
  ggplot(aes(value, shap)) +
  geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey60") +
  geom_point(size = 0.9, alpha = 0.7, colour = line_colour) +
  facet_grid(h ~ label, scales = "free_x",
             labeller = labeller(label = label_wrap_gen(22))) +
  labs(x = "Predictor value at forecast origin", y = "SHAP value (pp)") +
  theme_paper(base_size = 9) +
  theme(strip.text.y = element_text(angle = 0),
        panel.spacing = unit(0.8, "lines"))

for (ext in c("pdf", "png")) {
  ggsave(file.path("output/figures", paste0("shap_dependence.", ext)), p,
         width = 17, height = 12, units = "cm", dpi = 300)
}
