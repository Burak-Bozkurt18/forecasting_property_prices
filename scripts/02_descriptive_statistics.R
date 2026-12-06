# =============================================================================
# 02_descriptive_statistics.R
#
# Descriptive overview of the target and all predictors:
#   output/figures/time_series_1.pdf / .png    -- line plots: target, valuation, macro
#   output/figures/time_series_2.pdf / .png    -- line plots: rates, credit, markets, supply
#   output/tables/descriptive_statistics.tex   -- table for the LaTeX paper
#   output/tables/descriptive_statistics.html  -- same table, opens in any browser
#   output/tables/descriptive_statistics.csv   -- same table, plain numbers
#
# Input: data/processed/uk_model_data.csv (created by 01_clean_data.R)
# =============================================================================

library(tidyverse)
library(modelsummary)
source("scripts/theme_paper.R")

fig_dir <- "output/figures"
tab_dir <- "output/tables"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

# Sample used for both the figure and the table. Set e.g. to
# as.Date("1987-10-01") to restrict everything to the estimation sample.
sample_start <- as.Date("1968-07-01")

model_data <- read_csv("data/processed/uk_model_data.csv", show_col_types = FALSE) |>
  filter(date >= sample_start)

# --- Variable labels (also defines the order in figures and table) ------------
# g4 = year-on-year log growth (%), d4 = year-on-year change (pp)
# figure: 1 = target, valuation and macroeconomy; 2 = interest rates, credit,
# financial markets and housing supply (one figure per page)

labels <- tribble(
  ~variable,                  ~label,                                 ~figure,
  "hp_growth",                "Real house price growth, q/q (%)",       1,
  "price_income_g4",          "Price-to-income ratio, y/y (%)",         1,
  "price_rent_g4",            "Price-to-rent ratio, y/y (%)",           1,
  "real_rent_g4",             "Real rents, y/y (%)",                    1,
  "real_income_g4",           "Real disposable income p.c., y/y (%)",   1,
  "real_gdp_pc_g4",           "Real GDP p.c., y/y (%)",                 1,
  "population_g4",            "Population, y/y (%)",                    1,
  "unemployment",             "Unemployment rate (%)",                  1,
  "unemployment_d4",          "Unemployment rate, y/y change (pp)",     1,
  "inflation",                "CPI inflation, y/y (%)",                 1,
  "short_rate",               "3-month interbank rate (%)",             2,
  "short_rate_d4",            "3-month rate, y/y change (pp)",          2,
  "long_rate",                "10-year gilt yield (%)",                 2,
  "long_rate_d4",             "10-year yield, y/y change (pp)",         2,
  "term_spread",              "Term spread (pp)",                       2,
  "mortgage_rate_d4",         "Mortgage rate, y/y change (pp)",         2,
  "mortgage_spread",          "Mortgage spread (pp)",                   2,
  "mortgage_lending_g4",      "Secured lending, y/y (%)",               2,
  "corp_spread",              "Corporate borrowing spread (pp)",        2,
  "share_g4",                 "Share prices, y/y (%)",                  2,
  "usd_gbp_g4",               "USD/GBP rate, y/y (%)",                  2,
  "starts_g4",                "Housing starts, y/y (%)",                2,
  "completions_g4",           "Housing completions, y/y (%)",           2,
  "starts_completions_ratio", "Starts-to-completions ratio",            2,
  "permits_g4",               "Building permits, y/y (%)",              2
)


long <- model_data |>
  select(date, all_of(labels$variable)) |>
  pivot_longer(-date, names_to = "variable", values_to = "value") |>
  filter(!is.na(value)) |>
  left_join(select(labels, variable, figure), by = "variable") |>
  mutate(label = factor(labels$label[match(variable, labels$variable)],
                        levels = labels$label))

# --- 1. Figures: one panel per variable, split over two pages ------------------

# Zero line only in panels where the series crosses zero (otherwise it
# would stretch the y-axis of level variables such as the starts ratio)
zero_lines <- long |>
  group_by(label, figure) |>
  filter(min(value) < 0, max(value) > 0) |>
  distinct(label, figure)

n_col      <- 3      # panels per row
row_height <- 4.6    # cm per row of panels, identical in both figures

for (f in unique(labels$figure)) {
  d <- filter(long, figure == f)
  
  p <- ggplot(d, aes(date, value)) +
    geom_hline(data = filter(zero_lines, figure == f), aes(yintercept = 0),
               linewidth = 0.25, colour = "grey60") +
    geom_line(linewidth = 0.4, colour = line_colour) +
    # scales = "free" shows date labels in every panel; the common limits keep
    # the time axis identical across panels and figures
    facet_wrap(~ label, ncol = n_col, scales = "free",
               labeller = label_wrap_gen(width = 27)) +
    scale_x_date(limits = range(long$date),
                 breaks = as.Date(paste0(c(1970, 1990, 2010), "-01-01")),
                 date_labels = "%Y", expand = expansion(mult = 0.02)) +
    labs(x = NULL, y = NULL) +
    theme_paper(base_size = 9) +
    theme(panel.spacing = unit(1, "lines"))
  
  # A4 text width (~17 cm); height grows with the number of panel rows
  height <- ceiling(n_distinct(d$label) / n_col) * row_height
  for (ext in c("pdf", "png")) {
    ggsave(file.path(fig_dir, paste0("time_series_", f, ".", ext)), p,
           width = 17, height = height, units = "cm", dpi = 300)
  }
}

# --- 2. Table: descriptive statistics -----------------------------------------
# Rows are built as (`Label` = variable) terms, in the order of `labels`,
# so the data keep their short names. Each statistic uses all available
# observations of that variable.

wide <- model_data |> select(all_of(labels$variable))

rows <- paste0("(`", labels$label, "` = ", labels$variable, ")", collapse = " + ")

# N = number of non-missing observations (modelsummary's N() is formatted
# as an integer; all other statistics use two decimals)
desc_formula <- as.formula(paste(rows, "~ N + Mean + SD + Min + Median + Max"))

for (ext in c("tex", "html")) {
  datasummary(desc_formula, data = wide, fmt = 2,
              output = file.path(tab_dir, paste0("descriptive_statistics.", ext)))
}
datasummary(desc_formula, data = wide, fmt = 2,
            output = "data.frame") |>
  write_csv(file.path(tab_dir, "descriptive_statistics.csv"))

# Show the table in the RStudio Viewer when run interactively
if (interactive()) print(datasummary(desc_formula, data = wide, fmt = 2))
