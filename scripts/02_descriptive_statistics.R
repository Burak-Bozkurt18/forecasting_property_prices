# =============================================================================
# 02_descriptive_statistics.R
#
# Descriptive overview of the target and all predictors used in the
# forecasts (main model and robustness checks A and B):
#   output/figures/time_series_1.pdf / .png    -- line plots: target, valuation, macro
#   output/figures/time_series_2.pdf / .png    -- line plots: rates, credit, markets, supply
#   output/tables/descriptive_statistics.tex   -- table for the LaTeX paper
#   output/tables/descriptive_statistics.html  -- same table, opens in any browser
#   output/tables/descriptive_statistics.csv   -- same table, plain numbers
#   output/tables/variable_overview.tex / .html / .csv
#                                              -- source, transformation and group
#                                                 of every variable
#
# Input: data/processed/uk_model_data.csv (created by 01_clean_data.R)
# =============================================================================

library(tidyverse)
library(modelsummary)   # datasummary_df() for the LaTeX / HTML table
source("scripts/theme_paper.R")
source("scripts/variable_info.R")   # labels, groups, sources, transformations

fig_dir <- "output/figures"
tab_dir <- "output/tables"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

# Sample used for both the figures and the table: the start of the data used
# in the forecasts (1979Q1). Variables that start later (mortgage lending) or
# end earlier are shown for the quarters in which they are available; the
# table reports each variable's period.
sample_start <- as.Date("1979-01-01")

model_data <- read_csv("data/processed/uk_model_data.csv", show_col_types = FALSE) |>
  filter(date >= sample_start)

# --- Variables (this list also defines the order in figures and tables) -------
# Labels come from variable_info.R
# figure: 1 = target, valuation and macroeconomy; 2 = interest rates, credit,
#         financial markets and housing supply (one figure per page)
# used:   where the variable enters the forecasts (see forecast_setup.R)

labels <- tribble(
  ~variable,                  ~figure, ~used,
  "hp_growth",                  1,     "Target",
  "price_income_g4",            1,     "Main model",
  "real_rent_g4",               1,     "Main model",
  "real_income_g4",             1,     "Main model",
  "real_gdp_pc_g4",             1,     "Main model",
  "population_g4",              1,     "Main model",
  "unemployment",               1,     "Main model",
  "unemployment_d4",            1,     "Main model",
  "inflation",                  1,     "Main model",
  "real_short_rate",            2,     "Main model",
  "short_rate_d4",              2,     "Main model",
  "long_rate_d4",               2,     "Main model",
  "term_spread",                2,     "Main model",
  "mortgage_lending_g4",        2,     "Check A",
  "mortgage_rate_d4",           2,     "Check B",
  "mortgage_spread",            2,     "Check B",
  "corp_spread",                2,     "Check B",
  "share_g4",                   2,     "Main model",
  "usd_gbp_g4",                 2,     "Main model",
  "starts_g4",                  2,     "Main model",
  "completions_g4",             2,     "Main model",
  "starts_completions_ratio",   2,     "Main model"
)

labels <- labels |>
  left_join(select(variable_info, variable, label), by = "variable") |>
  relocate(label, .after = variable)
stopifnot(!anyNA(labels$label))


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
                 breaks = as.Date(paste0(c(1980, 2000, 2020), "-01-01")),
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
# One row per variable, in the order of `labels`. Each statistic uses all
# available observations of that variable since sample_start; the period
# column gives the first and last available quarter.

quarter_label <- function(d) paste0(format(d, "%Y"), " Q", (as.integer(format(d, "%m")) + 2) %/% 3)

desc_stats <- long |>
  group_by(label) |>
  summarise(Period = paste(quarter_label(min(date)), "\u2013", quarter_label(max(date))),
            N      = as.character(n()),
            Mean   = mean(value),
            SD     = sd(value),
            Min    = min(value),
            Median = median(value),
            Max    = max(value),
            .groups = "drop") |>
  mutate(`Used in` = labels$used[match(label, labels$label)], .after = label) |>
  rename(Variable = label) |>
  arrange(Variable)                      # factor order = order of `labels`

write_csv(desc_stats, file.path(tab_dir, "descriptive_statistics.csv"))

for (ext in c("tex", "html")) {
  datasummary_df(mutate(desc_stats, Variable = as.character(Variable)), fmt = 2,
                 output = file.path(tab_dir, paste0("descriptive_statistics.", ext)))
}

# Show the table in the console / RStudio Viewer when run interactively
if (interactive()) print(desc_stats, n = Inf, width = Inf)

# --- 3. Table: sources, transformations and groups -----------------------------
# Every variable that enters the forecasts, in the order of variable_info.R.
# Groups are shown as row headers rather than as a column, and the two lags
# of the target share one row. Written with tinytable (used by modelsummary
# internally).
#
# LaTeX: the table is a multipage `longtblr` (tabularray) that can break
# across pages and repeats the column header on every page. A longtblr is
# not a float, so in the paper include it WITHOUT a table environment:
#   \input{output/tables/variable_overview.tex}
# Caption and label are set here (refer to it with \ref{tab:variable_overview}).
# The caption is placed below the table (on its last page) by a small
# tabularray theme, `captionbelow`, which is written at the top of the .tex
# file. Group headers are bold.

overview <- variable_info |>
  filter(variable != "hp_lag1") |>
  mutate(label = if_else(variable == "hp_lag0",
                         "Real house price growth, t and t-1 (%)", label),
         transformation = if_else(variable == "hp_lag0",
                                  "Target at t and t-1", transformation)) |>
  select(Group = group, Variable = label, Source = source,
         Transformation = transformation)

write_csv(overview, file.path(tab_dir, "variable_overview.csv"))

overview_note <- paste(
  "y/y log growth: 100 times the four-quarter difference of the log (%);",
  "y/y change: four-quarter difference (pp); q/q: quarter on quarter.",
  "Monthly series (3-month rate, exchange rate) are averaged to quarters.",
  "Housing starts and completions: UK total imputed for 2020Q2-2022Q1 (Wales missing).",
  "AHPI: OECD Analytical house price indicators; KEI: OECD Key short-term",
  "economic indicators; QNA: OECD Quarterly national accounts; IHB: ONS",
  "Indicators of house building; BoE: Bank of England. Series codes in parentheses."
)

# Row headers: one per group, inserted above the group's first row
# (groups are contiguous in variable_info.R)
group_start <- which(!duplicated(overview$Group))
group_rows  <- setNames(as.list(group_start), overview$Group[group_start])

overview_tt <- overview |>
  select(-Group) |>
  tinytable::tt(width = c(0.36, 0.36, 0.28), notes = overview_note,
                caption = "Variables: sources and transformations") |>
  tinytable::group_tt(i = group_rows) |>
  tinytable::style_tt(i = "groupi", bold = TRUE) |>
  tinytable::format_tt(escape = TRUE) |>
  tinytable::theme_latex(multipage = TRUE, rowhead = 1,
                         outer = "theme=captionbelow,label={tab:variable_overview},")
for (ext in c("tex", "html")) {
  tinytable::save_tt(overview_tt, file.path(tab_dir, paste0("variable_overview.", ext)),
                     overwrite = TRUE)
}

# tabularray theme: no caption above the table (first page) or "continued"
# caption (later pages); caption after the notes on the last page
caption_below <- c(
  "\\NewTblrTheme{captionbelow}{",
  "  \\DefTblrTemplate{firsthead}{default}{}",
  "  \\DefTblrTemplate{middlehead,lasthead}{default}{}",
  "  \\DefTblrTemplate{lastfoot}{default}{%",
  "    \\UseTblrTemplate{note}{default}%",
  "    \\UseTblrTemplate{remark}{default}%",
  "    \\UseTblrTemplate{caption}{default}}",
  "}"
)
tex_file <- file.path(tab_dir, "variable_overview.tex")
writeLines(c(caption_below, readLines(tex_file)), tex_file)

if (interactive()) print(overview, n = Inf, width = Inf)
