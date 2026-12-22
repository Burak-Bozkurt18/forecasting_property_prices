# =============================================================================
# 01_clean_data.R
#
# Reads the raw files in data/raw/, converts every series to quarterly
# frequency and builds
#   data/processed/uk_quarterly_levels.csv  -- cleaned series in levels
#   data/processed/uk_model_data.csv        -- target + transformed predictors
#
# Conventions
#   * Quarters are identified by the first day of the quarter (Date), e.g.
#     1987-01-01 = 1987Q1, plus a readable label "1987 Q1".
#   * Monthly series are averaged to quarters; a quarter is kept only if all
#     three months are available.
#   * Growth rates are log differences in percent: 100 * (log x_t - log x_{t-k}).
#     Target: quarter-on-quarter (k = 1). Predictors: year-on-year (k = 4).
#   * Interest rates, spreads and the unemployment rate are in percent;
#     their changes are in percentage points.
#   * Predictors are NOT lagged here. Lagging (forecast horizon) is done in
#     the modelling script so that the timing is visible in one place.
# =============================================================================

library(tidyverse)
library(readxl)

raw_dir <- "data/raw"
out_dir <- "data/processed"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw <- function(file) file.path(raw_dir, file)

# --- Helpers -----------------------------------------------------------------

# Date of the first day of a quarter
quarter_date <- function(year, quarter) {
  as.Date(sprintf("%d-%02d-01", as.integer(year), 3L * as.integer(quarter) - 2L))
}

# Month abbreviation ("Mar") -> quarter. Uses month.abb, which is always
# English, so this works regardless of the computer's locale.
month_to_quarter <- function(mon) (match(str_to_title(mon), month.abb) - 1L) %/% 3L + 1L

# Log growth in percent over k quarters
log_growth <- function(x, k) 100 * (log(x) - dplyr::lag(log(x), k))

# ONS time-series CSV (metadata rows on top, then annual / quarterly /
# monthly observations as "period","value"). Returns the quarterly rows.
read_ons_quarterly <- function(file, name) {
  read_csv(raw(file), col_names = c("period", "value"), col_types = "cc",
           show_col_types = FALSE) |>
    filter(str_detect(period, "^\\d{4} Q[1-4]$")) |>
    mutate(date = quarter_date(str_sub(period, 1, 4), str_sub(period, 7, 7)),
              !!name := as.numeric(value), 
           .keep = "none")
}

# FRED CSV (observation_date, value). Quarterly files are returned as is,
# monthly files are averaged to complete quarters.
read_fred <- function(file, name, monthly = FALSE) {
  d <- read_csv(raw(file), col_types = "Dd", show_col_types = FALSE,
                na = c("", "."))
  names(d) <- c("date", "value")
  if (monthly) {
    d <- d |>
      filter(!is.na(value)) |>
      mutate(date = quarter_date(format(date, "%Y"),
                                 (as.integer(format(date, "%m")) - 1L) %/% 3L + 1L)) |>
      group_by(date) |>
      summarise(n = n(), value = mean(value), .groups = "drop") |>
      filter(n == 3) |>
      select(-n)
  }
  rename(d, !!name := value)
}

# OECD SDMX CSV: keep rows matching the given column filters.
read_oecd <- function(file, name, ...) {
  read_csv(raw(file), col_types = cols(.default = "c"), show_col_types = FALSE,
           name_repair = "minimal") |>
    filter(...) |>
    mutate(date = quarter_date(str_sub(TIME_PERIOD, 1, 4), str_sub(TIME_PERIOD, 7, 7)),
              !!name := as.numeric(OBS_VALUE),
           .keep = "none") |>
    arrange(date)
}

# --- 1. OECD house price indicators ------------------------------------------

oecd_hp <- "oecd_house_price_indicators.csv"
house_prices <- list(
  read_oecd(oecd_hp, "hpi_real",    MEASURE == "RHP"),      # real house price index (target)
  read_oecd(oecd_hp, "hpi_nominal", MEASURE == "HPI"),      # nominal house price index
  read_oecd(oecd_hp, "price_rent",  MEASURE == "HPI_RPI"),  # price-to-rent ratio
  read_oecd(oecd_hp, "rent",        MEASURE == "RPI")       # rent price index
) |> Reduce(f = function(a, b) full_join(a, b, by = "date"))

# --- 2. OECD key economic indicators and GDP ---------------------------------

oecd_kei <- "oecd_key_economic_indicators.csv"
kei <- list(
  read_oecd(oecd_kei, "cpi",          MEASURE == "CP"   & UNIT_MEASURE == "IX"),
  read_oecd(oecd_kei, "long_rate",    MEASURE == "IRLT"),
  read_oecd(oecd_kei, "permits",      MEASURE == "NODW" & UNIT_MEASURE == "IX"),
  read_oecd(oecd_kei, "share_g4",     MEASURE == "SHARE"),   # already y/y growth in %
  read_oecd("oecd_real_gdp_growth.csv", "gdp_g4", TRANSACTION == "B1GQ") # y/y growth in %
) |> Reduce(f = function(a, b) full_join(a, b, by = "date"))

# --- 3. ONS series ------------------------------------------------------------

ons <- list(
  read_ons_quarterly("ons_gross_disposable_income_per_head_crxs.csv", "income_nominal_pc"),
  read_ons_quarterly("ons_real_disposable_income_per_head_crxx.csv",  "income_real_pc"),
  read_ons_quarterly("ons_population_ebaq.csv",                       "population"),
  read_ons_quarterly("ons_unemployment_rate_mgsx.csv",                "unemployment")
) |> Reduce(f = function(a, b) full_join(a, b, by = "date"))

# --- 4. FRED series -----------------------------------------------------------

fred <- list(
  read_fred("fred_interbank_rate_3m_ir3tib01gbm156n.csv", "short_rate", monthly = TRUE),
  read_fred("fred_usd_gbp_exchange_rate_exusuk.csv",      "usd_gbp",    monthly = TRUE),
  read_fred("fred_corporate_borrowing_spread_cbslukq.csv", "corp_spread"),
  read_fred("fred_mortgage_rate_variable_hvmrukq.csv",     "mortgage_rate")
) |> Reduce(f = function(a, b) full_join(a, b, by = "date"))

# --- 5. Bank of England: secured lending to individuals -----------------------
# Dates look like "30 Sep 26" (quarter end). Parsed by hand so that it does
# not depend on the locale (e.g. German month names on Windows).

boe <- read_csv(raw("boe_secured_lending_lpqb3se.csv"), col_types = "cd",
                show_col_types = FALSE)
names(boe) <- c("period", "mortgage_lending")
boe <- boe |>
  mutate(yy   = as.integer(str_sub(period, -2)),
         year = if_else(yy > 50L, 1900L + yy, 2000L + yy),
         date = quarter_date(year, month_to_quarter(str_sub(period, -6, -4)))) |>
  select(date, mortgage_lending) |>
  arrange(date)

# --- 6. ONS house building: starts and completions ---------------------------
# Table 1a (UK) is missing 2020Q2-2022Q1 because Wales did not publish
# figures for those quarters. England, Scotland and Northern Ireland are
# available, so the UK total is imputed as
#   (England + Scotland + NI) * average ratio UK / (England + Scotland + NI)
# over the four quarters before and after the gap. Wales is ~3% of UK
# house building, so the imputation error is negligible.

read_building <- function(sheet) {
  read_excel(raw("ons_house_building.xlsx"), sheet = sheet, skip = 5,
             col_types = "text") |>
    mutate(date = quarter_date(str_sub(Period, -4),
                                  month_to_quarter(str_sub(Period, 1, 3))),
              starts      = suppressWarnings(as.numeric(`Started - All Dwellings`)),
              completions = suppressWarnings(as.numeric(`Completed - All Dwellings`)),
           .keep = "none")
}

building_uk  <- read_building("1a")
building_esn <- bind_rows(read_building("1b"), read_building("1d"), read_building("1e")) |>
  group_by(date) |>
  summarise(starts_esn = sum(starts), completions_esn = sum(completions), .groups = "drop")

building <- building_uk |>
  left_join(building_esn, by = "date") |>
  mutate(gap = is.na(starts) | is.na(completions))

gap_dates <- building$date[building$gap]
window    <- building |>
  filter(!gap,
         date >= min(gap_dates) - 365, date <= max(gap_dates) + 365)
ratio_starts      <- mean(window$starts      / window$starts_esn)
ratio_completions <- mean(window$completions / window$completions_esn)

building <- building |>
  mutate(starts_imputed = gap,
         starts      = if_else(gap, starts_esn      * ratio_starts,      starts),
         completions = if_else(gap, completions_esn * ratio_completions, completions)) |>
  select(date, starts, completions, starts_imputed)

# --- 7. Merge all series in levels -------------------------------------------

levels <- list(house_prices, kei, ons, fred, boe, building) |>
  Reduce(f = function(a, b) full_join(a, b, by = "date")) |>
  arrange(date) |>
  # regular quarterly grid, so that lag() always means "previous quarter"
  complete(date = seq(min(date), max(date), by = "quarter")) |>
  mutate(quarter = paste0(format(date, "%Y"), " Q", (as.integer(format(date, "%m")) + 2L) %/% 3L),
         .after = date)

# --- 8. Target and predictors ------------------------------------------------

model_data <- levels |>
  mutate(
    date, quarter,
    
    # Target: real house price growth, q/q log difference in percent
    hp_growth = log_growth(hpi_real, 1),
    
    # Valuation
    price_income_g4  = log_growth(hpi_nominal / income_nominal_pc, 4), # own ratio, nominal / nominal
    price_rent_g4    = log_growth(price_rent, 4),
    real_rent_g4     = log_growth(rent / cpi, 4),
    
    # Income, output, population, labour market
    real_income_g4   = log_growth(income_real_pc, 4),
    real_gdp_pc_g4   = 100 * log(1 + gdp_g4 / 100) - log_growth(population, 4),
    population_g4    = log_growth(population, 4),
    unemployment,
    unemployment_d4  = unemployment - lag(unemployment, 4),
    
    # Prices and interest rates
    inflation        = log_growth(cpi, 4),
    short_rate,
    short_rate_d4    = short_rate - lag(short_rate, 4),
    real_short_rate  = short_rate - inflation,                   # ex-post real rate
    long_rate,
    long_rate_d4     = long_rate - lag(long_rate, 4),
    term_spread      = long_rate - short_rate,
    
    # Mortgage market and credit conditions
    mortgage_rate_d4   = mortgage_rate - lag(mortgage_rate, 4),   # ends 2016Q4
    mortgage_spread    = mortgage_rate - short_rate,              # ends 2016Q4
    mortgage_lending_g4 = log_growth(mortgage_lending, 4),        # from 1987Q4
    corp_spread,                                                  # ends 2016Q4
    
    # Financial markets
    share_g4,
    usd_gbp_g4       = log_growth(usd_gbp, 4),
    
    # Housing supply (starts/completions are not seasonally adjusted:
    # y/y growth and 4-quarter sums remove the seasonal pattern)
    starts_g4        = log_growth(starts, 4),
    completions_g4   = log_growth(completions, 4),
    starts_completions_ratio =
      (starts + lag(starts, 1) + lag(starts, 2) + lag(starts, 3)) /
      (completions + lag(completions, 1) + lag(completions, 2) + lag(completions, 3)),
    permits_g4       = log_growth(permits, 4),                   # ends 2020Q3
    
    starts_imputed,
    .keep = "none"
  ) |>
  filter(!is.na(hp_growth))

# --- 9. Save -----------------------------------------------------------------

write_csv(levels,     file.path(out_dir, "uk_quarterly_levels.csv"), na = "")
write_csv(model_data, file.path(out_dir, "uk_model_data.csv"),       na = "")

# --- 10. Coverage report ------------------------------------------------------

coverage <- model_data |>
  select(-date, -starts_imputed) |>
  pivot_longer(-quarter, names_to = "variable") |>
  filter(!is.na(value)) |>
  group_by(variable) |>
  summarise(first = first(quarter), last = last(quarter), n = n(), .groups = "drop") |>
  arrange(first, variable)

message("Wrote ", nrow(model_data), " quarters (",
        first(model_data$quarter), " - ", last(model_data$quarter), ") to ", out_dir)
message("UK starts/completions imputed for: ",
        paste(model_data$quarter[model_data$starts_imputed %in% TRUE], collapse = ", "))
print(as.data.frame(coverage), row.names = FALSE)
