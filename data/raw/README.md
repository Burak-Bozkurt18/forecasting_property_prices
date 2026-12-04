# Raw data

Files are named `<source>_<content>_<series code>.<ext>`. They are kept exactly as downloaded; all cleaning happens in R scripts.

| File | Source | Series | Frequency | Coverage |
|---|---|---|---|---|
| `boe_secured_lending_lpqb3se.csv` | Bank of England Database (`LPQB3SE`) | MFIs' sterling net secured lending to individuals, amounts outstanding, £m, SA | Quarterly | 1986Q4–2026Q3 |
| `fred_corporate_borrowing_spread_cbslukq.csv` | FRED (`CBSLUKQ`) | Corporate borrowing spread on loans from banks, UK | Quarterly | 1978Q1–2016Q4 |
| `fred_interbank_rate_3m_ir3tib01gbm156n.csv` | FRED / OECD (`IR3TIB01GBM156N`) | 3-month interbank rate, UK | Monthly | 1957-01–2026-01 |
| `fred_mortgage_rate_variable_hvmrukq.csv` | FRED (`HVMRUKQ`) | Variable mortgage rate, UK | Quarterly | 1939Q3–2016Q4 |
| `fred_usd_gbp_exchange_rate_exusuk.csv` | FRED (`EXUSUK`) | US dollars to UK pound spot exchange rate | Monthly | 1971-01–2026-11 |
| `fred_usd_gbp_exchange_rate_usukfxukq.csv` | FRED (`USUKFXUKQ`) | US dollar / pound exchange rate (superseded by `EXUSUK`) | Quarterly | 1969Q1–2016Q4 |
| `oecd_house_price_indicators.csv` | OECD Analytical house prices indicators | Nominal & real HPI, price-to-income, price-to-rent, rent prices (SA) | Quarterly | 1968–2026 |
| `oecd_key_economic_indicators.csv` | OECD Key short-term economic indicators | CPI (index, y/y), long-term rate, building permits (to 2020Q3), share prices (y/y) | Quarterly | 1955–2026 |
| `oecd_long_term_rate_finmark.csv` | OECD Financial market | Long-term interest rate (duplicate of KEI series) | Quarterly | 1960Q1–2025Q4 |
| `oecd_real_gdp_growth.csv` | OECD Quarterly national accounts | Real GDP growth, y/y, chain-linked volume | Quarterly | 1956Q1–2026Q3 |
| `ons_gross_disposable_income_per_head_crxs.csv` | ONS (`CRXS`) | Households' gross disposable income per head, current prices, SA | Quarterly | 1955Q1–2026Q2 |
| `ons_house_building.xlsx` | ONS Indicators of house building | Permanent dwellings started and completed (table 1a: UK, NSA) | Quarterly | 1978Q1–2026Q2 |
| `ons_population_ebaq.csv` | ONS (`EBAQ`) | UK resident population, interpolated quarterly, thousands | Quarterly | 1955Q1–2026Q3 |
| `ons_real_disposable_income_per_head_crxx.csv` | ONS (`CRXX`) | Households' real disposable income per head, CVM, SA | Quarterly | 1955Q1–2026Q2 |
| `ons_unemployment_rate_mgsx.csv` | ONS (`MGSX`) | Unemployment rate, 16+, SA | Monthly / quarterly | 1971–2026 |
