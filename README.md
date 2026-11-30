# PanganStat

**Tools for Food Price Analysis**

## Overview

PanganStat is an R package designed to support food price analysis. It provides functions for price comparison, correlation analysis, commodity dependency analysis, lead-lag analysis, network analysis, price shock detection, early warning, forecasting, forecast accuracy evaluation, and report generation.

## Features

PanganStat includes the following functions:

- `pangan_price_comparison()` — food price comparison.
- `pangan_correlation()` — correlation analysis.
- `pangan_dependency()` — commodity dependency analysis.
- `pangan_lead_lag()` — lead-lag analysis.
- `pangan_network()` — commodity network analysis.
- `pangan_price_shock()` — price shock detection.
- `pangan_early_warning()` — early warning analysis.
- `pangan_forecast()` — food price forecasting.
- `pangan_forecast_accuracy()` — forecast accuracy evaluation.
- `pangan_report()` — report generation.

## Installation

PanganStat is currently available as a local R package. To install it from the package source directory, use:

```r
devtools::install("path/to/PanganStat")
```

Replace `"path/to/PanganStat"` with the path to the package directory on your computer.

## Data format

All analysis functions expect a data frame in wide format:

- one date column, named by `date_col` (default `"Komoditas (Rp)"`);
- one price column per commodity.

**Dates.** Columns of class `Date` or `POSIXct` are used as they are. Text dates must be
in ISO format (`yyyy-mm-dd`); any other text format (for example `dd/mm/yyyy`) stops with
an error instead of being read incorrectly. Convert such columns first, for example
`data$tanggal <- as.Date(data$tanggal, format = "%d/%m/%Y")`.

**Prices.** Numeric columns are used as they are. For columns stored as text or factor,
the default conversion assumes Indonesian number format (`.` as thousand separator and
`,` as decimal mark), so `"12.500"` becomes `12500`; `"-"` and empty strings become `NA`.
Check the format of your data before relying on this default.

## Usage

```r
library(PanganStat)

set.seed(1)
harga <- data.frame(
  tanggal = as.Date("2024-01-01") + 0:59,
  Beras   = 12000 + cumsum(rnorm(60, 20, 40)),
  Gula    = 15000 + cumsum(rnorm(60, 10, 30)),
  Telur   = 27000 + cumsum(rnorm(60, 15, 80))
)

# Price summary per commodity
pangan_price_comparison(harga, date_col = "tanggal")

# Early warning on price increases
hasil <- pangan_early_warning(harga, date_col = "tanggal")
hasil$warnings

# Forecast and out-of-sample accuracy (same settings in both functions)
pangan_forecast(harga, date_col = "tanggal", h = 7)$forecasts
pangan_forecast_accuracy(harga, date_col = "tanggal", test_size = 7)$accuracy
```

For details on each function, see the help pages, for example `?pangan_early_warning`.

## Limitations

- `pangan_correlation()`, `pangan_dependency()`, `pangan_network()` and
  `pangan_lead_lag()` use price **levels**. Trending price series can produce
  spurious correlations; interpret results with care and do not read them as causal.
- Commodity columns that are sub-categories of one another (for example a total
  and its quality grades) are strongly correlated by construction.
- `pangan_price_shock()` computes Z-scores from the whole sample, not a rolling window.
- `pangan_early_warning()` uses the Z-score only when the historical standard deviation
  is at least `min_sd`; otherwise it falls back to fixed percentage thresholds. When prices
  change rarely, most rows use the fallback rule, so results depend strongly on `min_sd`,
  `min_increase_pct`, `fallback_warning_pct` and `fallback_critical_pct`.
- `pangan_forecast()` uses fixed smoothing parameters (SES or Holt) and gives
  point forecasts only. Missing values inside a series are dropped and the valid
  observations are treated as equally spaced.

## License

PanganStat is distributed under the GPL-3 license.