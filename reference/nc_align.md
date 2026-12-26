# Align Mixed-Frequency Time Series

Merges a quarterly or annual target series with one or more
higher-frequency indicator series into a single aligned dataset.
Indicators are aggregated to the frequency of the target using the
specified function (default: mean).

## Usage

``` r
nc_align(target, ..., freq_ratio = NULL, agg_fun = mean)
```

## Arguments

- target:

  A data frame with columns `date` (Date) and `value` (numeric)
  containing the quarterly or annual target variable (e.g. GDP growth).

- ...:

  One or more data frames, each with columns `date` and `value`. Names
  are used as column names in the output; if unnamed, generic names are
  assigned.

- freq_ratio:

  Integer. The number of high-frequency observations per low-frequency
  period, used to detect partial periods. The default (`NULL`) is 3 for
  a quarterly target and 12 for an annual one, as for monthly
  indicators.

- agg_fun:

  Function used to aggregate indicators to the target frequency (default
  [mean](https://rdrr.io/r/base/mean.html)).

## Value

An `nc_dataset` object — a list with components:

- data:

  A data frame with `date` (first day of the quarter or year) plus
  columns for the target and each indicator.

- target_col:

  Name of the target column.

- indicator_cols:

  Character vector of indicator column names.

- target_freq:

  Detected frequency of the target series.

- indicator_freq:

  Detected frequency of the indicator series.

- availability:

  A data frame summarising data availability per series, from the series
  as supplied. See
  [`nc_ragged_edge()`](https://charlescoverdale.github.io/nowcast/reference/nc_ragged_edge.md).

## Details

Periods after the last one in `target` are kept when at least one
indicator has data for them, with `NA` for the target. These are the
periods that
[`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
can nowcast.

The target must have one row per quarter or per year. An annual target
is matched to calendar years. A target with a single row is taken to be
quarterly.

The default `agg_fun = mean` is appropriate for **flow variables**
measured as rates or indices (GDP growth, CPI). For stock variables
(interest rates, exchange rates), pass
`agg_fun = function(x, ...) tail(x, 1)` to take end-of-period values.
For flow variables in levels (total sales), use `agg_fun = sum` – but
note that `sum` will understate the true quarterly total for partial
quarters at the ragged edge (a warning is emitted). Observations are
sorted by date first, and a period in which an indicator has no data is
`NA` whatever the function.

When a quarter has fewer than `freq_ratio` monthly observations (a
partial quarter at the ragged edge), the aggregation proceeds on the
available data and a message is emitted. The `n_months` column in the
output data frame records how many observations contributed to each
quarterly value for each indicator.

## Examples

``` r
# Create synthetic quarterly target and monthly indicators
target <- data.frame(
  date = as.Date(paste0(2020:2023, "-01-01")),
  value = c(0.5, -0.3, 0.8, 0.2)
)
ind1 <- data.frame(
  date = seq(as.Date("2020-01-01"), as.Date("2023-12-01"), by = "month"),
  value = rnorm(48)
)
aligned <- nc_align(target, indicator1 = ind1)
```
