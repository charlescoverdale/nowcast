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
  period, used to detect partial periods. The default (`NULL`) follows
  the frequency of each indicator: for monthly data, 3 with a quarterly
  target and 12 with an annual one.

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
measured as rates or indices (industrial production, CPI). For stock
variables (interest rates, exchange rates), pass
`agg_fun = function(x, ...) tail(x, 1)` to take end-of-period values.
For flow variables in levels (total sales), use `agg_fun = sum` – but
note that `sum` will understate the true quarterly total for partial
quarters at the ragged edge (a warning is emitted). Observations are
sorted by date first, and a period in which an indicator has no data is
`NA` whatever the function.

Average the levels of an indicator **before** taking growth rates. GDP
growth compares one quarter's average level with the last, and the mean
of three monthly growth rates does not: it is a third of the change from
the last month of one quarter to the last month of the next. The two can
differ in sign when a series falls and recovers within a quarter. Use
[`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md)
on the levels, then
[`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md),
and give the resulting quarterly series to `nc_align()`, as in the
second example.

When a quarter has fewer than `freq_ratio` monthly observations (a
partial quarter at the ragged edge), the aggregation proceeds on the
available data and a message is emitted. The `n_months` column in the
output data frame records how many observations contributed to each
quarterly value for each indicator.

## Examples

``` r
# Create synthetic quarterly target and monthly indicators
target <- data.frame(
  date = seq(as.Date("2020-01-01"), by = "quarter", length.out = 16),
  value = rnorm(16, 0.5, 0.4)
)
ind1 <- data.frame(
  date = seq(as.Date("2020-01-01"), as.Date("2023-12-01"), by = "month"),
  value = rnorm(48)
)
aligned <- nc_align(target, indicator1 = ind1)

# From monthly levels: average to quarters first, then take growth rates
sales <- data.frame(
  date = seq(as.Date("2019-10-01"), as.Date("2023-12-01"), by = "month"),
  value = 100 * exp(cumsum(rnorm(51, 0.003, 0.01)))
)
sales_growth <- nc_transform(nc_aggregate(sales), "log_diff")
nc_align(target, sales = sales_growth)
#> 
#> ── Aligned Nowcasting Dataset ──────────────────────────────────────────────────
#> • Target: target (quarterly)
#> • Indicators: 1 (sales)
#> • Periods: 16 (2020-01-01 to 2023-10-01)
```
