# Align Mixed-Frequency Time Series

Merges a quarterly or annual target series with one or more
higher-frequency indicator series into a single aligned dataset.
Indicators are averaged, or combined with another function, to the
frequency of the target.

## Usage

``` r
nc_align(
  target,
  ...,
  transform = NULL,
  months = NULL,
  freq_ratio = NULL,
  agg_fun = mean
)
```

## Arguments

- target:

  A data frame with columns `date` (Date) and `value` (numeric)
  containing the quarterly or annual target variable (e.g. GDP growth).

- ...:

  One or more data frames, each with columns `date` and `value` and one
  row for each date. Names are used as column names in the output; if
  unnamed, generic names are assigned.

- transform:

  Optional. Turns indicators given as levels into changes on the
  previous period: `"log_diff"` for growth in per cent (100 times the
  change in logs) or `"diff"` for a difference. One value for every
  indicator, or a named vector such as
  `c(retail = "log_diff", rate = "diff")`. Default: use the values as
  given.

- months:

  Optional whole number. Use only the first `months` months of every
  period, for every indicator. A quarterly value counts whole, whatever
  month it is dated. The default sets the cut-off for each indicator,
  from the months or days it has in the first period after the last
  published target.

- freq_ratio:

  Integer. The number of high-frequency observations in a complete
  low-frequency period, used to say when a period has gaps. The default
  (`NULL`) follows the frequency of each indicator: for monthly data, 3
  with a quarterly target and 12 with an annual one. Set it to 2 for a
  survey that runs in two months of each quarter, and set `months`
  yourself while the quarter is not over: the default cut-off needs a
  survey for every month. Daily and weekly data have gaps when a month
  has no value.

- agg_fun:

  Function that turns the observations of a period into one number
  (default [mean](https://rdrr.io/r/base/mean.html)).

## Value

An `nc_dataset` object, a list with components:

- data:

  A data frame with `date` (first day of the quarter or year) plus
  columns for the target and each indicator. For each indicator, a
  column ending in `_n_months` counts the observations used.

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

- months_used:

  For each indicator, how many months of each period are used. For daily
  and weekly data the last of them may be used in part.

## Details

Periods after the last one in `target` are kept when at least one
indicator has data for them, with `NA` for the target. These are the
periods that
[`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
can nowcast.

The target must have one row per quarter or per year. An annual target
is matched to calendar years. A target with a single row is taken to be
quarterly.

## When the quarter is not over

Suppose the quarter to be nowcast has data for January only. By default
every earlier quarter then uses its first month only as well, so that
the equation is fitted to what is known when the nowcast is made. Its
interval then allows for the missing months, and
[`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
measures the accuracy of a nowcast made at that point in the quarter.
Each indicator has its own cut-off, and a message gives it.

Daily data are cut at the same day of every quarter, and weekly data
after the same number of weeks, until no more values are due in the
quarter. On 1 March that is the first 60 days of each quarter, or 61 in
a leap year. If a public holiday falls on the last working day, the
quarter still counts as unfinished, which costs a few days of data. In
the first days of a quarter, those that began with a weekend or a
holiday may have no value yet, and are left out of the fit.

Fitting to complete quarters instead, and feeding in the one month,
gives intervals that can be too narrow, the more so the closer the
indicator follows the target. In simulations with one month of data, 95
percent intervals made that way held the true value 50 to 89 percent of
the time for an indicator that explains 80 percent of the variance of
the target, and 90 to 95 percent for one that explains 20 percent
(`paper/coverage.R` in the GitHub repository). On US GDP from 2012 to
2025 the two ways do about equally well.

Use `months` to set the cut-off yourself, for example to see how
accuracy improves as each month arrives.

## Levels and growth rates

GDP growth compares one quarter's average level with the last. The mean
of three monthly growth rates does not: it is a third of the change from
the last month of one quarter to the last month of the next. The two can
differ in sign when a series falls and recovers within a quarter. So
give monthly *levels* and ask for the change with `transform`. It
compares the average for the quarter, or for its first months, with the
average of the whole quarter before.

If either quarter lacks a month, the change is `NA` and a message says
so: with a level that grows, the average of the other months is not the
average of the quarter. There is no US consumer price index for October
2025, for example, so the fourth quarter of 2025 and the first of 2026
have no growth rate until you fill in that month.

## Other ways to combine observations

`agg_fun = mean` suits rates, indices and growth. For the last value of
a quarter use `agg_fun = function(x) tail(x, 1)`, and for a total,
`agg_fun = sum`. Observations are sorted by date first, missing values
are left out, and a period in which an indicator has no data is `NA`
whatever the function.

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

# Monthly levels to January 2024: quarterly growth from the first month of
# each quarter
sales <- data.frame(
  date = seq(as.Date("2019-10-01"), as.Date("2024-01-01"), by = "month"),
  value = 100 * exp(cumsum(rnorm(52, 0.003, 0.01)))
)
nc_align(target, sales = sales, transform = "log_diff")
#> ℹ Months of data in the quarter to be nowcast: sales (1 of 3).
#> ℹ Every quarter is cut at the same point, so the interval allows for this.
#> 
#> ── Aligned Nowcasting Dataset ──────────────────────────────────────────────────
#> • Target: target (quarterly)
#> • Indicators: 1 (sales)
#> • Periods: 17 (2020-01-01 to 2024-01-01)
```
