# nowcast

[![CRAN
status](https://www.r-pkg.org/badges/version/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![R-CMD-check](https://github.com/charlescoverdale/nowcast/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/charlescoverdale/nowcast/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

**This package is experimental.** The regression behind it is a standard
method, but the way it handles missing months is the package’s own.

Estimate GDP growth, or another quarterly figure, before it is
published, from monthly indicators that come out sooner.

## What is nowcasting?

US GDP is first published about four weeks after a quarter ends. Monthly
figures on jobs, retail sales and industrial production come out while
the quarter is still under way. Nowcasting uses them to estimate GDP
growth for the current quarter.

Indicators are published with different delays, so the last quarter in
the data usually has some months missing. This is called the ragged
edge. `nowcast` does three things:

- It lines up the monthly and quarterly series, and deals with the
  missing months
- It estimates a bridge equation, which is a regression of quarterly
  growth on the quarterly averages of the monthly indicators
- It tests how accurate the same nowcast would have been in the past

## How is this different from what already exists?

|  | **nowcast** | [**bridgr**](https://CRAN.R-project.org/package=bridgr) | [**midasr**](https://CRAN.R-project.org/package=midasr) | [**dfms**](https://CRAN.R-project.org/package=dfms) |
|----|----|----|----|----|
| Model | Bridge equation | Bridge and MIDAS-style equations | MIDAS regressions | Dynamic factor models |
| When the quarter is not over | Uses the same months of every quarter | Forecasts the missing months, or uses the latest complete block of data | You choose the lags | Kalman filter fills the gaps |
| Backtest in one call | Yes | No | Yes | No |
| Test of equal accuracy | Yes | No | No | No |

Use `midasr` or `dfms` if you want those models, and `bridgr` if you
want the missing months forecast.

We built `nowcast` to be the simple option. It takes you from raw series
to a bridge equation in a few lines, and tests how far you can trust the
result.

## Installation

``` r

install.packages("nowcast")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/nowcast")
```

This page describes the development version, whose results differ from
the version on CRAN. The [change
log](https://charlescoverdale.github.io/nowcast/news/) says how.

## Examples

How fast was the US economy growing in early 2026? Each step below adds
to the answer. The data are US series from
[FRED](https://fred.stlouisfed.org/) since 2002, as they stood in April
2026.

``` r

library(nowcast)

read_series <- function(id) {
  url <- "https://raw.githubusercontent.com/charlescoverdale/nowcast/main/paper/data/"
  d <- read.csv(paste0(url, id, ".csv"))
  data.frame(date = as.Date(d[[1]]), value = d[[2]])
}
gdp      <- nc_transform(read_series("GDPC1"), "log_diff")  # quarterly growth, per cent
gdp      <- gdp[gdp$date >= as.Date("2002-01-01"), ]
payrolls <- read_series("PAYEMS")
industry <- read_series("INDPRO")
retail   <- read_series("RSAFS")
```

### 1. What do we know so far?

GDP stops at the end of 2025. Give the indicators as levels and ask for
growth rates, and
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
compares quarterly averages, as GDP growth does:

``` r

aligned <- nc_align(gdp, payrolls = payrolls, industry = industry, retail = retail,
                    transform = "log_diff")
#> ℹ Months of data in the quarter to be nowcast: retail (2 of 3).
#> ℹ Every quarter is cut at the same point, so the interval allows for this.
nc_ragged_edge(aligned)
#>     series first_date  last_date n_obs n_missing
#> 1   target 2002-01-01 2025-10-01    96         1
#> 2 payrolls 1939-01-01 2026-03-01  1047         0
#> 3 industry 1919-01-01 2026-03-01  1287         0
#> 4   retail 1992-01-01 2026-02-01   410         1
```

Retail sales stop in February. So
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
measures them over the first two months of *every* quarter, and the
equation is fitted to what is known today.

### 2. How fast is GDP growing?

``` r

now <- nc_bridge(target ~ payrolls + industry + retail, data = aligned)
#> ℹ Nowcast for 2026-01-01. The last published target is 2025-10-01.
now
#> 
#> ── Nowcast (Bridge Equation) ─────────────────────────────────────────────────────────────
#> • Nowcast: 0.5639
#> • SE: 0.4485
#> • 95% prediction interval: [-0.3272, 1.455]
#> • Target period: 2026-01-01
#> • R-squared: 0.8873 | Obs: 95
```

GDP is estimated to have grown by 0.6 per cent in the first quarter of
2026, with a 95 per cent prediction interval from -0.3 to 1.5. By
default the equation includes last quarter’s growth too
(`ar_order = 1`). `summary(now)` shows the coefficients.

### 3. Would this have worked in the past?

[`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
goes back through the sample. At each quarter it fits the equation to
earlier quarters only, and nowcasts the next one:

``` r

bt <- nc_backtest(target ~ payrolls + industry + retail, data = aligned, start = 40)
#> Left out 1 period with no published target.
bt
#> 
#> ── Nowcast Backtest (bridge, expanding) ──────────────────────────────────────────────────
#> • Evaluations: 56
#> • Period: 2012-01-01 to 2025-10-01
#> • RMSE: 0.5223
#> • MAE: 0.3826
#> • Bias: -0.0466

# plot(bt) draws a quick version of this chart
```

![Line chart of US quarterly GDP growth and the nowcast made for each
quarter from 2012 to 2025, with a band for the 95 per cent interval. The
two are close in most quarters, and the nowcast follows the fall and
rebound of 2020.](reference/figures/README-backtest-1.png)

_(The code for the charts on this page is in [README.Rmd](https://github.com/charlescoverdale/nowcast/blob/main/README.Rmd).)

The nowcast followed the collapse and rebound of 2020: over all 56
quarters its root-mean-squared error is 0.52 points, against 1.59 for
simply guessing the average growth so far. Leave 2020 out and the gap
nearly closes, at 0.42 against 0.46. In ordinary quarters the average is
hard to beat, and it is worth knowing that before you quote a nowcast.

### 4. Which indicators earn their place?

Backtest two versions and test whether their errors differ:

``` r

jobs   <- nc_backtest(target ~ payrolls, data = aligned, start = 40)
#> Left out 1 period with no published target.
output <- nc_backtest(target ~ industry + retail, data = aligned, start = 40)
#> Left out 1 period with no published target.

rbind(jobs = jobs$metrics, output = output$metrics)
#>             rmse       mae        bias
#> jobs   0.8024787 0.4727145 -0.04165719
#> output 0.7142260 0.4643237 -0.02018329
nc_dm_test(jobs$results$error, output$results$error)$p_value
#> [1] 0.7451071
```

The test cannot tell the two apart. It needs models that are not nested:
neither may contain all the terms of the other.

### 5. How much does waiting for more data help?

Set the number of months by hand to see how accuracy changes through the
quarter:

``` r

rows <- lapply(1:3, function(m) {
  a <- nc_align(gdp, payrolls = payrolls, industry = industry, retail = retail,
                transform = "log_diff", months = m)
  nc_backtest(target ~ payrolls + industry + retail, data = a, start = 40)$metrics
})
#> Left out 1 period with no published target.
#> Left out 1 period with no published target.
#> ℹ Some quarters have fewer observations than the rest, for retail.
#> ℹ Check the `_n_months` columns in the output data.
#> Left out 1 period with no published target.
cbind(months = 1:3, do.call(rbind, rows))
#>   months      rmse       mae        bias
#> 1      1 0.8164791 0.4935535 -0.20356359
#> 2      2 0.5789413 0.4000991 -0.08297110
#> 3      3 0.6025385 0.3894140  0.02262448
```

The second month brings a large gain. The third brings none: the
root-mean-squared error is slightly higher than with two.

## Functions

| Function | Description |
|----|----|
| [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md) | Line up a quarterly or annual target with its indicators |
| [`nc_ragged_edge()`](https://charlescoverdale.github.io/nowcast/reference/nc_ragged_edge.md) | How far each series reaches |
| [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md) | Average a series to quarters or years |
| [`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md) | Growth rates, differences and standardised values |
| [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md) | Bridge equation, nowcast and prediction interval |
| [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md) | Accuracy in past quarters, with an expanding or rolling window |
| [`nc_evaluate()`](https://charlescoverdale.github.io/nowcast/reference/nc_evaluate.md) | Root-mean-squared error, mean absolute error and bias |
| [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md) | Diebold-Mariano test of equal accuracy |
| [`nc_compute()`](https://charlescoverdale.github.io/nowcast/reference/nc_compute.md), [`nc_available()`](https://charlescoverdale.github.io/nowcast/reference/nc_available.md) | Call a method by its name |

Results have [`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods, and a
fitted nowcast has [`predict()`](https://rdrr.io/r/stats/predict.html).

### Good to know

- **Revised data.**
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  uses one table for every date. With today’s revised figures it can
  look better than real time was. The working paper below repeats its US
  example with the figures known on the day before each first GDP
  release, from [ALFRED](https://alfred.stlouisfed.org/). Outside 2020,
  guessing the average then did slightly better than the model (0.41
  against 0.43).
- **Missing months.** Growth needs every month of a quarter and of the
  one before, so `transform` gives `NA` when one is missing, and says
  so. There is no US consumer price index for October 2025, for example.
  Fill the month in before you use the series.
- **Daily and weekly data** work too. Every quarter is cut at the same
  day, or after the same number of weeks.
- **Intervals** assume errors that are independent and of constant
  variance.
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  says so when it finds correlation over time.
- **Nested models.** The Diebold-Mariano test is not meant for a model
  that contains the other one. Clark and West
  ([2007](https://doi.org/10.1016/j.jeconom.2006.05.023)) have a test
  for that case, which is not in the package.
- **The Diebold-Mariano test** uses the small-sample correction of
  Harvey, Leybourne and Newbold (1997), and matches
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html).

A [working
paper](https://charlescoverdale.github.io/publications/nowcast/)
describes the package and applies it to US GDP with four indicators.

## Academic references

- Bańbura, M., Giannone, D., Modugno, M. and Reichlin, L. (2013).
  Now-casting and the real-time data flow. *ECB Working Paper* 1564.
  [Link](https://ideas.repec.org/p/ecb/ecbwps/20131564.html). A survey
  of nowcasting, and of how each data release changes the estimate. The
  place to start.
- Baffigi, A., Golinelli, R. and Parigi, G. (2004). Bridge models to
  forecast the euro area GDP. *International Journal of Forecasting*,
  20(3), 447-460.
  [doi:10.1016/S0169-2070(03)00067-0](https://doi.org/10.1016/S0169-2070(03)00067-0).
  Bridge equations, the method used here.
- Diebold, F. X. and Mariano, R. S. (1995). Comparing predictive
  accuracy. *Journal of Business & Economic Statistics*, 13(3), 253-263.
  [doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599).
  The test in
  [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md).
- Harvey, D., Leybourne, S. and Newbold, P. (1997). Testing the equality
  of prediction mean squared errors. *International Journal of
  Forecasting*, 13(2), 281-291.
  [doi:10.1016/S0169-2070(96)00719-4](https://doi.org/10.1016/S0169-2070(96)00719-4).
  Its correction for small samples.

## Related packages

| Package | What it adds |
|----|----|
| [fred](https://github.com/charlescoverdale/fred) | US series from the Federal Reserve Bank of St. Louis |
| [ons](https://github.com/charlescoverdale/ons) | UK series from the Office for National Statistics |
| [boe](https://github.com/charlescoverdale/boe) | Interest rates and credit from the Bank of England |
| [readecb](https://github.com/charlescoverdale/readecb) | Euro area series from the European Central Bank |
| [inflationkit](https://github.com/charlescoverdale/inflationkit) | Inflation: decomposition, persistence and the Phillips curve |

## Licence

The package is under the MIT licence. The US series on this page come
from the Bureau of Economic Analysis, the Bureau of Labor Statistics,
the Federal Reserve Board and the Census Bureau, through FRED.

Please report problems at [GitHub
Issues](https://github.com/charlescoverdale/nowcast/issues).

## Keywords

nowcasting, GDP, macroeconomics, bridge equations, mixed frequency,
economic forecasting, real-time data, ragged edge, time series, R
package
