# nowcast

[![CRAN
status](https://www.r-pkg.org/badges/version/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/nowcast)](https://CRAN.R-project.org/package=nowcast)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

**nowcast** is an R package for economic nowcasting. It estimates the
current state of a macroeconomic variable (like GDP) before the official
data are released, using higher-frequency indicators that are available
sooner.

A [working
paper](https://charlescoverdale.github.io/publications/nowcast/)
describes the package and applies it to US GDP growth.

## Installation

``` r

install.packages("nowcast")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/nowcast")
```

``` r

library(nowcast)

# Nowcast GDP from monthly indicators
aligned <- nc_align(gdp, retail = retail, ip = ip)
result  <- nc_bridge(target ~ retail + ip, data = aligned)
result$nowcast
```

------------------------------------------------------------------------

## Why nowcasting?

GDP is published with a lag, typically 6 to 8 weeks after the quarter
ends. But monthly indicators like retail sales, industrial production,
and labour market data arrive much sooner. Nowcasting uses these
higher-frequency series to estimate GDP growth in real time, before the
official number appears.

The core challenge is the **ragged edge**: different indicators have
different publication lags. Retail sales might be available through
February, industrial production only through January, and employment
through December, all at the same calendar date. A nowcasting model must
handle this jagged pattern of data availability.

**nowcast** aligns mixed-frequency data, estimates bridge equations (the
standard model at most central banks), and evaluates nowcast performance
through pseudo-real-time backtesting.

------------------------------------------------------------------------

## How does nowcast compare to other packages?

| Feature | **nowcast** | **bridgr** | **midasr** | **dfms** |
|----|----|----|----|----|
| Bridge equations | Yes (with AR terms) | Yes | No | No |
| Mixed-frequency alignment | Yes | Yes | Yes | Yes |
| Ragged-edge diagnostics | Yes | No | No | Yes |
| Pseudo-real-time backtest | Yes | No | Yes (rolling) | No |
| Diebold-Mariano test | Yes (HLN corrected) | No | No | No |
| MIDAS | No | Yes (MIDAS-style) | Yes | No |
| Dynamic factor models | No | No | No | Yes |
| Dependencies | 1 (cli) | 8+ (tidyverse) | 6+ | 3 |

**nowcast** provides bridge equations with integrated evaluation in a
lightweight package. `bridgr` also does bridge equations, and forecasts
the missing months of an indicator, which **nowcast** does not. `midasr`
is a mature MIDAS implementation. `dfms` is a high-quality DFM package
with a C++ backend. **nowcast** focuses on the evaluation side:
pseudo-real-time backtesting and the HLN-corrected Diebold-Mariano test
let you compare nowcasting specifications on the same data.

------------------------------------------------------------------------

## Quick start

### 1. Align mixed-frequency data

``` r

library(nowcast)
set.seed(1)

# Quarterly target (e.g. GDP growth), published to 2024 Q3
gdp <- data.frame(
  date = seq(as.Date("2015-01-01"), by = "quarter", length.out = 39),
  value = rnorm(39, 0.5, 0.3)
)

# Monthly indicators (e.g. retail sales, industrial production)
retail <- data.frame(
  date = seq(as.Date("2015-01-01"), by = "month", length.out = 120),
  value = rnorm(120, 0.4, 0.5)
)
ip <- data.frame(
  date = seq(as.Date("2015-01-01"), by = "month", length.out = 118),  # ragged edge
  value = rnorm(118, 0.3, 0.4)
)

# Align: monthly indicators are averaged to quarterly frequency. 2024 Q4 is
# kept, with NA for the target, and a message says that quarter is incomplete.
aligned <- nc_align(gdp, retail = retail, ip = ip)
aligned
#> -- Aligned Nowcasting Dataset --------------------------------------------------
#> * Target: target (quarterly)
#> * Indicators: 2 (retail, ip)
#> * Periods: 40 (2015-01-01 to 2024-10-01)

# See the ragged edge
nc_ragged_edge(aligned)
#>   series first_date  last_date n_obs n_missing
#> 1 target 2015-01-01 2024-07-01    39         1
#> 2 retail 2015-01-01 2024-12-01   120         0
#> 3     ip 2015-01-01 2024-10-01   118         2
```

The indicators above are already growth rates. If yours are levels,
average them to quarters first and then take growth rates. The mean of
three monthly growth rates is not the growth of the quarterly average,
and the two can differ in sign.

``` r

retail_growth <- nc_transform(nc_aggregate(retail_levels), "log_diff")
aligned <- nc_align(gdp_growth, retail = retail_growth)
```

### 2. Estimate a bridge equation

``` r

# Bridge equation with AR(1) term (default). The nowcast is for the first
# quarter after the last published target.
result <- nc_bridge(target ~ retail + ip, data = aligned)
#> i Nowcast for 2024-10-01. The last published target is 2024-07-01.
result
#> -- Nowcast (Bridge Equation) ---------------------------------------------------
#> * Nowcast: 0.422
#> * SE: 0.3493
#> * 95% CI: [-0.2879, 1.1319]
#> * Target period: 2024-10-01
#> * R-squared: 0.0116 | Obs: 38

# Full summary with coefficients
summary(result)

# Static bridge equation (no AR terms)
nc_bridge(target ~ retail + ip, data = aligned, ar_order = 0)
```

### 3. Evaluate with pseudo-real-time backtesting

``` r

# Expanding-window backtest: train on 1:i-1, nowcast i
bt <- nc_backtest(target ~ retail + ip, data = aligned, start = 20)
#> Left out 1 period with no published target.
bt
#> -- Nowcast Backtest (bridge, expanding) ----------------------------------------
#> * Evaluations: 19
#> * Period: 2020-01-01 to 2024-07-01
#> * RMSE: 0.2852
#> * MAE: 0.2232
#> * Bias: 0.062

# Compare two specifications. The test needs non-nested models: neither may
# contain all the terms of the other.
bt_retail <- nc_backtest(target ~ retail, data = aligned, start = 20)
bt_ip <- nc_backtest(target ~ ip, data = aligned, start = 20)
dm <- nc_dm_test(bt_retail$results$error, bt_ip$results$error)
dm$p_value
#> [1] 0.9256777

# Plot actual vs nowcast
plot(bt)
```

------------------------------------------------------------------------

## Functions

| Category | Function | Description |
|----|----|----|
| Data | [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md) | Align mixed-frequency target and indicators |
| Data | [`nc_ragged_edge()`](https://charlescoverdale.github.io/nowcast/reference/nc_ragged_edge.md) | Summarise data availability across series |
| Data | [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md) | Temporal aggregation (monthly to quarterly/annual) |
| Data | [`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md) | Stationarity transforms (diff, log_diff, standardize) |
| Estimation | [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md) | Bridge equation with optional AR terms |
| Evaluation | [`nc_evaluate()`](https://charlescoverdale.github.io/nowcast/reference/nc_evaluate.md) | RMSE, MAE, and bias |
| Evaluation | [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md) | Diebold-Mariano test (HLN corrected) |
| Evaluation | [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md) | Pseudo-real-time expanding/rolling window evaluation |
| Utility | [`nc_available()`](https://charlescoverdale.github.io/nowcast/reference/nc_available.md) | List available methods |
| Utility | [`nc_compute()`](https://charlescoverdale.github.io/nowcast/reference/nc_compute.md) | Generic dispatcher by method name |
| S3 | [`print()`](https://rdrr.io/r/base/print.html) / [`summary()`](https://rdrr.io/r/base/summary.html) | cli-formatted output for all objects |
| S3 | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) | Actual vs fitted/nowcast plots |
| S3 | [`predict()`](https://rdrr.io/r/stats/predict.html) | Predict from fitted nowcast model |

------------------------------------------------------------------------

## Methodology

### Bridge equations

Bridge equations are the most widely used nowcasting method. They were
developed at the ECB (Runstler and Sedillot 2003, Baffigi et al. 2004)
and remain the standard model at most central banks and treasuries. The
idea is simple: aggregate monthly indicators to the quarterly frequency,
then regress the quarterly target on those aggregated indicators.

Following standard practice,
[`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
includes an autoregressive term by default (`ar_order = 1`) to capture
GDP momentum. The model is:

``` math
y_t = \alpha + \phi y_{t-1} + \sum_i \beta_i \bar{x}_{i,t} + \varepsilon_t
```

where $`\bar{x}_{i,t}`$ is the within-quarter mean of monthly indicator
$`i`$.

Prediction intervals come from
`predict.lm(..., interval = "prediction")`, which accounts for both
residual variance and coefficient estimation uncertainty, evaluated
against the *t* distribution.

### Diebold-Mariano test

The
[`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md)
function implements the Harvey, Leybourne, and Newbold (1997)
modification of the Diebold-Mariano (1995) test. The HLN correction
applies a finite-sample scaling factor and uses the *t*\_{n-1}
distribution rather than the standard normal. This matters at the sample
sizes typical in nowcasting (20-60 quarters). The long-run variance
weights the first *h* - 1 autocovariances equally, as in Diebold and
Mariano (1995), and falls back to Bartlett weights with a warning if the
result is negative. Set `varestimator = "bartlett"` to use Bartlett
weights throughout. The test assumes non-nested models, so it is not
valid for comparing a model with and without the AR term (Clark and West
2007).

### Backtesting

[`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
performs pseudo-real-time evaluation on final revised data. At each
step, the model sees only past data (expanding or rolling window) and
produces a nowcast for the next period. This simulates real-time
performance but does not account for data revisions. True real-time
evaluation requires vintage data (e.g. from FRED’s ALFRED database).

------------------------------------------------------------------------

## Design decisions

- **`nc_` prefix.** Short, distinctive, easy to type and autocomplete.
- **AR terms by default.** GDP growth is serially correlated. Following
  ECB/BoE practice,
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  includes an AR(1) term by default. Set `ar_order = 0` for a static
  specification.
- **Prediction intervals.** Uses the full prediction standard error
  (estimation uncertainty + residual variance) and *t* quantiles, not
  just residual standard deviation with normal quantiles.
- **HLN-corrected DM test.** The original Diebold-Mariano test
  over-rejects in small samples. The HLN correction is now standard
  (used by
  [`forecast::dm.test`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  in R and `statsmodels` in Python).
- **No heavy dependencies.** Depends only on `cli` and `stats`. No
  tidyverse, no Rcpp, no external system libraries.
- **Pure computation.** Does not download data. Pair with
  [`ons`](https://github.com/charlescoverdale/ons),
  [`boe`](https://github.com/charlescoverdale/boe),
  [`fred`](https://github.com/charlescoverdale/fred), or any other data
  source.

------------------------------------------------------------------------

## Limitations

- **Bridge equations only.** MIDAS regressions and dynamic factor models
  are not implemented. For MIDAS, see `midasr`. For DFMs, see `dfms`.
- **Pseudo-real-time evaluation only.** The backtest uses final revised
  data, not vintage data. Data revisions can be material (Banbura et
  al. 2013, ECB WP 1564). True real-time evaluation requires vintage
  data that the user must supply.
- **No automatic indicator forecasting at the ragged edge.** When only
  1-2 months of the current quarter are available,
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  aggregates those months and says that the quarter is incomplete. It
  does not forecast the missing months with AR/ARIMA. Central bank
  implementations typically do this, but it adds model-within-model
  complexity.
- **OLS standard errors.** The reported coefficient standard errors
  assume homoskedastic, serially uncorrelated errors. A Durbin-Watson
  statistic is reported in `result$details$dw_stat` to help diagnose
  autocorrelation. For HAC-robust inference, extract the fitted model
  via `result$model` and use the `sandwich` package.

------------------------------------------------------------------------

## References

- Baffigi, A., Golinelli, R. and Parigi, G. (2004). Bridge models to
  forecast the euro area GDP. *International Journal of Forecasting*,
  20(3), 447–460.
- Clark, T.E. and West, K.D. (2007). Approximately normal tests for
  equal predictive accuracy in nested models. *Journal of Econometrics*,
  138(1), 291–311.
- Diebold, F.X. and Mariano, R.S. (1995). Comparing predictive accuracy.
  *Journal of Business & Economic Statistics*, 13(3), 253–263.
- Harvey, D., Leybourne, S. and Newbold, P. (1997). Testing the equality
  of prediction mean squared errors. *International Journal of
  Forecasting*, 13(2), 281–291.
- Runstler, G. and Sedillot, F. (2003). Short-term estimates of euro
  area real GDP by means of monthly data. *ECB Working Paper No. 276*.

------------------------------------------------------------------------

## Related packages

| Package | Description |
|----|----|
| [`ons`](https://github.com/charlescoverdale/ons) | UK Office for National Statistics data (high and low frequency indicators) |
| [`boe`](https://github.com/charlescoverdale/boe) | Bank of England data (Bank Rate, financial conditions) |
| [`fred`](https://github.com/charlescoverdale/fred) | Federal Reserve Economic Data (US monthly and quarterly indicators) |
| [`readecb`](https://github.com/charlescoverdale/readecb) | European Central Bank data (HICP, monetary aggregates) |
| [`readoecd`](https://github.com/charlescoverdale/readoecd) | OECD cross-country macro indicators |
| [`predictset`](https://github.com/charlescoverdale/predictset) | Conformal prediction intervals around nowcast point estimates |
| [`mpshock`](https://github.com/charlescoverdale/mpshock) | Monetary policy shock series |
| [`inflationkit`](https://github.com/charlescoverdale/inflationkit) | Inflation analysis (decomposition, persistence, Phillips curve) |
| [`ivcheck`](https://github.com/charlescoverdale/ivcheck) | IV diagnostics (for treatment-effect-style nowcasts) |

------------------------------------------------------------------------

## Issues

Found a bug or have a feature request? Please [open an
issue](https://github.com/charlescoverdale/nowcast/issues) on GitHub.

nowcasting, GDP, macroeconomics, bridge equations, mixed frequency,
economic forecasting, real-time data, ragged edge, time series, R
package
