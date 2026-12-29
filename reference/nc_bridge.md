# Bridge Equation Nowcast

Estimate a bridge equation via OLS and produce a nowcast for the current
or specified period. Bridge equations translate higher-frequency
indicators (e.g. monthly) into estimates of a lower-frequency target
(e.g. quarterly GDP). They are a traditional nowcasting tool in policy
institutions (Banbura et al. 2013). An autoregressive term for the
target variable can be included via the `ar_order` argument.

## Usage

``` r
nc_bridge(formula, data, newdata = NULL, ar_order = 1L, alpha = 0.05)
```

## Arguments

- formula:

  A formula with the target variable on the left-hand side and indicator
  variables on the right (e.g. `target ~ ind1 + ind2`), or `target ~ .`
  for every indicator in `data`. The left-hand side is the name of a
  column: transform the target beforehand. To use an indicator with a
  lag, add it to `data` as a column of its own: `lag(ind1)` in a formula
  is the same as `ind1`, because R's
  [`lag()`](https://rdrr.io/r/stats/lag.html) shifts time series objects
  only.

- data:

  A data frame (or `nc_dataset`) containing the variables in `formula`
  plus a `date` column.

- newdata:

  A one-row data frame with indicator values for the nowcast period.
  Without a `date` column it is taken to be for the period after the
  last published target. If `NULL`, the period is chosen from `data` as
  described above.

- ar_order:

  Integer. Number of autoregressive lags of the target to include
  (default 1). Set to 0 for a static bridge equation with no AR terms.

- alpha:

  Numeric. Significance level for prediction intervals (default 0.05).

## Value

A `nowcast_result` object. `target_period` is the period of the nowcast.

## Details

Without `newdata`, the nowcast is for the first period after the last
published target for which all indicators and target lags are available,
and a message names it. This is what
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
prepares: it keeps the periods after the last target with `NA` for the
target. If there is no such period, the last row with all indicators and
lags is used instead. Its target is already published, so the result is
a fitted value and not a nowcast, and a message says so.

Rows are sorted by `date` and target lags are matched by date. The
period after a missing row therefore has no first lag, and is left out
of the fit. Daily and other data spaced less than a week apart are
lagged by row.

Prediction intervals are computed using the full prediction standard
error, which accounts for both residual variance and estimation
uncertainty in the coefficients, evaluated against a *t* distribution
with appropriate degrees of freedom.

The interval assumes errors of constant variance that are not correlated
over time. A Breusch-Godfrey test at one lag checks the second part, and
a message says when it finds correlation at the 5 percent level. More
lags of the target (`ar_order`) often remove it. The p-value is in
`details$bg_p_value`.

The interval also assumes that the indicators were measured in the same
way in every period.
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
sees to that when the current quarter is not over. A message says when
the period being nowcast has fewer observations than the others.

## References

Baffigi, A., Golinelli, R. and Parigi, G. (2004). Bridge models to
forecast the euro area GDP. *International Journal of Forecasting*,
20(3), 447–460.

Banbura, M., Giannone, D., Modugno, M. and Reichlin, L. (2013).
Now-casting and the real-time data flow. ECB Working Paper 1564.

## Examples

``` r
# \donttest{
# Synthetic example
set.seed(42)
d <- data.frame(
  date = as.Date(paste0(2015:2024, "-01-01")),
  gdp = cumsum(rnorm(10, 0.5, 0.3)),
  ind1 = cumsum(rnorm(10, 0.4, 0.2)),
  ind2 = cumsum(rnorm(10, 0.3, 0.4))
)
d$gdp[10] <- NA # 2024 is not yet published
nc_bridge(gdp ~ ind1 + ind2, data = d)
#> ℹ Nowcast for 2024-01-01. The last published target is 2023-01-01.
#> 
#> ── Nowcast (Bridge Equation) ───────────────────────────────────────────────────
#> • Nowcast: 7.0085
#> • SE: 0.4226
#> • 95% prediction interval: [5.8351, 8.1819]
#> • Target period: 2024-01-01
#> • R-squared: 0.985 | Obs: 8
# }
```
