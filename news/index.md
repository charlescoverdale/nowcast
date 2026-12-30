# Changelog

## nowcast (development version)

### Two functions removed

- `nc_compute()` and `nc_available()`, which called a method by its
  name. There is one method: use
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md).
  If you gave `nc_compute()` the formula by position, it ignored
  `ar_order`, `alpha` and `newdata`.

### When the quarter is not over

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  measures every quarter over the months that each indicator has in the
  quarter to be nowcast, and says so. **Results change** whenever that
  quarter is incomplete. The equation used to be fitted to whole
  quarters and then given one or two months, so its interval ignored the
  missing ones. In simulations with one month of data, 95% intervals
  held the true value 50 to 89% of the time for an indicator that
  explains 80% of the variance of the target, and 90 to 95% for one that
  explains 20%. Now they hold it 95% of the time. On US GDP from 2012 to
  2025 the two do about equally well. The new `months` argument sets the
  number of months by hand, and `months = 3` fits to whole quarters.

- Daily and weekly data are cut at the same day of every quarter, or
  after the same number of weeks, until the quarter is over. **Results
  change** for anyone who used the development version of 27 to 29
  December 2026 with such data. It took a quarter as complete from the
  first day of its third month, so the equation was fitted to about 91
  days and given 60. In simulations of daily data to the first day of
  that month, 95% intervals held the true value 74 to 88% of the time,
  and
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  reported about two-thirds of the true error. Weekly data in the first
  week of a quarter lost most of the earlier quarters.

- New `transform` argument of
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md):
  give monthly levels, and ask for `"log_diff"` or `"diff"`. The known
  months are compared with the average of the whole quarter before. If a
  month is missing from either quarter the result is `NA`, and a message
  says so. **Results change** for anyone who used the same development
  version with a gap in the data: it averaged the other months. The
  growth of US consumer prices in the first quarter of 2026, with data
  to January, came out as 0.32 per cent instead of about 0.41, since
  there is no index for October 2025.

- [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  therefore measures the accuracy of a nowcast made at the same point in
  the quarter.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  no longer says that a complete first quarter of daily data has fewer
  observations than usual because it has 90 days and others have 92.

- `nc_align(months = )` keeps a quarterly indicator that is dated at the
  end of the quarter. With `months = 2` it dropped every value of it,
  without a message.

- `nc_backtest(window = "rolling")` starts once the window is full.
  **Results change** when `start` is below `window_size`, as it is by
  default: the first 10 windows were then expanding ones, and the error
  mixed the two. The paper’s figures are not affected.

- [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  leaves out periods whose equation has fewer than two spare rows, as
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  does. The first interval could be `NaN`.

### Real time

- The title of the package said “Real-Time Evaluation”.
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  uses one table of data for every date, so it cannot do that, and the
  title now says “Pseudo-Real-Time Evaluation”. The paper has a
  real-time comparison for US GDP: scored against the first release, the
  four-indicator equation does no better outside 2020 than the average
  growth so far.

### Bug fixes

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  and
  [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md)
  stop when an indicator has two rows for one date. **Results change**:
  both rows went into the average, without a message.

- `target ~ .` works in
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  and
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md),
  for every indicator in the data. It stopped with an error about a
  missing `data` argument.

- [`update()`](https://rdrr.io/r/stats/update.html) works on the `lm`
  model in the result.

The rest came from an audit of every exported function against
independent calculations. Coefficients, prediction intervals and
backtest metrics were correct for the rows and terms used; the faults
were mostly in which rows and terms those were.

- `nc_backtest(window = "rolling")` fits each equation to `window_size`
  quarters. **Results change**: with a lag of the target it used one
  fewer, because the lag was worked out inside the window.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  checks for errors that are correlated over time with a Breusch-Godfrey
  test. The old check, a Durbin-Watson statistic, is not valid with a
  lag of the target, which is the default. The p-value is in
  `details$bg_p_value`.

- `rlang` is now installed with the package. On a computer without it,
  every error message was replaced by “there is no package called
  ‘rlang’”.

- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) accepts
  `main`, `xlab`, `ylab`, `xlim` and `ylim`, which gave an error.
  Printed and plotted intervals are called prediction intervals.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md),
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  and
  [`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md)
  stop with a clear message for a column that does not exist, duplicated
  dates, a `newdata` with more than one row, and too few periods.

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  keeps the periods after the last target that have indicator data, with
  `NA` for the target, and
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  nowcasts the first of them that has the data it needs. **Results
  change**: the current quarter was dropped, so the “nowcast” was the
  fitted value for the last published quarter. With US GDP to 2025 Q4,
  and the monthly growth of payrolls and industrial production to March
  2026, the result was 0.130 for 2025 Q4 and is now 0.597 for 2026 Q1.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  says which period the nowcast is for. If no later period has its data,
  it uses the last complete row, as the help says, and notes that this
  is a fitted value. It used to return `NA` when an indicator was
  missing from the last row or the target was two quarters behind.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  and
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  keep every term of a formula longer than about 60 characters.
  **Results change**: with an autoregressive term, the default, all
  terms after the first line were dropped, without a message.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  sorts by date, and
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  and
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  match target lags by date. **Results change** for rows that are not in
  date order or have a period missing: newest-first rows used leads as
  lags and nowcast the oldest period, and the row after a gap got a
  two-period lag. Rows that share a date now stop. In the same way,
  [`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md)
  gives `NA`, with a message, for a difference across a missing period.

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  aggregates to the frequency of an annual target. **Results change**:
  only the first quarter of each year was used, so monthly values 1 to
  12 gave 2 and now give 6.5. The default for `freq_ratio` is 3 for a
  quarterly target, as before, and 12 for an annual one. A target that
  is neither, or that has two rows for one period, now stops.

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  no longer calls every quarter partial when an indicator is already
  quarterly. Its help now says to average the levels of an indicator
  before taking growth rates. The mean of three monthly growth rates
  measures the change between the last months of two quarters, not
  between their averages: for US retail sales in 2020 Q2 it is +3.4%,
  where average sales fell 7.0%.

- [`nc_ragged_edge()`](https://charlescoverdale.github.io/nowcast/reference/nc_ragged_edge.md)
  and the `availability` table report the last month with a value, from
  the series as supplied. They showed the last aligned quarter for every
  series, or counted dates whose value was missing. For aligned data,
  `n_missing` now counts missing months for an indicator.

- [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  and
  [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md)
  return `NA` for a period with no data, whatever the function, and sort
  by date first. **Results change**: `sum` gave 0 for an empty quarter,
  and end-of-period values depended on row order.
  [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md)
  now reports partial periods, as
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  does.

- `newdata` without a date is labelled as the period after the last
  published target, which is what its lags already assumed. With a date,
  it gets the lags for that date.

- [`predict()`](https://rdrr.io/r/stats/predict.html) works on a default
  model, by filling in the target lags. It stopped with “object ‘.ar_1’
  not found”.

- [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  accepts text and factor predictors, such as quarter dummies.

- [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  leaves out periods with no published target, which had an `NA` error.
  [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md)
  leaves out pairs with a missing error, where it used to stop.

- [`nc_evaluate()`](https://charlescoverdale.github.io/nowcast/reference/nc_evaluate.md)
  no longer drops infinite forecasts, so they give an infinite RMSE. It
  says how many missing pairs it leaves out.

- [`summary()`](https://rdrr.io/r/base/summary.html) prints column names
  that contain braces as written, rather than running them as code.

- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for a nowcast
  widens the time axis to include the nowcast period.

- `alpha`, `ar_order`, `h`, `start` and `window_size` are checked, and
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  stops for a method other than `"bridge"`. Text dates and empty tables
  stop with a clear message in
  [`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md),
  [`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md)
  and
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md).

- README: the Diebold-Mariano example compares non-nested models, and
  the description of the variance matches the default.

### Other changes

- README: links to the corrected working paper. The April 2026 version
  was withdrawn on 5 December 2026.

- [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md)
  now uses the equal-weight long-run variance of Diebold and Mariano
  (1995), the estimator the Harvey, Leybourne and Newbold (1997)
  correction is derived for. It previously used Bartlett weights with
  the HLN correction, so for `h > 1` it disagreed with
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html).
  It now matches
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  to numerical precision. Results at `h = 1` are unchanged. A new
  `varestimator` argument selects `"bartlett"` weights. If the
  equal-weight variance is negative, the function warns and falls back
  to Bartlett weights
  ([`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  falls back to `h = 1`). The result gains a `varestimator` element.

- [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md)
  documentation notes that the test assumes non-nested models (Clark and
  West 2007).

- `forecast` added to Suggests for the cross-check tests.

### Corrected claims about sources

- The README and the help for
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  no longer say that bridge equations are the most widely used method or
  the standard one at most central banks. Banbura et al. (2013) call
  them traditional tools used in policy institutions, and that is what
  the help now says.

## nowcast 0.1.1

CRAN release: 2026-12-12

- The nowcast print method showed the interval level as a quoted string
  (`"95%" CI`); it prints as `95% CI` again.

## nowcast 0.1.0

CRAN release: 2026-03-25

- Initial CRAN release.
- Bridge equation nowcasting via
  [`nc_bridge()`](https://charlescoverdale.github.io/nowcast/reference/nc_bridge.md)
  with optional AR terms.
- Mixed-frequency alignment via
  [`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
  with ragged-edge diagnostics.
- Temporal aggregation
  ([`nc_aggregate()`](https://charlescoverdale.github.io/nowcast/reference/nc_aggregate.md))
  and stationarity transforms
  ([`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md)).
- Pseudo-real-time backtesting via
  [`nc_backtest()`](https://charlescoverdale.github.io/nowcast/reference/nc_backtest.md)
  with expanding or rolling windows.
- Diebold-Mariano test
  ([`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md))
  with Harvey-Leybourne-Newbold (1997) finite-sample correction.
- Evaluation metrics
  ([`nc_evaluate()`](https://charlescoverdale.github.io/nowcast/reference/nc_evaluate.md)):
  RMSE, MAE, and bias.
- S3 methods: [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), and
  [`predict()`](https://rdrr.io/r/stats/predict.html) for all core
  objects.
