# Changelog

## nowcast (development version)

- README: removed the link to the technical working paper, which was
  withdrawn from charlescoverdale.github.io on 5 December 2026 and now
  returns HTTP 404.

- [`nc_dm_test()`](https://charlescoverdale.github.io/nowcast/reference/nc_dm_test.md)
  now uses the equal-weight long-run variance of Diebold and Mariano
  (1995), the estimator the Harvey, Leybourne and Newbold (1997)
  correction is derived for. It previously used Bartlett weights with
  the HLN correction, so for `h > 1` it disagreed with
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  (for example -2.37 against -2.17 at `h = 3`). It now matches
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
