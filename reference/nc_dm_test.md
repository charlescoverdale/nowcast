# Diebold-Mariano Test for Equal Predictive Accuracy

Tests whether two sets of forecast errors have equal predictive
accuracy. Implements the modified test of Harvey, Leybourne, and Newbold
(1997), which applies a finite-sample correction to the original Diebold
and Mariano (1995) statistic and uses the *t* distribution rather than
the normal.

## Usage

``` r
nc_dm_test(
  e1,
  e2,
  alternative = c("two.sided", "less", "greater"),
  h = 1L,
  loss = c("squared", "absolute"),
  varestimator = c("acf", "bartlett")
)
```

## Arguments

- e1:

  Numeric vector. Forecast errors from model 1.

- e2:

  Numeric vector. Forecast errors from model 2 (same length).

- alternative:

  Character. `"two.sided"`, `"less"` (model 1 better), or `"greater"`
  (model 2 better).

- h:

  Integer. Forecast horizon (default 1). Sets the number of
  autocovariances in the variance estimate and the HLN correction.

- loss:

  Character. Loss function: `"squared"` or `"absolute"`.

- varestimator:

  Character. Long-run variance estimator: `"acf"` (default, equal
  weights, as in Diebold and Mariano 1995) or `"bartlett"` (Bartlett
  weights `1 - k/h`).

## Value

A list with components `statistic`, `p_value`, `alternative`, `method`,
`varestimator` (the estimator actually used), and `n` (the number of
pairs used).

## Details

The long-run variance of the loss differential sums its first `h - 1`
autocovariances with equal weight (`varestimator = "acf"`), as in
Diebold and Mariano (1995). The HLN correction is derived for this
estimator, and the result matches
[`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html).
The equal-weight sum can be negative in small samples. When it is, the
function warns and falls back to Bartlett weights, which cannot be
negative.
([`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
falls back to `h = 1` instead.) Set `varestimator = "bartlett"` to use
Bartlett weights throughout.

The test assumes the two forecasts come from non-nested models. For
nested models, such as a bridge equation against an autoregressive
benchmark it contains, the statistic is not asymptotically normal under
the null and the test is undersized; see Clark and West (2007).

Pairs where either error is missing, such as a period whose target is
not yet published, are left out and a message says how many.

## References

Diebold, F.X. and Mariano, R.S. (1995). Comparing predictive accuracy.
*Journal of Business & Economic Statistics*, 13(3), 253–263.
[doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599)

Clark, T.E. and West, K.D. (2007). Approximately normal tests for equal
predictive accuracy in nested models. *Journal of Econometrics*, 138(1),
291–311.
[doi:10.1016/j.jeconom.2006.05.023](https://doi.org/10.1016/j.jeconom.2006.05.023)

Harvey, D., Leybourne, S. and Newbold, P. (1997). Testing the equality
of prediction mean squared errors. *International Journal of
Forecasting*, 13(2), 281–291.
[doi:10.1016/S0169-2070(96)00719-4](https://doi.org/10.1016/S0169-2070%2896%2900719-4)

## Examples

``` r
# \donttest{
set.seed(1)
e1 <- rnorm(50, sd = 1)
e2 <- rnorm(50, sd = 1.5)
nc_dm_test(e1, e2)
#> $statistic
#> [1] -3.334762
#> 
#> $p_value
#> [1] 0.001633046
#> 
#> $alternative
#> [1] "two.sided"
#> 
#> $method
#> [1] "Diebold-Mariano (HLN)"
#> 
#> $varestimator
#> [1] "acf"
#> 
#> $n
#> [1] 50
#> 
# }
```
