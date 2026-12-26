#' Evaluate Nowcast Accuracy
#'
#' Compute standard forecast evaluation metrics: root mean squared error
#' (RMSE), mean absolute error (MAE), and mean bias.
#'
#' Pairs with a missing value, such as a period whose target is not yet
#' published, are left out and a message says how many. Infinite values are
#' kept, so an infinite forecast gives an infinite RMSE.
#'
#' @param forecast Numeric vector of nowcast/forecast values.
#' @param actual Numeric vector of realised values (same length as `forecast`).
#'
#' @return A data frame with one row and columns `rmse`, `mae`, and `bias`.
#'
#' @export
#' @examples
#' nc_evaluate(c(1.0, 2.0, 3.0), c(1.1, 1.8, 3.2))
nc_evaluate <- function(forecast, actual) {
  validate_numeric(forecast, "forecast")
  validate_numeric(actual, "actual")
  if (length(forecast) != length(actual)) {
    cli_abort("{.arg forecast} and {.arg actual} must have the same length.")
  }

  valid <- !is.na(forecast) & !is.na(actual)
  if (sum(valid) == 0) {
    cli_abort("No forecast-actual pairs without missing values.")
  }
  if (!all(valid)) {
    cli_inform("Left out {sum(!valid)} pair{?s} with a missing value.")
  }
  forecast <- forecast[valid]
  actual <- actual[valid]

  errors <- forecast - actual
  data.frame(
    rmse = sqrt(mean(errors^2)),
    mae = mean(abs(errors)),
    bias = mean(errors)
  )
}

#' Diebold-Mariano Test for Equal Predictive Accuracy
#'
#' Tests whether two sets of forecast errors have equal predictive accuracy.
#' Implements the modified test of Harvey, Leybourne, and Newbold (1997),
#' which applies a finite-sample correction to the original Diebold and
#' Mariano (1995) statistic and uses the *t* distribution rather than the
#' normal.
#'
#' The long-run variance of the loss differential sums its first
#' `h - 1` autocovariances with equal weight (`varestimator = "acf"`),
#' as in Diebold and Mariano (1995). The HLN correction is derived for
#' this estimator, and the result matches `forecast::dm.test()`. The
#' equal-weight sum can be negative in small samples. When it is, the
#' function warns and falls back to Bartlett weights, which cannot be
#' negative. (`forecast::dm.test()` falls back to `h = 1` instead.) Set
#' `varestimator = "bartlett"` to use Bartlett weights throughout.
#'
#' The test assumes the two forecasts come from non-nested models. For
#' nested models, such as a bridge equation against an autoregressive
#' benchmark it contains, the statistic is not asymptotically normal
#' under the null and the test is undersized; see Clark and West (2007).
#'
#' Pairs where either error is missing, such as a period whose target is not
#' yet published, are left out and a message says how many.
#'
#' @param e1 Numeric vector. Forecast errors from model 1.
#' @param e2 Numeric vector. Forecast errors from model 2 (same length).
#' @param alternative Character. `"two.sided"`, `"less"` (model 1 better),
#'   or `"greater"` (model 2 better).
#' @param h Integer. Forecast horizon (default 1). Sets the number of
#'   autocovariances in the variance estimate and the HLN correction.
#' @param loss Character. Loss function: `"squared"` or `"absolute"`.
#' @param varestimator Character. Long-run variance estimator: `"acf"`
#'   (default, equal weights, as in Diebold and Mariano 1995) or
#'   `"bartlett"` (Bartlett weights `1 - k/h`).
#'
#' @return A list with components `statistic`, `p_value`, `alternative`,
#'   `method`, `varestimator` (the estimator actually used), and `n` (the
#'   number of pairs used).
#'
#' @references
#' Diebold, F.X. and Mariano, R.S. (1995). Comparing predictive accuracy.
#' *Journal of Business & Economic Statistics*, 13(3), 253--263.
#' \doi{10.1080/07350015.1995.10524599}
#'
#' Clark, T.E. and West, K.D. (2007). Approximately normal tests for
#' equal predictive accuracy in nested models. *Journal of
#' Econometrics*, 138(1), 291--311. \doi{10.1016/j.jeconom.2006.05.023}
#'
#' Harvey, D., Leybourne, S. and Newbold, P. (1997). Testing the equality
#' of prediction mean squared errors. *International Journal of Forecasting*,
#' 13(2), 281--291. \doi{10.1016/S0169-2070(96)00719-4}
#'
#' @export
#' @examples
#' \donttest{
#' set.seed(1)
#' e1 <- rnorm(50, sd = 1)
#' e2 <- rnorm(50, sd = 1.5)
#' nc_dm_test(e1, e2)
#' }
nc_dm_test <- function(e1, e2, alternative = c("two.sided", "less", "greater"),
                       h = 1L, loss = c("squared", "absolute"),
                       varestimator = c("acf", "bartlett")) {
  alternative <- match.arg(alternative)
  loss <- match.arg(loss)
  varestimator <- match.arg(varestimator)
  validate_numeric(e1, "e1")
  validate_numeric(e2, "e2")
  if (length(e1) != length(e2)) {
    cli_abort("{.arg e1} and {.arg e2} must have the same length.")
  }

  validate_whole(h, "h", min = 1)
  if (any(is.infinite(e1)) || any(is.infinite(e2))) {
    cli_abort("{.arg e1} and {.arg e2} must not hold infinite values.")
  }

  complete <- !is.na(e1) & !is.na(e2)
  n <- sum(complete)
  if (n < length(e1)) {
    cli_inform("Left out {length(e1) - n} pair{?s} with a missing value.")
  }
  if (h >= n) {
    cli_abort("{.arg h} must be less than the number of observations ({n}).")
  }

  # Loss differentials
  if (loss == "squared") {
    d <- e1^2 - e2^2
  } else {
    d <- abs(e1) - abs(e2)
  }

  d_bar <- mean(d, na.rm = TRUE)

  # Long-run variance of d from its first h - 1 autocovariances
  # (gamma[1] is the variance, gamma[k + 1] the lag-k autocovariance)
  # Missing pairs stay in place so that lags are not shortened across them
  acf_obj <- stats::acf(d, lag.max = h - 1L, type = "covariance",
                         plot = FALSE, na.action = stats::na.pass)
  gamma <- as.numeric(acf_obj$acf)
  lrv <- function(weights) {
    (gamma[1] + 2 * sum(weights * gamma[-1])) / n
  }

  if (h > 1) {
    w_acf <- rep(1, h - 1)
    w_bartlett <- 1 - seq_len(h - 1) / h
    var_d <- lrv(if (varestimator == "acf") w_acf else w_bartlett)
    if (var_d <= 0 && varestimator == "acf") {
      cli_warn(c(
        "Equal-weight long-run variance is non-positive.",
        "i" = "Falling back to Bartlett weights."
      ))
      varestimator <- "bartlett"
      var_d <- lrv(w_bartlett)
    }
  } else {
    var_d <- gamma[1] / n
  }

  if (var_d <= 0) {
    cli_warn("Estimated variance is non-positive; returning NA.")
    return(list(statistic = NA_real_, p_value = NA_real_,
                alternative = alternative, method = "Diebold-Mariano (HLN)",
                varestimator = varestimator, n = n))
  }

  dm_stat <- d_bar / sqrt(var_d)

  # Harvey-Leybourne-Newbold (1997) small-sample correction
  hln_factor <- sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  dm_stat <- dm_stat * hln_factor

  # Use t-distribution with n-1 degrees of freedom (HLN recommendation)
  p_val <- switch(alternative,
    two.sided = 2 * stats::pt(-abs(dm_stat), df = n - 1),
    less = stats::pt(dm_stat, df = n - 1),
    greater = stats::pt(-dm_stat, df = n - 1)
  )

  list(
    statistic = dm_stat,
    p_value = p_val,
    alternative = alternative,
    method = "Diebold-Mariano (HLN)",
    varestimator = varestimator,
    n = n
  )
}
