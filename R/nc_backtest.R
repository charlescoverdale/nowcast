#' Pseudo-Real-Time Backtesting
#'
#' Evaluate a nowcasting method by simulating its real-time performance on
#' final revised data. At each evaluation step, the model is estimated using
#' only data from periods 1 to *i*-1 (expanding window) or a rolling window
#' ending at *i*-1, then used to produce a nowcast for period *i*. The
#' nowcast is compared against the actual value at period *i*.
#'
#' With data from [nc_align()], each past quarter is nowcast from the same months
#' (or days) as the current one, so the errors are those to expect at this point in the
#' quarter. Use the `months` argument of [nc_align()] to measure accuracy at
#' other points.
#'
#' This is a **pseudo-real-time** exercise: it uses final revised data
#' throughout, not the data that would have been available at each point
#' in time (vintage data). As noted by Banbura et al. (2013, ECB WP 1564),
#' data revisions can be material for some variables, so results may
#' overstate true real-time accuracy. A real-time evaluation needs a new table
#' for each date. This function takes one, so for that call [nc_align()] and
#' [nc_bridge()] once for each date, with the figures published by then
#' (`paper/real_time.R` in the GitHub repository is an example).
#'
#' Prediction intervals are computed using the full prediction standard
#' error from `predict.lm(..., interval = "prediction")`, accounting for
#' both residual variance and coefficient estimation uncertainty.
#'
#' Periods whose target is not yet published cannot be evaluated and are left
#' out of the results. So are periods without an indicator or a lag of the
#' target. Lags are matched by date, so the period after a missing row has no
#' first lag. Messages say how many periods are left out.
#'
#' @param formula A formula for the bridge equation, as in [nc_bridge()].
#' @param data A data frame (or `nc_dataset`) with a `date` column.
#' @param method Character. Currently only `"bridge"` is supported.
#' @param ar_order Integer. Number of autoregressive lags of the target to
#'   include (default 1). Set to 0 for a static bridge equation.
#' @param start Integer. Number of rows before the first period that is
#'   evaluated (default 10). With a rolling window it is at least `window_size`.
#' @param window Character. `"expanding"` (default) or `"rolling"`.
#' @param window_size Integer. Number of rows in the rolling window (ignored if
#'   `window = "expanding"`).
#' @param alpha Numeric. Significance level for prediction intervals
#'   (default 0.05).
#'
#' @return A `nowcast_backtest` object with components:
#' \describe{
#'   \item{results}{A data frame with columns `date`, `nowcast`, `actual`,
#'     `error`, `ci_lower`, `ci_upper`.}
#'   \item{actuals}{The actual values used for evaluation.}
#'   \item{method}{The method used.}
#'   \item{window_type}{`"expanding"` or `"rolling"`.}
#'   \item{metrics}{A data frame with RMSE, MAE, and bias.}
#' }
#'
#' @export
#' @examples
#' \donttest{
#' set.seed(42)
#' n <- 30
#' d <- data.frame(
#'   date = seq(as.Date("2015-01-01"), by = "quarter", length.out = n),
#'   gdp = cumsum(rnorm(n, 0.5, 0.3)),
#'   ind1 = cumsum(rnorm(n, 0.4, 0.2))
#' )
#' bt <- nc_backtest(gdp ~ ind1, data = d, start = 15)
#' bt
#' }
nc_backtest <- function(formula, data, method = "bridge", ar_order = 1L,
                        start = 10L, window = c("expanding", "rolling"),
                        window_size = 20L, alpha = 0.05) {
  window <- match.arg(window)
  method <- match.arg(method, "bridge")
  target_name <- target_of(formula)
  validate_alpha(alpha)
  validate_whole(ar_order, "ar_order")
  validate_whole(start, "start", min = 1)
  if (window == "rolling") validate_whole(window_size, "window_size", min = 1)

  if (inherits(data, "nc_dataset")) {
    data <- data$data
  }
  validate_data_frame(data, "data")

  if (!"date" %in% names(data)) {
    cli_abort("{.arg data} must have a {.field date} column.")
  }

  validate_has_rows(data, "data")

  dates <- as_period_dates(data$date, "data$date")
  data <- data[order(dates), , drop = FALSE]
  dates <- sort(dates)
  if (ar_order > 0) validate_unique_dates(dates)
  index <- period_index(dates)
  validate_columns(formula, data)
  formula <- expand_dot(formula, data, target_name)
  n <- nrow(data)

  # With fewer rows than that before it, a window is not yet a rolling one
  if (window == "rolling" && start < window_size) {
    if (!missing(start)) {
      cli_inform("The rolling window needs {window_size} rows, so {.arg start} is {window_size} and not {start}.")
    }
    start <- window_size
  }
  if (start >= n) {
    cli_abort(if (window == "rolling" && start == window_size) {
      "{.arg window_size} must be less than the number of rows in {.arg data}."
    } else {
      "{.arg start} must be less than the number of rows in {.arg data}."
    })
  }

  results <- vector("list", n - start)
  k <- 0L
  ar_names <- ar_columns(ar_order)
  work_formula <- add_ar_terms(formula, ar_names)
  fit_data <- data[, setdiff(names(data), "date"), drop = FALSE]
  for (lag in seq_along(ar_names)) {
    fit_data[[ar_names[lag]]] <- lag_by_period(data[[target_name]], index, lag)
  }
  all_vars <- all.vars(work_formula)
  complete <- stats::complete.cases(fit_data[, all_vars, drop = FALSE])

  for (i in (start + 1):n) {
    # Nothing to compare the nowcast with
    if (is.na(data[[target_name]][i])) next

    # Determine training window: periods 1 to i-1
    if (window == "expanding") {
      idx <- seq_len(i - 1)
    } else {
      idx <- max(1L, i - window_size):(i - 1)
    }

    train <- fit_data[idx[complete[idx]], , drop = FALSE]
    if (nrow(train) < length(all_vars) + 1) next

    # Lacks an indicator or a lag of the target
    if (!complete[i]) next
    newdata_row <- fit_data[i, , drop = FALSE]

    fit <- tryCatch(
      stats::lm(work_formula, data = train),
      error = function(e) NULL
    )
    # nc_bridge() asks for as many: with fewer spare rows an interval means nothing
    if (is.null(fit) || fit$df.residual < 2) next

    pred <- tryCatch(
      stats::predict(fit, newdata = newdata_row,
                     interval = "prediction", level = 1 - alpha),
      error = function(e) NULL
    )
    if (is.null(pred)) next

    nc_val <- as.numeric(pred[, "fit"])
    actual_val <- data[[target_name]][i]

    k <- k + 1L
    results[[k]] <- data.frame(
      date = data$date[i],
      nowcast = nc_val,
      actual = actual_val,
      error = nc_val - actual_val,
      ci_lower = as.numeric(pred[, "lwr"]),
      ci_upper = as.numeric(pred[, "upr"])
    )
  }

  unpublished <- sum(is.na(data[[target_name]][(start + 1):n]))
  if (unpublished > 0) {
    cli_inform("Left out {unpublished} period{?s} with no published target.")
  }

  if (k == 0) {
    cli_abort(c(
      "No period could be evaluated.",
      "i" = "Each needs its indicators and lags, and at least {length(all_vars) + 1} complete periods before it."
    ))
  }
  skipped <- n - start - unpublished - k
  if (skipped > 0) {
    cli_inform("Left out {skipped} period{?s} without all indicators and lags, or with too few periods before {?it/them}.")
  }

  results_df <- do.call(rbind, results[seq_len(k)])
  rownames(results_df) <- NULL

  metrics <- nc_evaluate(results_df$nowcast, results_df$actual)

  new_nowcast_backtest(
    results = results_df,
    actuals = results_df$actual,
    method = method,
    window_type = window,
    metrics = metrics
  )
}
