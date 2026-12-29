#' Bridge Equation Nowcast
#'
#' Estimate a bridge equation via OLS and produce a nowcast for the current
#' or specified period. Bridge equations translate higher-frequency indicators
#' (e.g. monthly) into estimates of a lower-frequency target (e.g. quarterly
#' GDP). They are a traditional nowcasting tool in policy institutions
#' (Banbura et al. 2013). An autoregressive term for the target variable can
#' be included via the `ar_order` argument.
#'
#' Without `newdata`, the nowcast is for the first period after the last
#' published target for which all indicators and target lags are available, and
#' a message names it. This is what [nc_align()] prepares: it keeps the periods
#' after the last target with `NA` for the target. If there is no such period,
#' the last row with all indicators and lags is used instead. Its target is
#' already published, so the result is a fitted value and not a nowcast, and a
#' message says so.
#'
#' Rows are sorted by `date` and target lags are matched by date. The period
#' after a missing row therefore has no first lag, and is left out of the fit.
#' Daily and other data spaced less than a week apart are lagged by row.
#'
#' Prediction intervals are computed using the full prediction standard error,
#' which accounts for both residual variance and estimation uncertainty in the
#' coefficients, evaluated against a *t* distribution with appropriate degrees
#' of freedom.
#'
#' The interval assumes errors of constant variance that are not correlated over
#' time. A Breusch-Godfrey test at one lag checks the second part, and a message
#' says when it finds correlation at the 5 percent level. More lags of the
#' target (`ar_order`) often remove it. The p-value is in `details$bg_p_value`.
#'
#' The interval also assumes that the indicators were measured in the same way in
#' every period. [nc_align()] sees to that when the current quarter is not over.
#' A message says when the period being nowcast has fewer observations than the
#' others.
#'
#' @param formula A formula with the target variable on the left-hand side
#'   and indicator variables on the right (e.g. `target ~ ind1 + ind2`), or
#'   `target ~ .` for every indicator in `data`. The left-hand side is the name
#'   of a column: transform the target beforehand. To use an indicator with a
#'   lag, add it to `data` as a column of its own: `lag(ind1)` in a formula is
#'   the same as `ind1`, because R's `lag()` shifts time series objects only.
#' @param data A data frame (or `nc_dataset`) containing the variables in
#'   `formula` plus a `date` column.
#' @param newdata A one-row data frame with indicator values for the nowcast
#'   period. Without a `date` column it is taken to be for the period after the
#'   last published target. If `NULL`, the period is chosen from `data` as
#'   described above.
#' @param ar_order Integer. Number of autoregressive lags of the target to
#'   include (default 1). Set to 0 for a static bridge equation with no
#'   AR terms.
#' @param alpha Numeric. Significance level for prediction intervals
#'   (default 0.05).
#'
#' @return A `nowcast_result` object. `target_period` is the period of the
#'   nowcast.
#'
#' @references
#' Baffigi, A., Golinelli, R. and Parigi, G. (2004). Bridge models to
#' forecast the euro area GDP. *International Journal of Forecasting*,
#' 20(3), 447--460.
#'
#' Banbura, M., Giannone, D., Modugno, M. and Reichlin, L. (2013).
#' Now-casting and the real-time data flow. ECB Working Paper 1564.
#'
#' @export
#' @examples
#' \donttest{
#' # Synthetic example
#' set.seed(42)
#' d <- data.frame(
#'   date = as.Date(paste0(2015:2024, "-01-01")),
#'   gdp = cumsum(rnorm(10, 0.5, 0.3)),
#'   ind1 = cumsum(rnorm(10, 0.4, 0.2)),
#'   ind2 = cumsum(rnorm(10, 0.3, 0.4))
#' )
#' d$gdp[10] <- NA # 2024 is not yet published
#' nc_bridge(gdp ~ ind1 + ind2, data = d)
#' }
nc_bridge <- function(formula, data, newdata = NULL, ar_order = 1L,
                      alpha = 0.05) {
  target_name <- target_of(formula)

  # Extract data from nc_dataset
  if (inherits(data, "nc_dataset")) {
    data <- data$data
  }
  validate_data_frame(data, "data")
  validate_has_rows(data, "data")
  validate_alpha(alpha)
  validate_whole(ar_order, "ar_order")
  if (!is.null(newdata)) {
    validate_data_frame(newdata, "newdata")
    if (nrow(newdata) != 1) {
      cli_abort(c(
        "{.arg newdata} must have one row.",
        "i" = "Use {.fn predict} on the result for several."
      ))
    }
  }
  validate_columns(formula, data)
  formula <- expand_dot(formula, data, target_name)

  # Sort by date, so that lags and the last row mean what they say
  has_dates <- "date" %in% names(data)
  if (has_dates) {
    dates <- as_period_dates(data$date, "data$date")
    data <- data[order(dates), , drop = FALSE]
    dates <- sort(dates)
    if (ar_order > 0) validate_unique_dates(dates)
    index <- period_index(dates)
  } else {
    dates <- index <- seq_len(nrow(data))
  }

  # Add AR lags if requested
  fit_data <- data[, setdiff(names(data), "date"), drop = FALSE]
  target <- fit_data[[target_name]]
  ar_names <- ar_columns(ar_order)
  for (lag in seq_along(ar_names)) {
    fit_data[[ar_names[lag]]] <- lag_by_period(target, index, lag)
  }
  formula <- add_ar_terms(formula, ar_names)

  # Check for zero-variance columns among predictors. Text and factors have no
  # variance; lm() stops if they hold a single value.
  pred_vars <- all.vars(formula[[3]])
  for (pv in pred_vars) {
    if (pv %in% names(fit_data) && is.numeric(fit_data[[pv]]) &&
        isTRUE(stats::var(fit_data[[pv]], na.rm = TRUE) < .Machine$double.eps)) {
      cli_abort("Predictor {.field {pv}} has zero variance.")
    }
  }

  # Fit model on complete cases
  cc <- stats::complete.cases(fit_data[, all.vars(formula), drop = FALSE])
  needed <- length(attr(stats::terms(formula, data = fit_data), "term.labels")) + 2
  if (sum(cc) <= needed) {
    cli_abort(c(
      "Too few periods to fit the equation.",
      "x" = "{sum(cc)} {?has/have} the target, every indicator and every lag. It needs more than {needed}."
    ))
  }
  train <- fit_data[cc, , drop = FALSE]
  fit <- tryCatch(
    stats::lm(formula, data = train),
    error = function(e) {
      cli_abort(c(
        "Model fitting failed.",
        "i" = "Check for multicollinearity or insufficient data.",
        "x" = "{conditionMessage(e)}"
      ))
    }
  )

  # `train` exists only in here. The environment of the formula takes its columns
  # along, so that update() on the model finds them.
  model_formula <- formula
  environment(model_formula) <- list2env(train, parent = environment(formula))
  attr(fit$terms, ".Environment") <- environment(model_formula)
  fit$call <- call("lm", formula = model_formula)

  if (fit$df.residual < 1) {
    cli_abort("Too few periods to fit the equation: {sum(cc)} for {length(stats::coef(fit))} coefficients.")
  }

  # Warn if any coefficients are NA (rank-deficient)
  if (any(is.na(stats::coef(fit)))) {
    cli_warn("Some coefficients are {.val NA} -- possible multicollinearity.")
  }

  # Fitted values and residuals
  fitted_df <- data.frame(
    date = dates[cc],
    actual = fit_data[[target_name]][cc],
    fitted = as.numeric(stats::fitted(fit))
  )
  fitted_df$residual <- fitted_df$actual - fitted_df$fitted

  # Nowcast with proper prediction intervals
  last <- last_published(target)
  history <- data.frame(date = dates, value = target, index = index)
  if (is.null(newdata)) {
    ready <- which(rowSums(is.na(fit_data[, pred_vars, drop = FALSE])) == 0)
    row <- choose_period(ready, last, dates)
    newdata <- fit_data[row, , drop = FALSE]
    target_period <- dates[row]
    report_fewer_months(data, pred_vars, row, cc)
  } else {
    newdata <- add_ar_lags(newdata, history, ar_order)
    lacking <- Filter(function(v) anyNA(newdata[[v]]), setdiff(pred_vars, ar_names))
    if (length(lacking) > 0) {
      cli_warn("{.arg newdata} has no value for {.field {lacking}}, so the nowcast is NA.")
    }
    target_period <- if ("date" %in% names(newdata)) {
      newdata$date[1]
    } else if (!has_dates) {
      max(dates)
    } else if (last < length(dates) && index[last + 1] == index[last] + 1) {
      dates[last + 1]
    } else {
      next_period(dates[last], dates)
    }
  }
  pred <- stats::predict(fit, newdata = newdata,
                         interval = "prediction", level = 1 - alpha)

  nc_val <- as.numeric(pred[, "fit"])
  ci_lower <- as.numeric(pred[, "lwr"])
  ci_upper <- as.numeric(pred[, "upr"])

  # SE from prediction interval width (back out from t-quantile)
  df_resid <- fit$df.residual
  t_crit <- stats::qt(1 - alpha / 2, df = df_resid)
  se <- (ci_upper - ci_lower) / (2 * t_crit)

  # Coefficients for details
  coefs <- as.data.frame(summary(fit)$coefficients)
  names(coefs) <- c("estimate", "std_error", "t_value", "p_value")

  # Correlation of the residuals over time
  resids <- stats::residuals(fit)
  dw_stat <- sum(diff(resids)^2) / sum(resids^2)
  bg_p_value <- breusch_godfrey(fit)
  if (isTRUE(bg_p_value < 0.05)) {
    cli_inform(c(
      "!" = "The errors are correlated over time (Breusch-Godfrey p = {format.pval(bg_p_value, digits = 2, eps = 0.001)}).",
      "i" = "The interval may be too narrow or too wide. Try a larger {.arg ar_order}."
    ))
  }

  new_nowcast_result(
    nowcast = nc_val,
    se = se,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    method = "bridge",
    target_period = as.Date(target_period, origin = "1970-01-01"),
    fitted_values = fitted_df,
    model = fit,
    details = list(
      coefficients = coefs,
      r_squared = summary(fit)$r.squared,
      adj_r_squared = summary(fit)$adj.r.squared,
      aic = stats::AIC(fit),
      bic = stats::BIC(fit),
      dw_stat = dw_stat,
      bg_p_value = bg_p_value,
      n_obs = sum(cc),
      ar_order = ar_order,
      target_history = history,
      formula = formula
    ),
    alpha = alpha
  )
}

# Name of the column on the left-hand side of a formula
target_of <- function(formula) {
  if (!inherits(formula, "formula")) {
    cli_abort("{.arg formula} must be a formula.")
  }
  if (length(formula) < 3) {
    cli_abort("{.arg formula} must be two-sided (e.g. {.code y ~ x}).")
  }
  if (!is.name(formula[[2]])) {
    cli_abort(c(
      "The left-hand side of {.arg formula} must be the name of a column.",
      "i" = "Transform the target first, for example with {.fn nc_transform}."
    ))
  }
  as.character(formula[[2]])
}

validate_columns <- function(formula, data) {
  absent <- setdiff(all.vars(formula), c(names(data), "."))
  if (length(absent) > 0) {
    cli_abort("{.arg data} has no column {.field {absent}}.")
  }
}

# Breusch-Godfrey test at one lag. Unlike Durbin-Watson, it allows for lags of
# the target among the regressors.
breusch_godfrey <- function(fit) {
  e <- stats::residuals(fit)
  x <- stats::model.matrix(fit)
  aux <- stats::lm.fit(cbind(x, c(0, e[-length(e)])), e)
  r_squared <- 1 - sum(aux$residuals^2) / sum(e^2)
  stats::pchisq(length(e) * r_squared, df = 1, lower.tail = FALSE)
}

# Say when an indicator has fewer observations in the period being nowcast than
# in the periods the equation was fitted to. Monthly counts are all the same
# apart from gaps. Counts of days and weeks differ a little from one quarter to the
# next (90 to 92 days), so compare with the low end of the range, less 5 per cent.
report_fewer_months <- function(data, pred_vars, row, fitted_rows) {
  fewer <- Filter(function(v) {
    count <- data[[paste0(v, "_n_months")]]
    if (is.null(count)) return(FALSE)
    usual <- stats::quantile(count[fitted_rows], 0.1, type = 1, na.rm = TRUE)
    isTRUE(count[row] < 0.95 * usual)
  }, pred_vars)
  if (length(fewer) > 0) {
    cli_inform(c(
      "!" = "{.field {fewer}} {?has/have} fewer observations in this period than in the periods the equation was fitted to.",
      "i" = "The interval is too narrow. Fill in the missing observations, or set {.arg months} in {.fn nc_align} to what this period has."
    ))
  }
}

# Choose the row to nowcast: the first after the last published target with
# all its data, or failing that the last row that has it
choose_period <- function(ready, last, dates) {
  label <- function(i) {
    if (inherits(dates, "Date")) format(dates[i]) else paste("row", i)
  }
  later <- ready[ready > last]
  if (length(later) > 0) {
    row <- later[1]
    cli_inform(c(
      "i" = "Nowcast for {label(row)}. The last published target is {label(last)}."
    ))
    return(row)
  }

  row <- max(ready)
  reason <- if (last == length(dates)) {
    "is in the data"
  } else {
    "has all its indicators and target lags"
  }
  cli_inform(c(
    "!" = "No period after the last published target ({label(last)}) {reason}.",
    "i" = "Using the last complete row, {label(row)}. This is a fitted value, not a nowcast."
  ))
  row
}
