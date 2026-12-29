#' Temporal Aggregation
#'
#' Aggregate a time series from a higher frequency to a lower frequency.
#' For example, convert monthly data to quarterly by taking the mean, sum,
#' or last observation.
#'
#' The default, [mean], suits rates and indices. For a total, use `fun = sum`.
#' For the last value of each period, use `fun = function(x) tail(x, 1)`.
#'
#' To prepare monthly indicators for a nowcast, give them to [nc_align()] as they
#' are: it allows for a quarter that is not over, and this function does not.
#' For the growth of a quarterly average, aggregate the levels first and then
#' use [nc_transform()]. The mean of monthly growth rates is something else; see
#' [nc_align()].
#'
#' Observations are sorted by date first. A period with no data is `NA`
#' whatever the function. For monthly or quarterly data, a message (a warning
#' with `fun = sum`) names the periods with only part of their observations.
#'
#' @param data A data frame with columns `date` (Date) and `value` (numeric), and
#'   one row for each date.
#' @param to Character. Target frequency: `"quarterly"` or `"annual"`.
#' @param fun Function that turns the observations of a period into one number
#'   (default [mean]).
#'
#' @return A data frame with columns `date` and `value` at the target frequency.
#'
#' @export
#' @examples
#' monthly <- data.frame(
#'   date = seq(as.Date("2020-01-01"), as.Date("2020-12-01"), by = "month"),
#'   value = rnorm(12)
#' )
#' nc_aggregate(monthly, to = "quarterly")
#' nc_aggregate(monthly, to = "annual", fun = sum)
nc_aggregate <- function(data, to = c("quarterly", "annual"),
                         fun = mean) {
  to <- match.arg(to)
  validate_data_frame(data, "data")
  if (!all(c("date", "value") %in% names(data))) {
    cli_abort("{.arg data} must have columns {.field date} and {.field value}.")
  }
  validate_has_rows(data, "data")
  validate_date(data$date, "data$date")
  validate_numeric(data$value, "data$value")
  validate_one_row_per_date(data$date, "data")

  period <- if (to == "quarterly") to_quarter_date(data$date) else to_year_date(data$date)

  # Observations a full period holds; NA where that is not fixed
  freq <- detect_frequency(data$date)
  full <- if (freq == "monthly") {
    if (to == "quarterly") 3L else 12L
  } else if (freq == "quarterly" && to == "annual") {
    4L
  } else {
    NA_integer_
  }
  n_obs <- tapply(!is.na(data$value), format(period), sum)
  partial <- names(n_obs)[!is.na(full) & n_obs > 0 & n_obs < full]
  if (length(partial) > 0) {
    report_partial(
      fun,
      paste0("Some periods have fewer than ", full, " ", freq,
             " observations (partial periods)."),
      paste0("Starting: ", cli::ansi_collapse(partial, trunc = 5), ".")
    )
  }

  aggregate_periods(data$date, data$value, period, fun)
}

#' Stationarity Transformations
#'
#' Apply common transformations to make a time series stationary. Supports
#' first differencing, log differencing (growth rates), and standardisation.
#'
#' For a data frame, differences are between consecutive periods. If a period
#' is missing from the rows, the next difference is `NA` and a message says so.
#'
#' @param data A data frame with columns `date` and `value`, or a numeric
#'   vector.
#' @param method Character. One of `"diff"` (first difference), `"log_diff"`
#'   (100 times the first difference of the logs, close to growth in per cent
#'   when growth is small), or `"standardize"` (zero mean, unit variance).
#'
#' @return A data frame with columns `date` and `value` (if input was a data
#'   frame), or a numeric vector (if input was numeric). The output is shorter
#'   by one observation for `"diff"` and `"log_diff"`.
#'
#' @export
#' @examples
#' df <- data.frame(
#'   date = seq(as.Date("2020-01-01"), as.Date("2020-06-01"), by = "month"),
#'   value = c(100, 102, 101, 105, 103, 108)
#' )
#' nc_transform(df, method = "diff")
#' nc_transform(df, method = "log_diff")
#' nc_transform(df, method = "standardize")
nc_transform <- function(data,
                         method = c("diff", "log_diff", "standardize")) {
  method <- match.arg(method)

  if (is.numeric(data) && !is.data.frame(data)) {
    return(.transform_vec(data, method))
  }

  validate_data_frame(data, "data")
  if (!all(c("date", "value") %in% names(data))) {
    cli_abort("{.arg data} must have columns {.field date} and {.field value}.")
  }

  validate_has_rows(data, "data")
  validate_date(data$date, "data$date")
  validate_numeric(data$value, "data$value")
  if (anyNA(data$date) || anyDuplicated(data$date)) {
    cli_abort("{.arg data} must have one row for each date, with no date missing.")
  }

  data <- data[order(data$date), ]
  vals <- .transform_vec(data$value, method)

  if (method %in% c("diff", "log_diff")) {
    # A difference across a missing period is not a one-period change
    if (nrow(data) > 1) {
      across_gap <- diff(period_index(data$date)) > 1
      if (any(across_gap)) {
        vals[across_gap] <- NA
        after_gap <- format(data$date[-1][across_gap])
        cli_inform(c(
          "i" = "Some periods are missing from {.arg data}, so the difference after each gap is NA.",
          "i" = "NA at: {cli::ansi_collapse(after_gap, trunc = 5)}."
        ))
      }
    }
    data.frame(date = data$date[-1], value = vals)
  } else {
    data.frame(date = data$date, value = vals)
  }
}

.transform_vec <- function(x, method) {
  if (method == "log_diff") {
    if (any(x <= 0, na.rm = TRUE)) {
      cli_abort("{.val log_diff} requires all values to be strictly positive.")
    }
  }
  if (method == "standardize") {
    s <- stats::sd(x, na.rm = TRUE)
    if (is.na(s) || s < .Machine$double.eps) {
      cli_abort("Cannot standardize: standard deviation is zero or NA.")
    }
  }
  switch(method,
    diff = diff(x),
    log_diff = diff(log(x)) * 100,
    standardize = (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
  )
}
