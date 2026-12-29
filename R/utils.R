# Internal validation and date utilities

validate_date <- function(x, arg = "x") {
  if (!inherits(x, "Date")) {
    cli_abort("{.arg {arg}} must be a {.cls Date} vector.")
  }
}

validate_numeric <- function(x, arg = "x") {
  if (!is.numeric(x)) {
    cli_abort("{.arg {arg}} must be numeric.")
  }
}

validate_data_frame <- function(x, arg = "data") {
  if (!is.data.frame(x)) {
    cli_abort("{.arg {arg}} must be a data frame.")
  }
}

validate_has_rows <- function(x, arg = "data") {
  if (nrow(x) == 0) {
    cli_abort("{.arg {arg}} has no rows.")
  }
}

# Two values for one date are more likely a pasting error than data
validate_one_row_per_date <- function(dates, arg) {
  dates <- dates[!is.na(dates)]
  repeated <- unique(dates[duplicated(dates)])
  if (length(repeated) > 0) {
    cli_abort(c(
      "{.arg {arg}} has more than one row for the same date.",
      "x" = "Repeated: {format(repeated)}."
    ))
  }
}

validate_alpha <- function(alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) ||
      alpha <= 0 || alpha >= 1) {
    cli_abort("{.arg alpha} must be a single number between 0 and 1.")
  }
}

validate_whole <- function(x, arg, min = 0) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < min || x %% 1 != 0) {
    cli_abort("{.arg {arg}} must be a whole number of at least {min}.")
  }
}

# Detect frequency from a sorted date vector
detect_frequency <- function(dates) {
  if (length(dates) < 2) return("unknown")
  diffs <- as.numeric(diff(sort(dates)))
  med_diff <- stats::median(diffs)
  if (med_diff <= 7) return("daily")
  if (med_diff <= 35) return("monthly")
  if (med_diff <= 100) return("quarterly")
  if (med_diff <= 200) return("semi-annual")
  return("annual")
}

# Observations of a series in a full target period of `months` months
obs_per_period <- function(freq, months) {
  every <- switch(freq, quarterly = 3L, `semi-annual` = 6L, annual = 12L, 1L)
  max(1L, months %/% every)
}

# Whether a series usually has more than one value a month: daily, weekly or
# fortnightly data. Months are never less than 28 days apart.
is_more_than_monthly <- function(dates) {
  length(dates) > 1 && usual_step(sort(dates)) < 28
}

# Whether a daily or weekly series has no more values due in the month of `last`:
# none of the days left falls on a weekday that the series has values for. A
# holiday at the end of the month counts as a value still due, which costs a few
# days of data and nothing else.
month_is_over <- function(last, dates) {
  end <- seq(as.Date(format(last, "%Y-%m-01")), by = "month", length.out = 2)[2] - 1
  left <- last + seq_len(as.numeric(end - last))
  !any(format(left, "%u") %in% format(dates, "%u"))
}

# Days of each period to use, given the day of the last value in the current one.
# For daily data it is that day. Any 7k days in a row hold exactly k weekly values,
# so a weekly series is cut at a whole number of weeks. Cut at the day itself, some
# periods would have a week less than the current one, and in the first week most
# would have nothing.
day_cutoff <- function(day, dates) {
  step <- usual_step(sort(dates))
  if (step %% 7 == 0) step * ceiling(day / step) else day
}

# For each period, the number of its months in which a series has a value
months_with_data <- function(dates, period, has_value) {
  tapply(ifelse(has_value, month_number(dates), NA), format(period),
         function(m) length(unique(m[!is.na(m)])))
}

month_number <- function(dates) {
  12L * as.integer(format(dates, "%Y")) + as.integer(format(dates, "%m"))
}

# Assign quarter dates (first day of quarter) from dates
to_quarter_date <- function(dates) {
  m <- as.integer(format(dates, "%m"))
  q <- (m - 1L) %/% 3L
  as.Date(paste0(format(dates, "%Y"), "-", sprintf("%02d", q * 3L + 1L), "-01"))
}

# Assign year dates from dates
to_year_date <- function(dates) {
  as.Date(paste0(format(dates, "%Y"), "-01-01"))
}

# Dates of a `date` column as Date, so that gaps between them can be measured
as_period_dates <- function(x, arg) {
  dates <- tryCatch(as.Date(x, origin = "1970-01-01"), error = function(e) NULL)
  if (is.null(dates) || anyNA(dates)) {
    cli_abort("{.arg {arg}} must hold dates, with none missing.")
  }
  dates
}

# A lag is ambiguous when two rows share a date
validate_unique_dates <- function(dates) {
  repeated <- unique(dates[duplicated(dates)])
  if (length(repeated) > 0) {
    cli_abort(c(
      "{.arg data} must have one row per period to build target lags.",
      "x" = "Repeated: {format(repeated)}."
    ))
  }
}

# Months in one period of a monthly, quarterly, semi-annual or annual series
months_in_period <- function(dates) {
  switch(detect_frequency(dates), monthly = 1, quarterly = 3,
         `semi-annual` = 6, annual = 12, NA)
}

# Number of the calendar period each date falls in, at the frequency of `like`.
# NULL if that has no calendar period, or two of its dates share one.
period_number <- function(dates, like = dates) {
  months <- months_in_period(like)
  if (is.na(months)) return(NULL)
  number <- function(d) (month_number(d) - 1) %/% months
  if (anyDuplicated(number(like))) return(NULL)
  number(dates)
}

# Usual number of days between sorted dates
usual_step <- function(dates) stats::median(as.numeric(diff(dates)))

# Position of each sorted date in its own regular sequence, so that a missing
# quarter leaves a gap. Rows of daily data count as consecutive: weekends and
# holidays are not gaps.
period_index <- function(dates) {
  number <- period_number(dates)
  if (!is.null(number)) return(number)
  step <- usual_step(dates)
  if (is.na(step) || step < 7) return(seq_along(dates))
  cumsum(c(1, pmax(1, round(as.numeric(diff(dates)) / step))))
}

# Position of new dates in the sequence of `dates`
index_of <- function(new, dates, index) {
  number <- period_number(new, dates)
  if (!is.null(number)) return(number)
  step <- usual_step(dates)
  vapply(seq_along(new), function(i) {
    gap <- as.numeric(new[i]) - as.numeric(dates)
    near <- which.min(abs(gap))
    if (is.na(step) || step < 7) index[near] + sign(gap[near])
    else index[near] + round(gap[near] / step)
  }, numeric(1))
}

# The period after `date`, keeping month-end dates at the end of the month
next_period <- function(date, dates) {
  months <- months_in_period(dates)
  if (is.na(months)) return(date + usual_step(dates))
  month_end <- format(date + 1, "%d") == "01"
  start <- if (month_end) date + 1 else date
  seq(start, by = paste(months, "months"), length.out = 2)[2] - month_end
}

# Values of `y` `lag` periods earlier, matched by period and not by row
lag_by_period <- function(y, index, lag, at = index) {
  y[match(at - lag, index)]
}

ar_columns <- function(ar_order) {
  if (ar_order > 0) paste0(".ar_", seq_len(ar_order)) else character(0)
}

# Replace the dot of `target ~ .` by the names of the indicators. The date and the
# columns of nc_align() that count observations are not indicators.
expand_dot <- function(formula, data, target_name) {
  if (!"." %in% all.vars(formula[[3]])) return(formula)
  counts <- intersect(names(data), paste0(names(data), "_n_months"))
  indicators <- setdiff(names(data), c("date", target_name, counts))
  if (length(indicators) == 0) {
    cli_abort("{.arg data} has no indicators for the {.code .} in {.arg formula}.")
  }
  stats::formula(stats::terms(
    formula, data = data[c(target_name, indicators)], simplify = TRUE
  ))
}

# update() keeps every term; deparse() splits long formulas into pieces
add_ar_terms <- function(formula, ar_names) {
  if (length(ar_names) == 0) return(formula)
  stats::update(formula, stats::reformulate(c(".", ar_names), response = "."))
}

# Fill in the target lags of new rows from the published target. Rows without
# a date stand for the period after the last published target.
add_ar_lags <- function(newdata, history, ar_order) {
  missing_lags <- setdiff(ar_columns(ar_order), names(newdata))
  if (length(missing_lags) == 0) return(newdata)
  if (is.null(history)) {
    cli_abort("{.arg newdata} must also hold the target lags {.field {missing_lags}}.")
  }
  at <- if ("date" %in% names(newdata) && inherits(history$date, "Date")) {
    index_of(as_period_dates(newdata$date, "newdata$date"),
             history$date, history$index)
  } else {
    rep(history$index[last_published(history$value)] + 1, nrow(newdata))
  }
  for (col in missing_lags) {
    lag <- as.integer(sub(".ar_", "", col, fixed = TRUE))
    newdata[[col]] <- lag_by_period(history$value, history$index, lag, at)
    if (anyNA(newdata[[col]])) {
      cli_warn(c(
        "The target {lag} period{?s} before the row in {.arg newdata} is not known, so the result is NA.",
        "i" = "Give it as {.field {col}} in {.arg newdata}, or use fewer lags."
      ))
    }
  }
  newdata
}

last_published <- function(y) max(which(!is.na(y)))

# Aggregate values by period. Dates are sorted first, so that end-of-period
# functions see the latest value last. Missing values are left out, and a period
# with no data is NA whatever `fun` returns for an empty set.
aggregate_periods <- function(date, value, period, fun) {
  ord <- order(date)
  agg <- stats::aggregate(
    value[ord], by = list(date = period[ord]),
    FUN = function(x) {
      x <- x[!is.na(x)]
      if (length(x) == 0) return(NA_real_)
      out <- fun(x)
      if (!is.numeric(out) || length(out) != 1) {
        cli_abort("The function that combines observations must return one number.")
      }
      as.numeric(out)
    }
  )
  names(agg) <- c("date", "value")
  agg
}

# Tell the user about periods with only part of their data
report_partial <- function(fun, message, detail) {
  if (identical(fun, sum)) {
    cli_warn(c(
      "!" = "{message}",
      "i" = "With {.code sum} aggregation, these totals are understated.",
      "i" = "{detail}"
    ))
  } else {
    cli_inform(c("i" = "{message}", "i" = "{detail}"))
  }
}

# Construct a nowcast_result object
new_nowcast_result <- function(nowcast, se = NA_real_, ci_lower = NA_real_,
                                ci_upper = NA_real_, method, target_period,
                                fitted_values = data.frame(),
                                model = NULL, details = list(),
                                alpha = 0.05) {
  structure(
    list(
      nowcast = nowcast,
      se = se,
      ci_lower = ci_lower,
      ci_upper = ci_upper,
      method = method,
      target_period = target_period,
      fitted_values = fitted_values,
      model = model,
      details = details,
      alpha = alpha
    ),
    class = "nowcast_result"
  )
}

# Construct an nc_dataset object
new_nc_dataset <- function(data, target_col, indicator_cols, target_freq,
                            indicator_freq, availability, months_used = NULL) {
  structure(
    list(
      data = data,
      target_col = target_col,
      indicator_cols = indicator_cols,
      target_freq = target_freq,
      indicator_freq = indicator_freq,
      availability = availability,
      months_used = months_used
    ),
    class = "nc_dataset"
  )
}

# Construct a nowcast_backtest object
new_nowcast_backtest <- function(results, actuals, method, window_type,
                                  metrics) {
  structure(
    list(
      results = results,
      actuals = actuals,
      method = method,
      window_type = window_type,
      metrics = metrics
    ),
    class = "nowcast_backtest"
  )
}
