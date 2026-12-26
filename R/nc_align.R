#' Align Mixed-Frequency Time Series
#'
#' Merges a quarterly or annual target series with one or more higher-frequency
#' indicator series into a single aligned dataset. Indicators are aggregated to
#' the frequency of the target using the specified function (default: mean).
#'
#' Periods after the last one in `target` are kept when at least one indicator
#' has data for them, with `NA` for the target. These are the periods that
#' [nc_bridge()] can nowcast.
#'
#' The target must have one row per quarter or per year. An annual target is
#' matched to calendar years. A target with a single row is taken to be
#' quarterly.
#'
#' The default `agg_fun = mean` is appropriate for **flow variables** measured
#' as rates or indices (industrial production, CPI). For stock variables
#' (interest rates, exchange rates), pass
#' `agg_fun = function(x, ...) tail(x, 1)` to take end-of-period values. For flow variables in levels (total sales), use
#' `agg_fun = sum` -- but note that `sum` will understate the true quarterly
#' total for partial quarters at the ragged edge (a warning is emitted).
#' Observations are sorted by date first, and a period in which an indicator
#' has no data is `NA` whatever the function.
#'
#' Average the levels of an indicator **before** taking growth rates. GDP
#' growth compares one quarter's average level with the last, and the mean of
#' three monthly growth rates does not: it is a third of the change from the
#' last month of one quarter to the last month of the next. The two can differ
#' in sign when a series falls and recovers within a quarter. Use
#' [nc_aggregate()] on the levels, then [nc_transform()], and give the
#' resulting quarterly series to `nc_align()`, as in the second example.
#'
#' When a quarter has fewer than `freq_ratio` monthly observations (a partial
#' quarter at the ragged edge), the aggregation proceeds on the available
#' data and a message is emitted. The `n_months` column in the output data
#' frame records how many observations contributed to each quarterly value
#' for each indicator.
#'
#' @param target A data frame with columns `date` (Date) and `value` (numeric)
#'   containing the quarterly or annual target variable (e.g. GDP growth).
#' @param ... One or more data frames, each with columns `date` and `value`.
#'   Names are used as column names in the output; if unnamed, generic names
#'   are assigned.
#' @param freq_ratio Integer. The number of high-frequency observations per
#'   low-frequency period, used to detect partial periods. The default
#'   (`NULL`) follows the frequency of each indicator: for monthly data, 3 with
#'   a quarterly target and 12 with an annual one.
#' @param agg_fun Function used to aggregate indicators to the target frequency
#'   (default [mean]).
#'
#' @return An `nc_dataset` object — a list with components:
#' \describe{
#'   \item{data}{A data frame with `date` (first day of the quarter or year)
#'     plus columns for the target and each indicator.}
#'   \item{target_col}{Name of the target column.}
#'   \item{indicator_cols}{Character vector of indicator column names.}
#'   \item{target_freq}{Detected frequency of the target series.}
#'   \item{indicator_freq}{Detected frequency of the indicator series.}
#'   \item{availability}{A data frame summarising data availability per
#'     series, from the series as supplied. See [nc_ragged_edge()].}
#' }
#'
#' @export
#' @examples
#' # Create synthetic quarterly target and monthly indicators
#' target <- data.frame(
#'   date = seq(as.Date("2020-01-01"), by = "quarter", length.out = 16),
#'   value = rnorm(16, 0.5, 0.4)
#' )
#' ind1 <- data.frame(
#'   date = seq(as.Date("2020-01-01"), as.Date("2023-12-01"), by = "month"),
#'   value = rnorm(48)
#' )
#' aligned <- nc_align(target, indicator1 = ind1)
#'
#' # From monthly levels: average to quarters first, then take growth rates
#' sales <- data.frame(
#'   date = seq(as.Date("2019-10-01"), as.Date("2023-12-01"), by = "month"),
#'   value = 100 * exp(cumsum(rnorm(51, 0.003, 0.01)))
#' )
#' sales_growth <- nc_transform(nc_aggregate(sales), "log_diff")
#' nc_align(target, sales = sales_growth)
nc_align <- function(target, ..., freq_ratio = NULL,
                     agg_fun = mean) {
  validate_data_frame(target, "target")
  if (!all(c("date", "value") %in% names(target))) {
    cli_abort("{.arg target} must have columns {.field date} and {.field value}.")
  }
  validate_has_rows(target, "target")
  validate_date(target$date, "target$date")
  validate_numeric(target$value, "target$value")

  indicators <- list(...)
  if (length(indicators) == 0) {
    cli_abort("At least one indicator series must be provided.")
  }

  # Name indicators
  ind_names <- names(indicators)
  if (is.null(ind_names)) ind_names <- rep("", length(indicators))
  for (i in seq_along(ind_names)) {
    if (ind_names[i] == "") ind_names[i] <- paste0("indicator_", i)
  }
  names(indicators) <- ind_names

  # Validate indicators
  for (nm in ind_names) {
    ind <- indicators[[nm]]
    validate_data_frame(ind, nm)
    if (!all(c("date", "value") %in% names(ind))) {
      cli_abort("Indicator {.field {nm}} must have columns {.field date} and {.field value}.")
    }
    validate_has_rows(ind, nm)
    validate_date(ind$date, paste0(nm, "$date"))
    validate_numeric(ind$value, paste0(nm, "$value"))
  }

  # Detect frequencies
  target_freq <- detect_frequency(target$date)
  ind_freqs <- vapply(indicators, function(ind) detect_frequency(ind$date),
                      character(1))

  # Work at the target's own frequency
  if (anyDuplicated(target$date[!is.na(target$date)])) {
    cli_abort("{.arg target} has more than one row for the same date.")
  }
  if (!target_freq %in% c("quarterly", "annual", "unknown")) {
    cli_abort(c(
      "{.arg target} must be quarterly or annual, but its dates look {target_freq}.",
      "i" = "Drop rows that hold no value, or aggregate it first with {.fn nc_aggregate}."
    ))
  }
  is_annual <- target_freq == "annual"
  to_period <- if (is_annual) to_year_date else to_quarter_date
  period_name <- if (is_annual) "year" else "quarter"
  months_per_period <- if (is_annual) 12L else 3L
  # Observations in a full period, for each indicator
  full_period <- if (is.null(freq_ratio)) {
    vapply(ind_freqs, obs_per_period, integer(1), months = months_per_period)
  } else {
    rep(freq_ratio, length(indicators))
  }

  target <- target[!is.na(target$date), , drop = FALSE]
  target_period <- to_period(target$date)
  repeated <- unique(target_period[duplicated(target_period)])
  if (length(repeated) > 0) {
    cli_abort(c(
      "{.arg target} has more than one row for the same {period_name}.",
      "x" = "Repeated: {format(repeated)}."
    ))
  }

  # Drop rows without a date, then find the periods each indicator covers
  indicators <- lapply(indicators, function(ind) {
    ind <- ind[!is.na(ind$date), , drop = FALSE]
    ind$period <- to_period(ind$date)
    ind
  })
  covered <- do.call(c, unname(lapply(indicators, function(ind) {
    ind$period[!is.na(ind$value)]
  })))
  later <- unique(covered[covered > max(target_period)])
  merged <- data.frame(date = sort(c(target_period, later)))
  merged$target <- target$value[match(merged$date, target_period)]

  # Aggregate each indicator to the target frequency
  partial <- logical(length(indicators))
  for (i in seq_along(indicators)) {
    nm <- ind_names[i]
    ind <- indicators[[i]]

    # Count observations per period (for partial-period detection)
    obs_count <- stats::aggregate(
      ind$value, by = list(date = ind$period), FUN = function(x) sum(!is.na(x))
    )
    names(obs_count) <- c("date", paste0(nm, "_n_months"))

    # Check for partial periods
    partial[i] <- any(obs_count[[2]] < full_period[i] & obs_count[[2]] > 0)

    agg <- aggregate_periods(ind$date, ind$value, ind$period, agg_fun)
    names(agg) <- c("date", nm)
    merged <- merge(merged, agg, by = "date", all.x = TRUE)
    merged <- merge(merged, obs_count, by = "date", all.x = TRUE)
  }

  if (any(partial)) {
    first <- which(partial)[1]
    freq_label <- if (ind_freqs[first] == "quarterly") "quarterly" else "monthly"
    report_partial(
      agg_fun,
      paste0("Some ", period_name, "s have fewer than ", full_period[first], " ",
             freq_label, " observations (partial ", period_name, ")."),
      "Check `*_n_months` columns in the output data."
    )
  }

  # Availability comes from the series as supplied: the aligned data only
  # shows which quarter each series reaches
  avail <- rbind(
    summarise_series("target", target$date, target$value,
                     sum(is.na(merged$target))),
    do.call(rbind, unname(Map(function(nm, ind, freq) {
      has_value <- ind$date[!is.na(ind$value)]
      n_missing <- if (freq %in% c("quarterly", "semi-annual", "annual")) {
        sum(!merged$date %in% to_period(has_value))
      } else {
        months <- rep(month_number(merged$date), each = months_per_period) +
          seq_len(months_per_period) - 1L
        sum(!months %in% month_number(has_value))
      }
      summarise_series(nm, ind$date, ind$value, n_missing)
    }, ind_names, indicators, ind_freqs)))
  )

  new_nc_dataset(
    data = merged,
    target_col = "target",
    indicator_cols = ind_names,
    target_freq = target_freq,
    indicator_freq = ind_freqs,
    availability = avail
  )
}

#' Summarise Ragged-Edge Data Availability
#'
#' Shows which series have data through which date, highlighting the ragged
#' edge where indicators have different publication lags.
#'
#' For an `nc_dataset` the dates come from the series given to [nc_align()],
#' before aggregation, so a monthly indicator is reported to the month.
#'
#' @param data An `nc_dataset` object, or a data frame with a `date` column.
#'
#' @return A data frame with columns:
#' \describe{
#'   \item{series}{Name of the series.}
#'   \item{first_date, last_date}{First and last date with a value.}
#'   \item{n_obs}{Number of values.}
#'   \item{n_missing}{For a data frame, rows without a value. For an
#'     `nc_dataset`, gaps in the aligned periods: quarters (or years) without
#'     a value for the target, and months without a value for an indicator.
#'     Indicators that are not monthly or more frequent are counted in
#'     quarters (or years) too.}
#' }
#'
#' @export
#' @examples
#' target <- data.frame(
#'   date = as.Date(c("2020-01-01", "2020-04-01", "2020-07-01")),
#'   value = c(0.5, -0.3, 0.8)
#' )
#' ind <- data.frame(
#'   date = seq(as.Date("2020-01-01"), as.Date("2020-09-01"), by = "month"),
#'   value = rnorm(9)
#' )
#' ds <- nc_align(target, indicator = ind)
#' nc_ragged_edge(ds)
nc_ragged_edge <- function(data) {
  if (inherits(data, "nc_dataset")) {
    return(data$availability)
  }

  validate_data_frame(data, "data")
  if (!"date" %in% names(data)) {
    cli_abort("{.arg data} must have a {.field date} column.")
  }
  cols <- setdiff(names(data), "date")
  # Exclude _n_months columns
  cols <- cols[!grepl("_n_months$", cols)]

  result <- lapply(cols, function(col) {
    summarise_series(col, data$date, data[[col]], sum(is.na(data[[col]])))
  })
  if (length(result) == 0) {
    return(summarise_series("", as.Date(NA), NA, 0L)[0, ])
  }
  do.call(rbind, result)
}

# One row of the availability table: dates and count of non-missing values
summarise_series <- function(series, dates, values, n_missing) {
  has_value <- !is.na(values)
  range <- if (any(has_value)) range(dates[has_value]) else as.Date(c(NA, NA))
  data.frame(
    series = series,
    first_date = as.Date(range[1]),
    last_date = as.Date(range[2]),
    n_obs = sum(has_value),
    n_missing = as.integer(n_missing),
    stringsAsFactors = FALSE
  )
}
