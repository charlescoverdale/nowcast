#' Align Mixed-Frequency Time Series
#'
#' Merges a quarterly or annual target series with one or more higher-frequency
#' indicator series into a single aligned dataset. Indicators are averaged, or
#' combined with another function, to the frequency of the target.
#'
#' Periods after the last one in `target` are kept when at least one indicator
#' has data for them, with `NA` for the target. These are the periods that
#' [nc_bridge()] can nowcast.
#'
#' The target must have one row per quarter or per year. An annual target is
#' matched to calendar years. A target with a single row is taken to be
#' quarterly.
#'
#' @section When the quarter is not over:
#' Suppose the quarter to be nowcast has data for January only. By default every
#' earlier quarter then uses its first month only as well, so that the equation
#' is fitted to what is known when the nowcast is made. Its interval then allows
#' for the missing months, and [nc_backtest()] measures the accuracy of a nowcast
#' made at that point in the quarter. Each indicator has its own cut-off, and a
#' message gives it.
#'
#' Fitting to complete quarters instead, and feeding in the one month, gives
#' intervals that can be too narrow. In simulations with one month of data, 95
#' percent intervals made that way held the true value between about 50 and 90
#' percent of the time (`paper/coverage.R` in the GitHub repository). On US GDP
#' from 2012 to 2025 the two do about equally well.
#'
#' Use `months` to set the cut-off yourself, for example to see how accuracy
#' improves as each month arrives.
#'
#' @section Levels and growth rates:
#' GDP growth compares one quarter's average level with the last. The mean of
#' three monthly growth rates does not: it is a third of the change from the
#' last month of one quarter to the last month of the next. The two can differ
#' in sign when a series falls and recovers within a quarter. So give monthly
#' *levels* and ask for the change with `transform`. It compares the average for
#' the quarter, or for its first months, with the average of the whole quarter
#' before.
#'
#' @section Other ways to combine observations:
#' `agg_fun = mean` suits rates, indices and growth. For the last value of a
#' quarter use `agg_fun = function(x) tail(x, 1)`, and for a total,
#' `agg_fun = sum`. Observations are sorted by date first, missing values are
#' left out, and a period in which an indicator has no data is `NA` whatever
#' the function.
#'
#' @param target A data frame with columns `date` (Date) and `value` (numeric)
#'   containing the quarterly or annual target variable (e.g. GDP growth).
#' @param ... One or more data frames, each with columns `date` and `value`.
#'   Names are used as column names in the output; if unnamed, generic names
#'   are assigned.
#' @param transform Optional. Turns indicators given as levels into changes on
#'   the previous period: `"log_diff"` for growth in per cent (100 times the
#'   change in logs) or `"diff"` for a difference. One value for every
#'   indicator, or a named vector such as
#'   `c(retail = "log_diff", rate = "diff")`. Default: use the values as given.
#' @param months Optional whole number. Use only the first `months` months of
#'   every period, for every indicator. The default sets it for each indicator,
#'   from the months it has in the first period after the last published
#'   target.
#' @param freq_ratio Integer. The number of high-frequency observations in a
#'   complete low-frequency period, used to say when a period has gaps. The
#'   default (`NULL`) follows the frequency of each indicator: for monthly data,
#'   3 with a quarterly target and 12 with an annual one.
#' @param agg_fun Function that turns the observations of a period into one
#'   number (default [mean]).
#'
#' @return An `nc_dataset` object, a list with components:
#' \describe{
#'   \item{data}{A data frame with `date` (first day of the quarter or year)
#'     plus columns for the target and each indicator. For each indicator,
#'     a column ending in `_n_months` counts the observations used.}
#'   \item{target_col}{Name of the target column.}
#'   \item{indicator_cols}{Character vector of indicator column names.}
#'   \item{target_freq}{Detected frequency of the target series.}
#'   \item{indicator_freq}{Detected frequency of the indicator series.}
#'   \item{availability}{A data frame summarising data availability per
#'     series, from the series as supplied. See [nc_ragged_edge()].}
#'   \item{months_used}{For each indicator, how many months of each period are
#'     used.}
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
#' # Monthly levels to January 2024: quarterly growth from the first month of
#' # each quarter
#' sales <- data.frame(
#'   date = seq(as.Date("2019-10-01"), as.Date("2024-01-01"), by = "month"),
#'   value = 100 * exp(cumsum(rnorm(52, 0.003, 0.01)))
#' )
#' nc_align(target, sales = sales, transform = "log_diff")
nc_align <- function(target, ..., transform = NULL, months = NULL,
                     freq_ratio = NULL, agg_fun = mean) {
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
  taken <- ind_names %in% c("date", "target") | duplicated(ind_names) |
    grepl("_n_months$", ind_names)
  if (any(taken)) {
    cli_abort(c(
      "Give each indicator a name of its own.",
      "x" = "Not usable: {.val {unique(ind_names[taken])}}."
    ))
  }
  transform <- check_transform(transform, ind_names)
  if (identical(agg_fun, sum) && !all(is.na(transform))) {
    cli_abort(c(
      "{.arg transform} compares averages, so leave {.arg agg_fun} as {.code mean}.",
      "i" = "The growth of a quarterly total is the growth of its monthly average."
    ))
  }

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
  if (!is.null(months)) {
    validate_whole(months, "months", min = 1)
    if (months > months_per_period) {
      cli_abort("{.arg months} must be at most {months_per_period} with {target_freq} data.")
    }
  }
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

  # Aggregate each indicator to the target frequency, over the months of each
  # period that it has in the period to be nowcast
  last <- max(c(as.Date(-Inf), target_period[!is.na(target$value)]))
  gaps <- logical(length(indicators))
  months_used <- stats::setNames(rep(months_per_period, length(indicators)), ind_names)
  cut_short <- character(0)
  for (i in seq_along(indicators)) {
    nm <- ind_names[i]
    ind <- indicators[[i]]
    value <- ind$value
    elapsed <- if (is.null(months) && ind_freqs[i] == "daily") {
      as.numeric(ind$date - ind$period) + 1
    } else {
      month_number(ind$date) - month_number(ind$period) + 1L
    }
    ahead <- ind$period[!is.na(value) & ind$period > last]
    if (!is.null(months)) {
      cutoff <- months
      months_used[i] <- months
    } else if (length(ahead) > 0) {
      now <- !is.na(value) & ind$period == min(ahead)
      cutoff <- max(elapsed[now])
      # A quarterly series dated January or March covers three months
      covers <- c(quarterly = 3L, `semi-annual` = 6L, annual = 12L)[ind_freqs[i]]
      if (is.na(covers)) covers <- 1L
      reached <- max(month_number(ind$date[now])) - month_number(min(ahead)) + 1L
      months_used[i] <- min(months_per_period, covers * ceiling(reached / covers))
      if (months_used[i] == months_per_period) {
        cutoff <- Inf
      } else {
        cut_short[nm] <- paste0(
          nm, " (", months_used[i], " of ", months_per_period, ")"
        )
      }
    } else {
      cutoff <- Inf
    }

    value[elapsed > cutoff] <- NA
    used <- aggregate_periods(ind$date, value, ind$period, agg_fun)
    if (!is.na(transform[i])) {
      whole <- aggregate_periods(ind$date, ind$value, ind$period, agg_fun)
      before <- whole$value[match(month_number(used$date) - months_per_period,
                                  month_number(whole$date))]
      used$value <- change_from(used$value, before, transform[i], nm)
    }
    names(used) <- c("date", nm)
    merged <- merge(merged, used, by = "date", all.x = TRUE)

    obs_count <- stats::aggregate(
      value, by = list(date = ind$period), FUN = function(x) sum(!is.na(x))
    )
    names(obs_count) <- c("date", paste0(nm, "_n_months"))
    merged <- merge(merged, obs_count, by = "date", all.x = TRUE)

    expected <- full_period[i] * months_used[i] / months_per_period
    gaps[i] <- ind_freqs[i] != "daily" &&
      any(obs_count[[2]] < expected & obs_count[[2]] > 0)
  }

  if (length(cut_short) > 0) {
    cli_inform(c(
      "i" = "Months of data in the {period_name} to be nowcast: {cut_short}.",
      "i" = "Every {period_name} uses the same months, so the interval allows for this."
    ))
  }
  if (any(gaps)) {
    report_partial(
      agg_fun,
      paste0("Some ", period_name, "s have fewer observations than the rest, for ",
             paste(ind_names[gaps], collapse = ", "), "."),
      "Check the `_n_months` columns in the output data."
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
    availability = avail,
    months_used = months_used
  )
}

# One transformation for each indicator, NA for none
check_transform <- function(transform, ind_names) {
  out <- stats::setNames(rep(NA_character_, length(ind_names)), ind_names)
  if (is.null(transform)) return(out)
  if (!is.character(transform) || !all(transform %in% c("log_diff", "diff"))) {
    cli_abort("{.arg transform} must be {.val log_diff} or {.val diff}.")
  }
  if (is.null(names(transform))) {
    if (length(transform) != 1) {
      cli_abort("Name the values of {.arg transform}, as in {.code c(retail = \"log_diff\")}.")
    }
    out[] <- transform
  } else {
    unknown <- setdiff(names(transform), ind_names)
    if (length(unknown) > 0) {
      cli_abort("{.arg transform} names {.val {unknown}}, which {?is not an indicator/are not indicators}.")
    }
    out[names(transform)] <- transform
  }
  out
}

change_from <- function(value, before, method, name) {
  if (method == "diff") return(value - before)
  if (any(c(value, before) <= 0, na.rm = TRUE)) {
    cli_abort("{.val log_diff} needs values above zero, and {.field {name}} has some that are not.")
  }
  100 * (log(value) - log(before))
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
