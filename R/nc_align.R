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
#' Daily data are cut at the same day of every quarter, and weekly data after the
#' same number of weeks, until no more values are due in the quarter. On 1 March
#' that is the first 60 days of each quarter, or 61 in a leap year. If a public
#' holiday falls on the last working day, the quarter still counts as unfinished,
#' which costs a few days of data. In the first days of a quarter, those that
#' began with a weekend or a holiday may have no value yet, and are left out of
#' the fit.
#'
#' Fitting to complete quarters instead, and feeding in the one month, gives
#' intervals that can be too narrow, the more so the closer the indicator follows
#' the target. In simulations with one month of data, 95 percent intervals made
#' that way held the true value 50 to 89 percent of the time for an indicator
#' that explains 80 percent of the variance of the target, and 90 to 95 percent
#' for one that explains 20 percent (`paper/coverage.R` in the GitHub
#' repository). On US GDP from 2012 to 2025 the two ways do about equally well.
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
#' If either quarter lacks a month, the change is `NA` and a message says so: with
#' a level that grows, the average of the other months is not the average of the
#' quarter. There is no US consumer price index for October 2025, for example, so
#' the fourth quarter of 2025 and the first of 2026 have no growth rate until you
#' fill in that month.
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
#' @param ... One or more data frames, each with columns `date` and `value` and
#'   one row for each date. Names are used as column names in the output; if
#'   unnamed, generic names are assigned.
#' @param transform Optional. Turns indicators given as levels into changes on
#'   the previous period: `"log_diff"` for growth in per cent (100 times the
#'   change in logs) or `"diff"` for a difference. One value for every
#'   indicator, or a named vector such as
#'   `c(retail = "log_diff", rate = "diff")`. Default: use the values as given.
#' @param months Optional whole number. Use only the first `months` months of
#'   every period, for every indicator. A quarterly value counts whole, whatever
#'   month it is dated. The default sets the cut-off for each
#'   indicator, from the months or days it has in the first period after the last
#'   published target.
#' @param freq_ratio Integer. The number of high-frequency observations in a
#'   complete low-frequency period, used to say when a period has gaps. The
#'   default (`NULL`) follows the frequency of each indicator: for monthly data,
#'   3 with a quarterly target and 12 with an annual one. Set it to 2 for a survey
#'   that runs in two months of each quarter, and set `months` yourself while the
#'   quarter is not over: the default cut-off needs a survey for every month. Daily
#'   and weekly data have gaps when a month has no value.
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
#'     used. For daily and weekly data the last of them may be used in part.}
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
    validate_one_row_per_date(ind$date, nm)
  }

  # Detect frequencies. Rows without a value say nothing about how often an
  # indicator is published.
  target_freq <- detect_frequency(target$date)
  ind_freqs <- vapply(indicators, function(ind) {
    detect_frequency(ind$date[!is.na(ind$value)])
  }, character(1))

  # Work at the target's own frequency
  validate_one_row_per_date(target$date, "target")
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

  # Aggregate each indicator to the target frequency, over the part of each
  # period that it covers in the period to be nowcast
  last <- max(c(as.Date(-Inf), target_period[!is.na(target$value)]))
  gaps <- logical(length(indicators))
  months_used <- stats::setNames(rep(months_per_period, length(indicators)), ind_names)
  cut_short <- character(0)
  no_change <- character(0)
  for (i in seq_along(indicators)) {
    nm <- ind_names[i]
    ind <- indicators[[i]]
    has_value <- !is.na(ind$value)
    month <- month_number(ind$date) - month_number(ind$period) + 1L
    by_day <- is_more_than_monthly(ind$date[has_value])
    # A quarterly series dated January or March covers three months
    covers <- c(quarterly = 3L, `semi-annual` = 6L, annual = 12L)[ind_freqs[i]]
    if (is.na(covers)) covers <- 1L
    covered_by <- function(m) min(months_per_period, covers * ceiling(m / covers))
    # The first month of its period that a value counts from
    starts <- month
    # Months of each period that lie wholly inside the cut-off
    whole_months <- months_per_period
    inside <- rep(TRUE, nrow(ind))
    ahead <- ind$period[has_value & ind$period > last]
    if (!is.null(months)) {
      # A quarterly value counts from the first month it covers, even if it is dated
      # at the end. A survey in two months of each quarter looks quarterly too, but
      # has two values where a quarterly series has one
      block <- (month - 1L) %/% covers
      if (anyDuplicated(paste(ind$period, block)[has_value])) {
        inside <- month <= months
      } else {
        starts <- covers * block + 1L
        inside <- starts <= months
      }
      months_used[i] <- whole_months <- months
    } else if (length(ahead) > 0) {
      now <- max(ind$date[has_value & ind$period == min(ahead)])
      reached <- month_number(now) - month_number(min(ahead)) + 1L
      months_used[i] <- covered_by(reached)
      if (by_day) {
        # The last month may have only some of its days, so the period is whole
        # when no more values are due in it, and is cut at a day until then
        if (reached < months_per_period || !month_is_over(now, ind$date[has_value])) {
          cutoff <- day_cutoff(as.numeric(now - min(ahead)) + 1, ind$date[has_value])
          inside <- as.numeric(ind$date - ind$period) + 1 <= cutoff
          whole_months <- reached - 1L
          cut_short[nm] <- paste0(nm, " (first ", cutoff, " days)")
        }
      } else if (months_used[i] < months_per_period) {
        inside <- month <= reached
        cut_short[nm] <- paste0(
          nm, " (", months_used[i], " of ", months_per_period, ")"
        )
      }
    }

    value <- ind$value
    value[!inside] <- NA
    used <- aggregate_periods(ind$date, value, ind$period, agg_fun)

    # Periods with fewer months than the cut-off. Counting months and not values
    # works for daily and weekly data too.
    needed <- min(full_period[i], months_per_period)
    counted <- has_value & inside & starts <= whole_months
    found <- months_with_data(ind$date, ind$period, counted)[format(used$date)]
    expected <- if (by_day) whole_months else needed * months_used[i] / months_per_period
    fewer <- !is.na(used$value) & found < expected

    if (!is.na(transform[i])) {
      whole <- aggregate_periods(ind$date, ind$value, ind$period, agg_fun)
      in_whole <- months_with_data(ind$date, ind$period, has_value)
      at <- match(month_number(used$date) - months_per_period,
                  month_number(whole$date))
      before <- whole$value[at]
      # With a level that grows, an average that leaves out a month is not the
      # average of the period, so a change to or from it is wrong. Months still to
      # come in the latest period are not missing.
      so_far <- max(0L, month[counted & ind$period == max(ind$period[has_value])])
      ended <- used$date < max(ind$period[has_value])
      hole <- found < ifelse(
        ended, expected, min(expected, needed * covered_by(so_far) / months_per_period)
      )
      lost <- !is.na(used$value) & !is.na(before) &
        (hole | in_whole[format(whole$date[at])] < needed)
      before[lost] <- NA
      if (any(lost)) {
        no_change[nm] <- paste0(
          nm, " (", cli::ansi_collapse(format(used$date[lost]), trunc = 5), ")"
        )
      }
      used$value <- change_from(used$value, before, transform[i], nm)
      fewer <- fewer & !lost
    }
    gaps[i] <- any(fewer)
    names(used) <- c("date", nm)
    merged <- merge(merged, used, by = "date", all.x = TRUE)

    obs_count <- stats::aggregate(
      value, by = list(date = ind$period), FUN = function(x) sum(!is.na(x))
    )
    names(obs_count) <- c("date", paste0(nm, "_n_months"))
    merged <- merge(merged, obs_count, by = "date", all.x = TRUE)
  }

  if (length(cut_short) > 0) {
    cli_inform(c(
      "i" = "Months of data in the {period_name} to be nowcast: {cut_short}.",
      "i" = if (!any(gaps)) {
        "Every {period_name} is cut at the same point, so the interval allows for this."
      }
    ))
  }
  if (length(no_change) > 0) {
    cli_inform(c(
      "!" = "No change for {no_change}: that {period_name} or the one before lacks a month.",
      "i" = "The result there is NA. Add the missing month to the series to get a figure."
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
