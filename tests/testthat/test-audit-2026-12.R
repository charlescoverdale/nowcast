# Each test pins a fault found in the December 2026 audit.

quarterly_data <- function(n = 40, seed = 1) {
  set.seed(seed)
  d <- data.frame(
    date = seq(as.Date("2015-01-01"), by = "quarter", length.out = n),
    x = rnorm(n)
  )
  y <- 0
  for (i in 2:n) y[i] <- 0.8 * y[i - 1] + 0.5 * d$x[i] + rnorm(1, sd = 0.3)
  d$y <- y
  d
}

monthly <- function(value, start = "2020-01-01") {
  data.frame(
    date = seq(as.Date(start), by = "month", length.out = length(value)),
    value = value
  )
}

quarterly <- function(value, start = "2020-01-01") {
  data.frame(
    date = seq(as.Date(start), by = "quarter", length.out = length(value)),
    value = value
  )
}

quietly <- function(x) suppressMessages(x)

# --- The current quarter -------------------------------------------------

test_that("the quarter after the last published target is kept and nowcast", {
  set.seed(1)
  gdp <- quarterly(rnorm(39, 0.5, 0.3), "2015-01-01")
  retail <- monthly(rnorm(119, 0.4, 0.5), "2015-01-01")
  ip <- monthly(rnorm(118, 0.3, 0.4), "2015-01-01")
  expect_message(al <- nc_align(gdp, retail = retail, ip = ip),
                 "retail \\(2 of 3\\) and ip \\(1 of 3\\)")
  expect_equal(al$data$date[40], as.Date("2024-10-01"))
  expect_true(is.na(al$data$target[40]))
  expect_equal(al$data$retail[40], mean(retail$value[118:119]))
  expect_equal(al$data$retail_n_months[40], 2)
  expect_equal(al$data$ip_n_months[40], 1)

  expect_message(r <- nc_bridge(target ~ retail + ip, data = al), "Nowcast for 2024-10-01")
  # Every quarter uses two months of retail and one of ip, as the last one does
  d <- data.frame(
    y = c(gdp$value, NA), lag = c(NA, gdp$value),
    r = colMeans(matrix(c(retail$value, NA), 3)[1:2, ]),
    i = matrix(c(ip$value, NA, NA), 3)[1, ]
  )
  p <- predict(lm(y ~ r + i + lag, d), d[40, ], interval = "prediction")
  expect_equal(r$target_period, as.Date("2024-10-01"))
  expect_equal(c(r$nowcast, r$ci_lower, r$ci_upper), as.numeric(p))
})

test_that("the nowcast is for the first later quarter with the data it needs", {
  d <- quarterly_data()
  d$y[39:40] <- NA
  m <- lm(y ~ x + l, transform(d, l = c(NA, y[-40])))
  expect_message(r <- nc_bridge(y ~ x, d), "Nowcast for 2024-07-01")
  expect_equal(r$target_period, as.Date("2024-07-01"))
  expect_equal(r$nowcast, unname(predict(m, data.frame(x = d$x[39], l = d$y[38]))))

  # Without lags the first quarter may be a later one
  d$x[39] <- NA
  s <- lm(y ~ x, d)
  r0 <- quietly(nc_bridge(y ~ x, d, ar_order = 0))
  expect_equal(r0$target_period, as.Date("2024-10-01"))
  expect_equal(r0$nowcast, unname(predict(s, d[40, ])))
})

test_that("the last complete row is used, and named, when there is no later quarter", {
  d <- quarterly_data()
  m <- lm(y ~ x + l, transform(d, l = c(NA, y[-40])))
  expect_message(r <- nc_bridge(y ~ x, d), "2024-10-01.*fitted value")
  expect_equal(r$nowcast, unname(tail(fitted(m), 1)))

  gone <- d
  gone$x[40] <- NA
  m <- lm(y ~ x + l, transform(gone, l = c(NA, y[-40])))
  expect_message(r <- nc_bridge(y ~ x, gone), "last complete row, 2024-07-01")
  expect_equal(r$target_period, as.Date("2024-07-01"))
  expect_equal(r$nowcast, unname(tail(fitted(m), 1)))

  # The next quarter is there but its indicator is not
  gone$y[40] <- NA
  expect_message(r <- nc_bridge(y ~ x, gone), "has all its indicators")
  expect_equal(r$target_period, as.Date("2024-07-01"))
})

test_that("a quarter without a published target does not disturb the evaluation", {
  set.seed(1)
  gdp <- quarterly(rnorm(39), "2015-01-01")
  a <- monthly(rnorm(119), "2015-01-01")
  b <- monthly(rnorm(119), "2015-01-01")
  to_q3 <- as.Date("2024-09-01")
  now <- quietly(nc_align(gdp, a = a, b = b, months = 3))
  before <- nc_align(gdp, a = a[a$date <= to_q3, ], b = b[b$date <= to_q3, ])
  expect_message(bt <- nc_backtest(target ~ a, now, start = 20), "1 period with no published target")
  bt_before <- nc_backtest(target ~ a, before, start = 20)
  expect_equal(bt$results, bt_before$results)
  expect_equal(bt$metrics, bt_before$metrics)
  other <- quietly(nc_backtest(target ~ b, now, start = 20))
  expect_true(is.finite(nc_dm_test(bt$results$error, other$results$error)$p_value))
  expect_message(summary(bt), "2024-07-01")
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(bt))
  r <- quietly(nc_bridge(target ~ a, now))
  expect_no_error(plot(r))
  # The nowcast lies inside the plot
  expect_gt(par("usr")[2], as.numeric(as.Date("2024-10-01")))
})

# --- Long formulas -------------------------------------------------------

test_that("long formulas keep every term", {
  set.seed(1)
  n <- 80
  v <- paste0("a_monthly_indicator_with_a_long_name_", 1:14)
  d <- as.data.frame(matrix(rnorm(n * 14), n, dimnames = list(NULL, v)))
  d$gdp <- rowSums(d[v]) + rnorm(n)
  d$date <- seq(as.Date("2004-01-01"), by = "quarter", length.out = n)
  f <- reformulate(v, "gdp")
  expect_gt(nchar(paste(deparse(f), collapse = "")), 500)

  m <- lm(update(f, . ~ . + l), transform(d, l = c(NA, gdp[-n])))
  r <- quietly(nc_bridge(f, d))
  expect_setequal(names(coef(r$model)), c("(Intercept)", v, ".ar_1"))
  expect_equal(r$nowcast, unname(tail(fitted(m), 1)))
  expect_equal(r$details$r_squared, summary(m)$r.squared)

  bt <- nc_backtest(f, d, start = 40)
  by_hand <- vapply(41:n, function(i) {
    train <- d[1:(i - 1), ]
    train$l <- c(NA, train$gdp[-(i - 1)])
    predict(lm(update(f, . ~ . + l), train), transform(d[i, ], l = d$gdp[i - 1]))
  }, numeric(1))
  expect_equal(bt$results$nowcast, by_hand)
})

# --- Dates and lags ------------------------------------------------------

test_that("row order does not matter to nc_bridge()", {
  d <- quarterly_data()
  m <- lm(y ~ x + l, transform(d, l = c(NA, y[-40])))
  r <- quietly(nc_bridge(y ~ x, d[40:1, ]))
  expect_equal(unname(coef(r$model)), unname(coef(m)))
  expect_equal(r$target_period, as.Date("2024-10-01"))
  expect_equal(r$nowcast, unname(tail(fitted(m), 1)))
})

test_that("a missing quarter gives a missing lag, not a longer one", {
  d <- quarterly_data()
  blank <- d
  blank$y[20] <- NA
  m <- lm(y ~ x + l, transform(blank, l = c(NA, y[-40])))
  r <- quietly(nc_bridge(y ~ x, d[-20, ]))
  expect_equal(nobs(r$model), nobs(m))
  expect_equal(unname(coef(r$model)), unname(coef(m)))

  bt <- nc_backtest(y ~ x, d[-30, ], start = 20)
  expect_false(d$date[31] %in% bt$results$date)
  m <- lm(y ~ x + l, transform(transform(d, y = replace(y, 30, NA)), l = c(NA, y[-40]))[1:31, ])
  expect_equal(bt$results$nowcast[bt$results$date == d$date[32]],
               unname(predict(m, data.frame(x = d$x[32], l = d$y[31]))))
})

test_that("lags are matched by date for annual, monthly and month-end data", {
  n <- 30
  spaced <- list(
    seq(as.Date("1990-01-01"), by = "year", length.out = n),
    seq(as.Date("2020-01-01"), by = "month", length.out = n),
    seq(as.Date("2015-04-01"), by = "quarter", length.out = n) - 1,
    seq(as.Date("2020-01-06"), by = "week", length.out = n),
    seq(as.Date("2020-01-06"), by = 28, length.out = n)
  )
  for (dates in spaced) {
    d <- transform(quarterly_data(n), date = dates)
    l <- c(NA, d$y[-n])
    l[16] <- NA
    m <- lm(d$y[-15] ~ d$x[-15] + l[-15])
    expect_equal(unname(coef(quietly(nc_bridge(y ~ x, d[-15, ]))$model)), unname(coef(m)))
  }
  # Weekends are not gaps
  days <- seq(as.Date("2024-01-01"), by = "day", length.out = 42)
  days <- days[!format(days, "%u") %in% c("6", "7")]
  d <- transform(quarterly_data(30), date = days)
  expect_equal(nobs(quietly(nc_bridge(y ~ x, d))$model), 29)
})

test_that("rows that share a date stop when lags are needed", {
  d <- quarterly_data()
  d$date[2] <- d$date[1]
  expect_error(nc_bridge(y ~ x, d), "one row per period")
  expect_error(nc_backtest(y ~ x, d), "one row per period")
})

test_that("a difference across a missing month is not reported as one month", {
  df <- monthly(c(100, 102, 105, 103, 108))[-3, ]
  expect_message(res <- nc_transform(df, "diff"), "NA at: 2020-04-01")
  expect_equal(res$value, c(2, NA, 5))
  expect_equal(quietly(nc_transform(df, "log_diff"))$value,
               100 * c(log(1.02), NA, log(108 / 103)))
})

# --- Target frequency ----------------------------------------------------

test_that("an annual target uses every month of the year", {
  ann <- data.frame(date = as.Date(paste0(2020:2023, "-01-01")), value = 1:4)
  al <- nc_align(ann, ind = monthly(1:48))
  expect_equal(al$data$ind, c(6.5, 18.5, 30.5, 42.5))
  expect_equal(al$data$ind_n_months, rep(12, 4))
  expect_equal(al$target_freq, "annual")

  # A later, incomplete year is kept and reported
  expect_message(al <- nc_align(ann, ind = monthly(1:50)), "year to be nowcast: ind \\(2 of 12\\)")
  expect_equal(al$data$date[5], as.Date("2024-01-01"))
  expect_equal(al$data$ind, c(1.5, 13.5, 25.5, 37.5, 49.5))
  expect_equal(quietly(nc_align(ann, ind = monthly(1:50), months = 12))$data$ind,
               c(6.5, 18.5, 30.5, 42.5, 49.5))
  expect_equal(nc_ragged_edge(al)$n_missing, c(1, 10))
})

test_that("targets that are not quarterly or annual stop", {
  expect_error(nc_align(monthly(1:48), ind = monthly(1:48)), "monthly")
  twice <- data.frame(
    date = as.Date(c("2020-01-01", "2020-01-01", "2020-04-01")), value = c(1, 9, 2)
  )
  expect_error(nc_align(twice, ind = monthly(1:6)), "same date")
  twice$date[2] <- as.Date("2020-02-15")
  twice <- rbind(twice, quarterly(1:4, "2020-07-01"))
  expect_error(nc_align(twice, ind = monthly(1:18)), "same quarter")
})

# --- Ragged edge ---------------------------------------------------------

test_that("the ragged edge is reported to the month", {
  al <- quietly(nc_align(quarterly(rnorm(40), "2015-01-01"),
                         retail = monthly(rnorm(120), "2015-01-01"),
                         ip = monthly(rnorm(118), "2015-01-01")))
  re <- nc_ragged_edge(al)
  expect_equal(re$last_date, as.Date(c("2024-10-01", "2024-12-01", "2024-10-01")))
  expect_equal(re$n_obs, c(40, 120, 118))
  expect_equal(re$n_missing, c(0, 0, 2))
})

test_that("availability ignores dates without a value", {
  x <- monthly(c(NA, 2:10, NA, NA), "2024-01-01")
  al <- quietly(nc_align(quarterly(1:4, "2024-01-01"), x = x))
  expect_equal(al$availability$first_date[2], as.Date("2024-02-01"))
  expect_equal(al$availability$last_date[2], as.Date("2024-10-01"))
  expect_equal(nc_ragged_edge(al)$n_missing[2], 3)
})

# --- Aggregation ---------------------------------------------------------

test_that("a period with no data is NA whatever the function", {
  m <- monthly(c(1, 2, 3, NA, NA, NA))
  q <- quarterly(1:2)
  last <- function(x, ...) tail(x, 1)
  for (f in list(sum, mean, last, function(x, ...) 0)) {
    expect_true(is.na(nc_align(q, s = m, agg_fun = f)$data$s[2]))
    expect_true(is.na(nc_aggregate(m, fun = f)$value[2]))
  }
  expect_false(is.nan(nc_aggregate(m)$value[2]))
})

test_that("end-of-period values do not depend on row order", {
  last <- function(x, ...) tail(x, 1)
  m <- monthly(1:6)[c(6, 2, 4, 1, 5, 3), ]
  expect_equal(nc_aggregate(m, fun = last)$value, c(3, 6))
  expect_equal(nc_align(quarterly(1:2), s = m, agg_fun = last)$data$s, c(3, 6))
})

test_that("nc_aggregate() reports partial periods", {
  expect_warning(res <- nc_aggregate(monthly(1:5), fun = sum), "2020-04-01")
  expect_equal(res$value, c(6, 9))
  expect_message(nc_aggregate(monthly(1:5)), "fewer than 3 monthly")
  expect_message(nc_aggregate(quarterly(1:7), to = "annual"), "fewer than 4 quarterly")
  expect_message(nc_aggregate(monthly(1:23), to = "annual"), "2021-01-01")
  expect_silent(nc_aggregate(monthly(1:24), to = "annual", fun = sum))
  expect_silent(nc_aggregate(quarterly(1:8), to = "annual", fun = sum))
})

test_that("text dates and empty tables stop with a clear message", {
  text <- data.frame(date = c("2020-01-01", "2020-02-01"), value = 1:2)
  expect_error(nc_aggregate(text), "Date")
  empty <- monthly(1)[0, ]
  expect_error(nc_aggregate(empty), "no rows")
  expect_error(nc_transform(empty), "no rows")
  expect_error(nc_align(empty, x = monthly(1:3)), "no rows")
  expect_error(nc_align(quarterly(1:2), x = empty), "no rows")
})

# --- nc_compute(), newdata and predict() ---------------------------------

test_that("nc_compute() passes every argument on", {
  d <- quarterly_data()
  r <- nc_compute(d, "bridge", y ~ x, ar_order = 0, alpha = 0.2, newdata = data.frame(x = 10))
  m <- lm(y ~ x, d)
  p <- predict(m, data.frame(x = 10), interval = "prediction", level = 0.8)
  expect_equal(c(r$nowcast, r$ci_lower, r$ci_upper), as.numeric(p))
})

test_that("newdata without a date is the period after the last target", {
  d <- quarterly_data()
  m <- lm(y ~ x + l, transform(d, l = c(NA, y[-40])))
  want <- unname(predict(m, data.frame(x = 1, l = d$y[40])))
  r <- nc_bridge(y ~ x, d, newdata = data.frame(x = 1))
  expect_equal(r$nowcast, want)
  expect_equal(r$target_period, as.Date("2025-01-01"))

  # The same when the data already hold rows with no target
  ahead <- rbind(d, data.frame(date = as.Date(c("2025-01-01", "2025-04-01")), x = 0, y = NA))
  r <- nc_bridge(y ~ x, ahead, newdata = data.frame(x = 1))
  expect_equal(r$nowcast, want)
  expect_equal(r$target_period, as.Date("2025-01-01"))

  # Quarter-end dates stay at the end of the quarter
  end <- transform(d, date = seq(as.Date("2015-04-01"), by = "quarter", length.out = 40) - 1)
  end <- end[1:37, ]
  expect_equal(max(end$date), as.Date("2024-03-31"))
  r <- nc_bridge(y ~ x, end, newdata = data.frame(x = 1))
  expect_equal(r$target_period, as.Date("2024-06-30"))
})

test_that("newdata with a date takes the lags for that date", {
  d <- quarterly_data()
  m <- lm(y ~ x + l, transform(d, l = c(NA, y[-40])))
  r <- nc_bridge(y ~ x, d, newdata = data.frame(date = d$date[30], x = 1))
  expect_equal(r$nowcast, unname(predict(m, data.frame(x = 1, l = d$y[29]))))
  # Any date in the next quarter will do, whichever day dates the data
  want <- unname(predict(m, data.frame(x = 1, l = d$y[40])))
  end <- transform(d, date = seq(as.Date("2015-04-01"), by = "quarter", length.out = 40) - 1)
  for (day in c("2025-01-02", "2025-03-31")) {
    new <- data.frame(date = as.Date(day), x = 1)
    expect_equal(nc_bridge(y ~ x, d, newdata = new)$nowcast, want)
    expect_equal(nc_bridge(y ~ x, end, newdata = new)$nowcast, want)
  }
  expect_warning(
    r <- nc_bridge(y ~ x, d, newdata = data.frame(date = as.Date("2025-04-01"), x = 1)),
    "not known"
  )
  expect_true(is.na(r$nowcast))
  expect_warning(nc_bridge(y ~ x, d, newdata = data.frame(x = NA_real_)), "no value for")
})

test_that("predict() works on a default model", {
  d <- quarterly_data()
  r <- quietly(nc_bridge(y ~ x, d, ar_order = 2))
  l <- function(k) c(rep(NA, k), d$y[seq_len(40 - k)])
  m <- lm(y ~ x + l1 + l2, transform(d, l1 = l(1), l2 = l(2)))
  expect_equal(predict(r, data.frame(x = c(1, 2))),
               unname(predict(m, data.frame(x = c(1, 2), l1 = d$y[40], l2 = d$y[39]))))
  expect_equal(predict(r, d[3:40, ]), unname(fitted(m)))
  expect_equal(predict(r, data.frame(x = 1, .ar_1 = 0, .ar_2 = 0)), sum(coef(m)[1:2]))
})

# --- Text and factor predictors ------------------------------------------

test_that("text and factor predictors work", {
  d <- quarterly_data()
  d$q <- quarters(d$date)
  d$fq <- factor(d$q)
  want <- unname(tail(fitted(lm(y ~ x + fq + l, transform(d, l = c(NA, y[-40])))), 1))
  expect_equal(quietly(nc_bridge(y ~ x + q, d))$nowcast, want)
  expect_equal(quietly(nc_bridge(y ~ x + fq, d))$nowcast, want)
  expect_error(nc_bridge(y ~ x + z, transform(d, z = 3)), "zero variance")
})

# --- Evaluation ----------------------------------------------------------

test_that("an infinite forecast gives an infinite RMSE", {
  expect_equal(nc_evaluate(c(1, 2, Inf), c(1, 1, 1))$rmse, Inf)
  expect_message(res <- nc_evaluate(c(1, 2, NA), c(1, 1, 1)), "1 pair ")
  expect_equal(res$rmse, sqrt(0.5))
})

test_that("nc_dm_test() leaves out missing pairs", {
  set.seed(1)
  e1 <- c(rnorm(40), NA)
  e2 <- c(rnorm(40, sd = 1.3), NA)
  for (h in 1:3) {
    expect_message(res <- nc_dm_test(e1, e2, h = h), "1 pair ")
    expect_equal(res, nc_dm_test(e1[-41], e2[-41], h = h))
    expect_equal(res$n, 40)
    skip_if_not_installed("forecast")
    ref <- forecast::dm.test(e1[-41], e2[-41], h = h)
    expect_equal(res$p_value, unname(ref$p.value))
  }
  # Autocovariances are not taken across a gap as if it were not there
  e1[20] <- NA
  d <- e1^2 - e2^2
  dev <- d - mean(d, na.rm = TRUE)
  pairs <- sum(!is.na(dev[-1] * dev[-41]))
  gamma <- c(mean(dev^2, na.rm = TRUE), sum(dev[-1] * dev[-41], na.rm = TRUE) / (pairs + 1))
  stat <- mean(d, na.rm = TRUE) / sqrt((gamma[1] + 2 * gamma[2]) / 39)
  hln <- sqrt((39 + 1 - 4 + 2 / 39) / 39)
  expect_equal(quietly(nc_dm_test(e1, e2, h = 2))$statistic, stat * hln)
  expect_error(nc_dm_test(c(1, Inf, 2), c(1, 2, 3)), "infinite")
})

# --- Braces in names -----------------------------------------------------

test_that("column names are printed and never run", {
  hits <- 0
  tick <- function() {
    hits <<- hits + 1
    "x"
  }
  d <- quarterly_data()
  names(d)[2] <- "{tick()}"
  r <- quietly(nc_bridge(y ~ `{tick()}`, d, ar_order = 0))
  expect_message(summary(r), "{tick()}", fixed = TRUE)
  expect_equal(hits, 0)

  names(d)[2] <- "share {>2%}"
  r <- quietly(nc_bridge(y ~ `share {>2%}`, d, ar_order = 0))
  expect_message(summary(r), "share {>2%}", fixed = TRUE)

  # Names of indicators, and errors that quote a name
  al <- nc_align(quarterly(1:4), "{tick()}" = monthly(rnorm(12)))
  expect_message(print(al), "{tick()}", fixed = TRUE)
  expect_error(nc_align(quarterly(1:4), "{tick()}" = 1), "{tick()}", fixed = TRUE)
  d$`{tick()}` <- "one level"
  expect_error(nc_bridge(y ~ `{tick()}`, d, ar_order = 0), "Model fitting failed")
  expect_equal(hits, 0)
})

# --- Argument checks -----------------------------------------------------

test_that("arguments that were ignored or misread now stop", {
  d <- quarterly_data()
  expect_error(nc_backtest(y ~ x, d, method = "arima"), "bridge")
  expect_error(nc_backtest(y ~ x, d, alpha = 2), "between 0 and 1")
  expect_error(nc_bridge(y ~ x, d, alpha = 2), "between 0 and 1")
  expect_error(nc_bridge(y ~ x, d, ar_order = 1.5), "whole number")
  expect_error(nc_dm_test(rnorm(20), rnorm(20), h = 2.5), "whole number")
})

# --- Quarterly indicators --------------------------------------------------

test_that("nc_align() does not call a quarterly indicator partial", {
  expect_no_message(al <- nc_align(quarterly(1:4), x = quarterly(5:8)))
  expect_equal(al$data$x, 5:8)

  # A monthly one beside it is still checked against three months
  expect_message(
    nc_align(quarterly(1:4), x = quarterly(5:8), m = monthly(rnorm(11))),
    "fewer observations than the rest, for m\\."
  )

  # With an annual target, a full year is four quarters or twelve months
  ann <- data.frame(date = as.Date(c("2020-01-01", "2021-01-01")), value = 1:2)
  expect_no_message(nc_align(ann, x = quarterly(1:8)))
  expect_message(nc_align(ann, x = quarterly(1:7)),
                 "Some years have fewer observations than the rest, for x")

  # A value given for freq_ratio is used as it is
  expect_message(nc_align(quarterly(1:4), x = quarterly(5:8), freq_ratio = 3),
                 "Some quarters have fewer")
})

test_that("levels averaged before growth give the growth of quarterly averages", {
  sales <- monthly(c(100, 100, 100, 60, 80, 110))
  by_quarter <- nc_transform(nc_aggregate(sales), "log_diff")
  expect_equal(by_quarter$value, 100 * log(250 / 300))

  # The mean of monthly growth rates has the other sign
  growth <- nc_transform(sales, "log_diff")
  expect_equal(suppressMessages(nc_aggregate(growth))$value[2],
               100 * log(110 / 100) / 3)
})
