# What nc_align() does when the quarter to be nowcast is not over

months_from <- function(value, start = "2020-01-01") {
  data.frame(date = seq(as.Date(start), by = "month", length.out = length(value)),
             value = value)
}
quarters_from <- function(value, start = "2020-01-01") {
  data.frame(date = seq(as.Date(start), by = "quarter", length.out = length(value)),
             value = value)
}

test_that("every quarter uses the months known in the quarter to be nowcast", {
  m <- c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9)
  gdp <- quarters_from(1:4)
  expect_message(a <- nc_align(gdp, x = months_from(m)), "x \\(1 of 3\\)")
  expect_equal(a$data$x, m[c(1, 4, 7, 10, 13)])
  expect_equal(a$data$x_n_months, rep(1, 5))
  expect_equal(a$months_used, c(x = 1))

  a <- suppressMessages(nc_align(gdp, x = months_from(c(m, 7))))
  expect_equal(a$data$x, c(2, 3, 4, 4, 8))
  expect_equal(a$data$x_n_months, rep(2, 5))

  # A complete quarter needs no message and no cut
  expect_no_message(a <- nc_align(gdp, x = months_from(c(m, 7, 2))))
  expect_equal(a$data$x, c(8, 15, 13, 16, 18) / 3)
  # Nor does a series that stops with the target
  expect_no_message(a <- nc_align(gdp, x = months_from(m[1:12])))
  expect_equal(a$data$x_n_months, rep(3, 4))
})

test_that("each indicator has its own cut-off", {
  gdp <- quarters_from(1:4)
  expect_message(
    a <- nc_align(gdp, one = months_from(1:13), two = months_from(1:14),
                  all = months_from(1:15), none = months_from(1:12)),
    "one \\(1 of 3\\) and two \\(2 of 3\\)\\."
  )
  expect_equal(a$months_used, c(one = 1, two = 2, all = 3, none = 3))
  expect_equal(a$data$one[5], 13)
  expect_equal(a$data$two[5], 13.5)
  expect_equal(a$data$all[5], 14)
  expect_true(is.na(a$data$none[5]))
})

test_that("the cut-off comes from the first quarter after the target, not the last", {
  # GDP to Q3, indicator to January: Q4 is complete, so it is what is nowcast
  a <- nc_align(quarters_from(1:3), x = months_from(1:13))
  expect_equal(a$data$x[1:4], c(2, 5, 8, 11))
  expect_equal(a$data$x_n_months[5], 1)
  expect_message(r <- nc_bridge(target ~ x, rbind(
    data.frame(date = seq(as.Date("2015-01-01"), by = "quarter", length.out = 20),
               target = sin(1:20), x = cos(1:20), x_n_months = 3), a$data)),
    "Nowcast for 2020-10-01")
})

test_that("a missing last month counts as not published", {
  x <- months_from(1:15)
  x$value[15] <- NA
  a <- suppressMessages(nc_align(quarters_from(1:4), x = x))
  expect_equal(a$months_used, c(x = 2))
  expect_equal(a$data$x, c(1.5, 4.5, 7.5, 10.5, 13.5))
})

test_that("months sets the cut-off by hand", {
  x <- months_from(1:15)
  gdp <- quarters_from(1:4)
  expect_equal(nc_align(gdp, x = x, months = 1)$data$x, c(1, 4, 7, 10, 13))
  expect_equal(nc_align(gdp, x = x, months = 2)$data$x, c(1.5, 4.5, 7.5, 10.5, 13.5))
  expect_error(nc_align(gdp, x = x, months = 4), "at most 3")
  expect_error(nc_align(gdp, x = x, months = 0), "months")
  expect_error(nc_align(gdp, x = x, months = 1.5), "whole number")
})

test_that("transform compares the known months with the whole quarter before", {
  level <- c(100, 104, 108, 110, 112, 111, 115, 90, 95, 120, 118, 119, 130)
  x <- months_from(level)
  gdp <- quarters_from(1:4)
  q <- c(312, 333, 300, 357) / 3
  a <- suppressMessages(nc_align(gdp, x = x, transform = "log_diff"))
  expect_equal(a$data$x, c(NA, 100 * log(c(110, 115, 120, 130) / q)))
  a <- suppressMessages(nc_align(gdp, x = x, transform = "diff"))
  expect_equal(a$data$x, c(NA, c(110, 115, 120, 130) - q))

  # Whole quarters give the same as averaging and then taking growth rates
  a <- nc_align(gdp, x = x[1:12, ], transform = "log_diff")
  expect_equal(a$data$x[-1], nc_transform(nc_aggregate(x[1:12, ]), "log_diff")$value)

  # One transformation for each indicator
  a <- suppressMessages(nc_align(gdp, x = x, rate = x, transform = c(x = "log_diff")))
  expect_equal(a$data$rate, level[c(1, 4, 7, 10, 13)])
  expect_error(nc_align(gdp, x = x, transform = c(y = "diff")), "not an indicator")
  expect_error(nc_align(gdp, x = x, transform = "percent"), "log_diff")
  expect_error(nc_align(gdp, x = x, y = x, transform = c("diff", "log_diff")), "Name")
  expect_error(nc_align(gdp, x = x, transform = "log_diff", agg_fun = sum), "averages")
  x$value[2] <- 0
  expect_no_error(suppressMessages(nc_align(gdp, x = x, transform = "log_diff")))
  x$value <- x$value - 100
  expect_error(suppressMessages(nc_align(gdp, x = x, transform = "log_diff")), "above zero.*x")
})

test_that("a quarter without data before it has no growth rate", {
  x <- months_from(1:12)[-(4:6), ]
  a <- suppressMessages(nc_align(quarters_from(1:4), x = x, transform = "diff"))
  expect_equal(a$data$x, c(NA, NA, NA, 3))
})

test_that("daily, quarterly and end-of-month data are cut in the same way", {
  days <- data.frame(date = seq(as.Date("2020-01-01"), as.Date("2021-02-10"), by = "day"))
  days$value <- as.numeric(days$date - as.Date("2020-01-01"))
  gdp <- quarters_from(1:4)
  a <- suppressMessages(nc_align(gdp, x = days))
  # 41 days of the quarter
  expect_equal(a$data$x_n_months, rep(41, 5))
  expect_equal(a$data$x[1], mean(0:40))
  expect_equal(a$months_used, c(x = 2))

  # A quarterly series covers the quarter, whichever of its months it is dated
  expect_no_message(a <- nc_align(gdp, x = quarters_from(1:5)))
  expect_equal(a$data$x, 1:5)
  # ...and three months of a year
  years <- data.frame(date = as.Date(c("2020-01-01", "2021-01-01")), value = 1:2)
  expect_message(a <- nc_align(years, x = quarters_from(1:9)), "x \\(3 of 12\\)")
  expect_equal(a$data$x, c(1, 5, 9))

  ends <- data.frame(date = seq(as.Date("2020-02-01"), by = "month", length.out = 13) - 1,
                     value = 1:13)
  a <- suppressMessages(nc_align(gdp, x = ends))
  expect_equal(a$data$x, c(1, 4, 7, 10, 13))
})

test_that("intervals hold the true value as often as they say, early in the quarter", {
  skip_on_cran()
  set.seed(42)
  held <- function(months = NULL) {
    mean(replicate(400, {
      g <- rnorm(3 * 61)
      x <- colMeans(matrix(g, 3))
      y <- x + rnorm(61, sd = 0.3)
      gdp <- quarters_from(y[1:60], "2000-01-01")
      a <- nc_align(gdp, x = months_from(g[1:181], "2000-01-01"), months = months)
      r <- nc_bridge(target ~ x, a, ar_order = 0)
      y[61] >= r$ci_lower && y[61] <= r$ci_upper
    }))
  }
  expect_gt(suppressMessages(held()), 0.91)
  # Fitted to complete quarters, as in 0.1.1
  expect_lt(suppressMessages(held(months = 3)), 0.75)
})

# --- Data that come more than once a month ---

dated <- function(date, value = sin(as.numeric(date))) data.frame(date = date, value = value)
day_of_quarter <- function(date) {
  first <- as.Date(cut(date, "quarter"))
  as.numeric(date - first) + 1
}
# GDP to the end of 2015, so that the first quarter of 2016 is nowcast
gdp_to_2015 <- quarters_from(1:24, "2010-01-01")

test_that("daily data are cut at the same day until the last day of the quarter", {
  days <- dated(seq(as.Date("2010-01-01"), as.Date("2016-03-31"), by = "day"))
  day <- day_of_quarter(days$date)
  # One day into the second and third months, and one day before the end
  for (end in c("2016-01-01", "2016-02-01", "2016-02-29", "2016-03-01", "2016-03-30")) {
    n <- day_of_quarter(as.Date(end))
    expect_message(
      a <- nc_align(gdp_to_2015, x = days[days$date <= as.Date(end), ]),
      paste0("x \\(first ", n, " days\\)")
    )
    expect_equal(a$data$x_n_months, rep(n, 25))
    expect_equal(a$data$x, as.vector(tapply(
      days$value[day <= n], format(as.Date(cut(days$date[day <= n], "quarter"))), mean
    )))
  }
  expect_equal(a$months_used, c(x = 3))
  # The quarter is over, so whole quarters are used and there is nothing to say
  expect_no_message(a <- nc_align(gdp_to_2015, x = days))
  expect_equal(range(a$data$x_n_months), c(90, 92))
})

test_that("weekly data use the same number of weeks of every quarter", {
  weeks <- dated(seq(as.Date("2010-01-06"), as.Date("2016-03-30"), by = "week"))
  ends <- weeks$date[weeks$date >= as.Date("2016-01-01")]
  for (k in seq_along(ends)[-length(ends)]) {
    a <- suppressMessages(nc_align(gdp_to_2015, x = weeks[weeks$date <= ends[k], ]))
    expect_equal(a$data$x_n_months, rep(k, 25))
  }
  # The next value is due in April
  expect_no_message(a <- nc_align(gdp_to_2015, x = weeks))
  expect_equal(range(a$data$x_n_months), c(12, 14))

  # Fortnightly data too: they come more than once a month
  a <- suppressMessages(nc_align(
    gdp_to_2015, x = dated(seq(as.Date("2010-01-06"), as.Date("2016-03-02"), by = "14 days"))
  ))
  expect_equal(a$data$x_n_months, rep(4, 25))
})

test_that("a quarter of working days is over when only a weekend is left", {
  days <- seq(as.Date("2010-01-01"), as.Date("2019-03-29"), by = "day")
  days <- dated(days[!format(days, "%u") %in% c("6", "7")])
  gdp <- quarters_from(1:36, "2010-01-01")
  # 29 March 2019 is a Friday
  expect_no_message(a <- nc_align(gdp, x = days))
  expect_gt(max(a$data$x_n_months), 60)
  # The day before, one value is still to come
  expect_message(a <- nc_align(gdp, x = days[days$date < as.Date("2019-03-29"), ]),
                 "first 87 days")
  # A holiday on the last working day costs a day or two and no more
  easter <- days[days$date <= as.Date("2018-03-29"), ]
  expect_message(a <- nc_align(gdp[1:32, ], x = easter), "first 88 days")
  expect_gt(min(a$data$x_n_months), 59)
})

test_that("nothing from later in a quarter is used for the earlier ones", {
  for (step in c("day", "week")) {
    x <- dated(seq(as.Date("2010-01-01"), as.Date("2016-03-04"), by = step))
    # Whole weeks of weekly data end on the 70th day
    late <- day_of_quarter(x$date) > if (step == "day") 64 else 70
    changed <- transform(x, value = ifelse(late, 1000, value))
    expect_gt(sum(late), 50)
    expect_equal(suppressMessages(nc_align(gdp_to_2015, x = x))$data,
                 suppressMessages(nc_align(gdp_to_2015, x = changed))$data)
  }
})

test_that("monthly data on a daily calendar are still monthly", {
  m <- months_from(sin(1:75), "2010-01-01")
  padded <- merge(dated(seq(as.Date("2010-01-01"), as.Date("2016-03-31"), by = "day"))["date"],
                  m, all.x = TRUE)
  expect_equal(nc_align(gdp_to_2015, x = padded)$data, nc_align(gdp_to_2015, x = m)$data)
  # 1 May is the 31st day of its quarter and 1 February the 32nd
  gdp <- quarters_from(1:25, "2010-01-01")
  may <- months_from(sin(1:77), "2010-01-01")
  padded <- merge(dated(seq(as.Date("2010-01-01"), as.Date("2016-05-20"), by = "day"))["date"],
                  may, all.x = TRUE)
  expect_equal(suppressMessages(nc_align(gdp, x = padded))$data,
               suppressMessages(nc_align(gdp, x = may))$data)
})

test_that("a short first quarter of days is not taken for missing data", {
  set.seed(1)
  days <- dated(seq(as.Date("2010-01-01"), as.Date("2015-03-31"), by = "day"))
  days$value <- rnorm(nrow(days))
  a <- nc_align(quarters_from(rnorm(20), "2010-01-01"), x = days)
  expect_equal(a$data$x_n_months[21], 90)
  said <- capture_messages(nc_bridge(target ~ x, a))
  expect_false(any(grepl("fewer observations", said)))
  # Whole quarters by hand, with one day of March: that is missing data
  a <- nc_align(quarters_from(rnorm(20), "2010-01-01"), months = 3,
                x = days[days$date <= as.Date("2015-03-01"), ])
  expect_message(nc_bridge(target ~ x, a), "too narrow")
})

test_that("intervals hold the true value one day into the last month", {
  skip_on_cran()
  set.seed(42)
  dates <- seq(as.Date("2010-01-01"), as.Date("2015-03-31"), by = "day")
  quarter <- format(as.Date(cut(dates, "quarter")))
  now <- dates <= as.Date("2015-03-01")
  held <- function(months = NULL) {
    mean(replicate(150, {
      g <- as.numeric(stats::filter(rnorm(length(dates)), 0.3, "recursive"))
      x <- as.vector(tapply(g, quarter, mean))
      y <- x + rnorm(21, sd = 0.5 * sd(x))
      a <- nc_align(quarters_from(y[1:20], "2010-01-01"), x = dated(dates, g)[now, ],
                    months = months)
      r <- nc_bridge(target ~ x, a, ar_order = 0)
      y[21] >= r$ci_lower && y[21] <= r$ci_upper
    }))
  }
  expect_gt(suppressMessages(held()), 0.9)
  # Fitted to whole quarters, as before
  expect_lt(suppressMessages(held(months = 3)), 0.85)
})

# --- Months missing from the quarter or the one before ---

test_that("a change needs every month of both quarters", {
  # Growth of 1 per cent a month, so 2.5 for two months against a whole quarter
  level <- months_from(100 * exp(0.01 * 0:16), "2019-01-01")
  gdp <- quarters_from(1:5, "2019-01-01")
  growth <- function(drop, months = NULL) {
    x <- level[!level$date %in% as.Date(drop), ]
    suppressMessages(nc_align(gdp, x = x, transform = "log_diff", months = months))$data$x
  }
  expect_equal(growth(character())[6], 2.5, tolerance = 0.01)
  # First, middle or last month of the quarter before
  for (drop in c("2020-01-01", "2020-02-01", "2020-03-01")) {
    expect_true(is.na(growth(drop)[6]))
    expect_equal(growth(drop)[2:4], growth(character())[2:4])
  }
  expect_true(is.na(growth("2020-03-01", months = 1)[6]))
  # A month missing from the quarter itself, inside the cut-off
  expect_true(is.na(growth("2020-04-01")[6]))
  expect_true(is.na(growth("2019-05-01")[2]))
  # A month after the cut-off does not matter to its own quarter, but does to the next
  expect_equal(growth("2019-06-01")[2], growth(character())[2])
  expect_true(is.na(growth("2019-06-01")[3]))

  gap <- level[level$date != as.Date("2020-03-01"), ]
  expect_message(nc_align(gdp, x = gap, transform = "log_diff"),
                 "x \\(2020-04-01\\).*lacks a month")
  expect_message(nc_align(gdp, x = gap, transform = "diff"), "x \\(2020-04-01\\)")
  # A name is not run as code
  expect_message(nc_align(gdp, `{stop()}` = gap, transform = "diff"), "\\{stop\\(\\)\\}")
  # A blank is the same as a missing row
  blank <- transform(level, value = ifelse(date == as.Date("2020-03-01"), NA, value))
  expect_equal(suppressMessages(nc_align(gdp, x = blank, transform = "log_diff"))$data,
               suppressMessages(nc_align(gdp, x = gap, transform = "log_diff"))$data)
})

test_that("a series that begins or stops inside a quarter has no change from it", {
  gdp <- quarters_from(1:4)
  a <- suppressMessages(nc_align(gdp, x = months_from(101:111, "2020-02-01"),
                                 transform = "diff"))
  expect_equal(a$data$x, c(NA, NA, 3, 3))
  # Months still to come are not missing: the quarter after the one to be nowcast
  # has one so far, and so does the current one when whole quarters are asked for
  x <- months_from(101:113)
  expect_message(a <- nc_align(gdp[1:3, ], x = x, transform = "diff"), "fewer observations")
  expect_equal(a$data$x, c(NA, 3, 3, 3, 2))
  expect_message(a <- nc_align(gdp, x = x, transform = "diff", months = 3), "fewer observations")
  expect_equal(a$data$x, c(NA, 3, 3, 3, 2))
  # A hole before the last month is
  x <- months_from(101:114)[-13, ]
  a <- suppressMessages(nc_align(gdp, x = x, transform = "diff", months = 3))
  expect_equal(a$data$x, c(NA, 3, 3, 3, NA))
})

test_that("years, quarterly series and daily series need all their months too", {
  years <- data.frame(date = as.Date(c("2020-01-01", "2021-01-01")), value = 1:2)
  x <- months_from(1:30)
  a <- suppressMessages(nc_align(years, x = x, transform = "diff"))
  # Half of each year against the whole of the one before
  expect_equal(a$data$x, c(NA, 15.5 - 6.5, 27.5 - 18.5))
  a <- suppressMessages(nc_align(years, x = x[x$date != as.Date("2021-11-01"), ],
                                 transform = "diff"))
  expect_equal(is.na(a$data$x), c(TRUE, FALSE, TRUE))
  q <- quarters_from(1:9)
  a <- suppressMessages(nc_align(years, x = q[-7, ], transform = "diff"))
  expect_equal(is.na(a$data$x), c(TRUE, FALSE, TRUE))

  days <- dated(seq(as.Date("2020-01-01"), as.Date("2021-02-10"), by = "day"), 1:407)
  a <- suppressMessages(nc_align(quarters_from(1:4), x = days, transform = "diff"))
  expect_false(anyNA(a$data$x[-1]))
  no_november <- days[format(days$date, "%Y-%m") != "2020-11", ]
  a <- suppressMessages(nc_align(quarters_from(1:4), x = no_november, transform = "diff"))
  expect_equal(is.na(a$data$x), c(TRUE, FALSE, FALSE, FALSE, TRUE))
})

test_that("a survey that skips a month every quarter can say so", {
  x <- months_from(1:14)
  x <- x[!format(x$date, "%m") %in% c("03", "06", "09", "12"), ]
  a <- suppressMessages(nc_align(quarters_from(1:4), x = x, transform = "diff"))
  expect_true(all(is.na(a$data$x)))
  a <- suppressMessages(nc_align(quarters_from(1:4), x = x, transform = "diff",
                                 freq_ratio = 2))
  expect_equal(a$data$x, c(NA, 3, 3, 3, 3))
})

test_that("the message does not vouch for the interval when there are gaps", {
  gdp <- quarters_from(1:4)
  x <- months_from(1:14)
  expect_message(nc_align(gdp, x = x), "the interval allows for this")
  said <- capture_messages(nc_align(gdp, x = x[-5, ]))
  expect_match(said, "x \\(2 of 3\\)", all = FALSE)
  expect_match(said, "fewer observations", all = FALSE)
  expect_no_match(said, "allows for this")
  # Daily data without a month say so too
  days <- dated(seq(as.Date("2020-01-01"), as.Date("2021-03-01"), by = "day"))
  expect_message(nc_align(gdp, x = days[format(days$date, "%Y-%m") != "2020-07", ]),
                 "fewer observations")
})

test_that("a survey in two months of each quarter works with freq_ratio and months", {
  months <- seq(as.Date("2015-01-01"), by = "month", length.out = 37)
  survey <- data.frame(date = months, value = seq_along(months))
  survey <- survey[(as.POSIXlt(survey$date)$mon %% 3) < 2, ] # First two months of each
  gdp <- data.frame(date = seq(as.Date("2015-01-01"), by = "quarter", length.out = 12), value = 1:12)
  # January 2018 alone: every other quarter then uses its first month alone too
  one <- suppressMessages(nc_align(gdp, survey = survey, freq_ratio = 2, months = 1))
  expect_equal(one$data$survey, survey$value[c(TRUE, FALSE)])
  expect_equal(unname(one$data$survey_n_months), rep(1L, 13))
})

test_that("months keeps a quarterly indicator, whichever end of the quarter dates it", {
  starts <- seq(as.Date("2010-01-01"), by = "quarter", length.out = 24)
  ends <- seq(as.Date("2010-04-01"), by = "quarter", length.out = 24) - 1
  target <- data.frame(date = starts[1:23], value = rnorm(23))
  x <- rnorm(24)
  for (dates in list(starts, ends)) {
    for (m in 1:3) {
      q <- data.frame(date = dates, value = x)
      expect_no_message(a <- nc_align(target, q = q, months = m))
      expect_equal(a$data$q, x)
      expect_no_message(a <- nc_align(target, q = q, months = m, transform = "diff"))
      expect_equal(a$data$q, c(NA, diff(x)))
    }
  }
})
