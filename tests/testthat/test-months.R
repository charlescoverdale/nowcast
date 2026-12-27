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
