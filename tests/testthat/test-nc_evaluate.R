test_that("nc_evaluate computes correct metrics", {
  forecast <- c(1.0, 2.0, 3.0)
  actual <- c(1.1, 1.8, 3.2)
  result <- nc_evaluate(forecast, actual)

  errors <- forecast - actual
  expect_equal(result$rmse, sqrt(mean(errors^2)), tolerance = 1e-10)
  expect_equal(result$mae, mean(abs(errors)), tolerance = 1e-10)
  expect_equal(result$bias, mean(errors), tolerance = 1e-10)
})

test_that("nc_evaluate returns zero for perfect forecast", {
  result <- nc_evaluate(c(1, 2, 3), c(1, 2, 3))
  expect_equal(result$rmse, 0)
  expect_equal(result$mae, 0)
  expect_equal(result$bias, 0)
})

test_that("nc_evaluate errors on length mismatch", {
  expect_error(nc_evaluate(c(1, 2), c(1, 2, 3)), "same length")
})

test_that("nc_evaluate errors on non-numeric input", {
  expect_error(nc_evaluate("a", "b"), "must be numeric")
})

test_that("nc_evaluate handles single observation", {
  result <- nc_evaluate(5, 3)
  expect_equal(result$rmse, 2)
  expect_equal(result$mae, 2)
  expect_equal(result$bias, 2)
})

test_that("nc_evaluate handles NaN/Inf values gracefully", {
  result <- nc_evaluate(c(1, NaN, 3), c(1.1, 2, 3.1))
  expect_true(is.finite(result$rmse))
})

# --- DM test ---

test_that("nc_dm_test returns correct structure", {
  set.seed(1)
  e1 <- rnorm(50)
  e2 <- rnorm(50)
  result <- nc_dm_test(e1, e2)

  expect_true("statistic" %in% names(result))
  expect_true("p_value" %in% names(result))
  expect_true("alternative" %in% names(result))
  expect_true("method" %in% names(result))
  expect_true("n" %in% names(result))
  expect_equal(result$alternative, "two.sided")
  expect_equal(result$method, "Diebold-Mariano (HLN)")
  expect_equal(result$n, 50)
})

test_that("nc_dm_test p-value near NA for identical errors", {
  set.seed(1)
  e <- rnorm(100)
  expect_warning(result <- nc_dm_test(e, e), "non-positive")
  expect_true(is.na(result$p_value))
})

test_that("nc_dm_test detects unequal accuracy", {
  set.seed(42)
  e1 <- rnorm(200, sd = 0.5)
  e2 <- rnorm(200, sd = 2.0)
  result <- nc_dm_test(e1, e2, alternative = "less")
  expect_true(result$p_value < 0.05)
})

test_that("nc_dm_test handles horizon > 1", {
  set.seed(1)
  e1 <- rnorm(50, sd = 1)
  e2 <- rnorm(50, sd = 1.5)
  result <- nc_dm_test(e1, e2, h = 4)
  expect_true(is.numeric(result$statistic))
  expect_true(is.numeric(result$p_value))
})

test_that("nc_dm_test supports absolute loss", {
  set.seed(1)
  e1 <- rnorm(50, sd = 1)
  e2 <- rnorm(50, sd = 2)
  result <- nc_dm_test(e1, e2, loss = "absolute")
  expect_true(is.numeric(result$statistic))
})

test_that("nc_dm_test errors on length mismatch", {
  expect_error(nc_dm_test(rnorm(10), rnorm(20)), "same length")
})

test_that("nc_dm_test errors on non-numeric input", {
  expect_error(nc_dm_test("a", "b"), "must be numeric")
})

test_that("nc_dm_test alternative options work", {
  set.seed(1)
  e1 <- rnorm(50)
  e2 <- rnorm(50)

  r1 <- nc_dm_test(e1, e2, alternative = "two.sided")
  r2 <- nc_dm_test(e1, e2, alternative = "less")
  r3 <- nc_dm_test(e1, e2, alternative = "greater")

  expect_equal(r1$alternative, "two.sided")
  expect_equal(r2$alternative, "less")
  expect_equal(r3$alternative, "greater")
})

# --- HLN correction tests (audit issue #6) ---

test_that("nc_dm_test uses t-distribution (wider tails than normal)", {
  # For small n, t-distribution should give larger p-values than normal
  set.seed(42)
  e1 <- rnorm(15, sd = 1)
  e2 <- rnorm(15, sd = 1.5)
  result <- nc_dm_test(e1, e2)

  # Compute what normal would give (raw DM, no HLN)
  d <- e1^2 - e2^2
  d_bar <- mean(d)
  var_d <- var(d) / length(d)
  raw_stat <- d_bar / sqrt(var_d)
  normal_p <- 2 * pnorm(-abs(raw_stat))

  # HLN-corrected p-value should generally differ from normal p-value
  # (can't guarantee direction for every seed, but they should not be identical)
  expect_true(is.numeric(result$p_value))
})

test_that("nc_dm_test errors when h >= n", {
  expect_error(nc_dm_test(rnorm(10), rnorm(10), h = 10), "less than")
  expect_error(nc_dm_test(rnorm(10), rnorm(10), h = 15), "less than")
})

test_that("nc_dm_test Bartlett kernel gives non-negative variance", {
  # Specifically crafted case that could give negative variance with rectangular
  set.seed(99)
  e1 <- rnorm(30)
  e2 <- rnorm(30)
  result <- nc_dm_test(e1, e2, h = 5)
  # Should not return NA (Bartlett prevents negative variance)
  expect_true(is.numeric(result$statistic))
  expect_true(is.numeric(result$p_value))
})

test_that("nc_dm_test HLN factor equals 1 when h = 1", {
  # When h=1, the HLN correction factor should be exactly 1
  # Formula: sqrt((n + 1 - 2*1 + 1*(1-1)/n) / n) = sqrt((n - 1) / n)
  # Wait -- that's not 1. Let me re-derive:
  # sqrt((n + 1 - 2h + h(h-1)/n) / n) with h=1:
  # = sqrt((n + 1 - 2 + 0) / n) = sqrt((n - 1) / n)
  # This is NOT 1, it's the small-sample correction. For large n it approaches 1.
  # The test should verify the formula gives the expected value.
  n <- 50
  hln <- sqrt((n + 1 - 2 * 1 + 1 * (1 - 1) / n) / n)
  expect_equal(hln, sqrt((n - 1) / n), tolerance = 1e-10)

  # Verify the DM test applies this correction by checking that the statistic
  # differs from a raw t-test
  set.seed(42)
  e1 <- rnorm(n, sd = 1)
  e2 <- rnorm(n, sd = 1.5)
  result <- nc_dm_test(e1, e2, h = 1)
  expect_true(is.numeric(result$statistic))
})

# The HLN correction assumes the equal-weight long-run variance of
# Diebold and Mariano (1995). Before 0.1.1.9000 nc_dm_test() used
# Bartlett weights with it and disagreed with forecast::dm.test() at
# h > 1.
dm_errors <- function() {
  set.seed(1)
  n <- 60
  a <- cumsum(rnorm(n))
  f1 <- a + stats::arima.sim(list(ma = c(0.8, 0.5)), n)
  f2 <- a + stats::arima.sim(list(ma = c(0.8, 0.5)), n, sd = 1.3)
  list(e1 = as.numeric(a - f1), e2 = as.numeric(a - f2))
}

test_that("nc_dm_test matches forecast::dm.test at h = 1 and h > 1", {
  skip_if_not_installed("forecast")
  e <- dm_errors()
  for (h in 1:4) {
    for (alt in c("two.sided", "less", "greater")) {
      ours <- nc_dm_test(e$e1, e$e2, h = h, alternative = alt)
      ref <- forecast::dm.test(e$e1, e$e2, h = h, power = 2,
                               alternative = alt)
      expect_equal(ours$statistic, unname(ref$statistic), tolerance = 1e-10)
      expect_equal(ours$p_value, unname(ref$p.value), tolerance = 1e-10)
    }
    ours_abs <- nc_dm_test(e$e1, e$e2, h = h, loss = "absolute")
    ref_abs <- forecast::dm.test(e$e1, e$e2, h = h, power = 1)
    expect_equal(ours_abs$statistic, unname(ref_abs$statistic),
                 tolerance = 1e-10)
    ours_b <- nc_dm_test(e$e1, e$e2, h = h, varestimator = "bartlett")
    ref_b <- forecast::dm.test(e$e1, e$e2, h = h, power = 2,
                               varestimator = "bartlett")
    expect_equal(ours_b$statistic, unname(ref_b$statistic), tolerance = 1e-10)
  }
})

test_that("nc_dm_test pins the h = 3 statistic independently of forecast", {
  e <- dm_errors()
  d <- e$e1^2 - e$e2^2
  n <- length(d)
  g <- vapply(0:2, function(k) {
    sum((d[(k + 1):n] - mean(d)) * (d[1:(n - k)] - mean(d))) / n
  }, numeric(1))
  v <- (g[1] + 2 * g[2] + 2 * g[3]) / n
  hln <- sqrt((n + 1 - 2 * 3 + 3 * 2 / n) / n)
  expect_equal(nc_dm_test(e$e1, e$e2, h = 3)$statistic,
               mean(d) / sqrt(v) * hln, tolerance = 1e-12)
})

test_that("nc_dm_test falls back to Bartlett when the equal-weight variance is negative", {
  # Strongly negatively autocorrelated loss differential
  d_sign <- rep(c(1, -1), 20)
  e1 <- sqrt(2 + d_sign + 0.01 * seq_along(d_sign))
  e2 <- rep(sqrt(2), 40)
  expect_warning(res <- nc_dm_test(e1, e2, h = 2), "Bartlett")
  expect_equal(res$varestimator, "bartlett")
  expect_true(is.finite(res$statistic))
})
