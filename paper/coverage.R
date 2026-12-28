# How often do 95 per cent intervals hold the outcome when the quarter is not
# over? Simulated data, two ways of treating the earlier quarters. Writes
# paper/tables/coverage.csv. Run from the package root. Takes about 20 minutes.
# With 2,000 runs a figure can be out by two or three points: 20,000 runs give
# 51 per cent, not 47.5, for the first case.
#
#   Rscript paper/coverage.R

library(nowcast)
set.seed(2026)

quarters <- 60
runs <- 2000
dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 3 * (quarters + 1))

# One simulated history. "rate": the indicator is a monthly rate and the target
# depends on its quarterly average. "level": the indicator is a level with
# growth g, and the target depends on the growth of its quarterly average.
# The noise has half the standard deviation of the indicator's own effect.
run <- function(kind, rho, seen) {
  # arima.sim() warns, without effect, when rho is 0
  g <- as.numeric(suppressWarnings(
    arima.sim(list(ar = rho), length(dates), sd = sqrt(1 - rho^2))
  ))
  if (kind == "level") {
    value <- 100 * exp(cumsum(g) / 100)
    x <- 100 * diff(log(colMeans(matrix(value, 3))))
  } else {
    value <- g
    x <- colMeans(matrix(value, 3))[-1]
  }
  y <- x + rnorm(quarters, sd = 0.5 * sd(x))
  known <- seq_len(quarters - 1)
  target <- data.frame(date = dates[3 * known + 1], value = y[known])
  months <- seq_len(3 * quarters + seen)
  indicator <- data.frame(date = dates[months], value = value[months])

  inside <- function(cut) {
    a <- nc_align(target, x = indicator, months = cut,
                  transform = if (kind == "level") "log_diff")
    r <- nc_bridge(target ~ x, data = a, ar_order = 0)
    stopifnot(r$target_period == dates[3 * quarters + 1])
    y[quarters] >= r$ci_lower && y[quarters] <= r$ci_upper
  }
  # months = 3 fits the equation to whole quarters
  c(same = inside(NULL), whole = inside(3))
}

cases <- expand.grid(seen = 1:2, rho = c(0, 0.5, 0.9), kind = c("rate", "level"),
                     stringsAsFactors = FALSE)
held <- t(mapply(function(kind, rho, seen) {
  rowMeans(suppressMessages(replicate(runs, run(kind, rho, seen))))
}, cases$kind, cases$rho, cases$seen))
out <- data.frame(Indicator = cases$kind, Persistence = cases$rho,
                  Months = cases$seen, round(100 * held, 1), row.names = NULL)
write.csv(out, "paper/tables/coverage.csv", row.names = FALSE)
print(out)
