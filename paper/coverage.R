# How often do 95 per cent intervals hold the outcome when the quarter is not
# over? Simulated data, two ways of treating the earlier quarters:
#
#   same    the equation is fitted to the same months of every quarter
#   whole   it is fitted to whole quarters, and then given the months known
#
# Writes paper/tables/coverage.csv. Run from the package root, about a minute:
#
#   Rscript paper/coverage.R
#
# The intervals are worked out here for all runs at once, since the package takes
# one data set at a time. The first runs of every case are checked against it.

library(nowcast)
set.seed(2026)

quarters <- 60
runs <- 20000
checked <- 5
dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 3 * (quarters + 1))
known <- seq_len(quarters - 1)

# Simulated histories, one in each column of the results. "rate": the indicator
# is a monthly rate and the target depends on its quarterly average. "level": the
# indicator is a level that grows, by half a standard deviation of its monthly
# growth in the average month (US payrolls since 2002, without 2020), and the
# target depends on the growth of its quarterly average. `r2` is the share of the variance of the target that the
# indicator explains when the quarter is over.
simulate <- function(kind, rho, r2, seen) {
  n <- length(dates)
  g <- matrix(rnorm(n * runs, sd = sqrt(1 - rho^2)), n)
  g <- stats::filter(g, rho, "recursive", init = matrix(rnorm(runs), 1))
  value <- if (kind == "level") 100 * exp(apply(g + 0.5, 2, cumsum) / 100) else g
  by_quarter <- array(value, c(3, quarters + 1, runs))
  whole <- colMeans(by_quarter)
  first <- colMeans(by_quarter[seq_len(seen), , , drop = FALSE])
  before <- whole[-(quarters + 1), ]
  if (kind == "level") {
    x <- 100 * log(whole[-1, ] / before)
    x_seen <- 100 * log(first[-1, ] / before)
  } else {
    x <- whole[-1, ]
    x_seen <- first[-1, ]
  }
  sd_x <- apply(x, 2, sd)
  noise <- matrix(rnorm(quarters * runs), quarters)
  y <- x + noise * rep(sd_x * sqrt((1 - r2) / r2), each = quarters)
  list(value = value, x = x, x_seen = x_seen, y = y)
}

# 95 per cent prediction interval of a least-squares line, column by column
interval <- function(x, y, new_x) {
  n <- nrow(x)
  mean_x <- colMeans(x)
  dx <- x - rep(mean_x, each = n)
  sxx <- colSums(dx^2)
  slope <- colSums(dx * y) / sxx
  fit <- colMeans(y) + slope * (new_x - mean_x)
  e <- y - rep(colMeans(y), each = n) - dx * rep(slope, each = n)
  half <- qt(0.975, n - 2) *
    sqrt(colSums(e^2) / (n - 2) * (1 + 1 / n + (new_x - mean_x)^2 / sxx))
  cbind(fit - half, fit + half)
}

# The same interval from the package
from_package <- function(s, run, kind, seen, months) {
  target <- data.frame(date = dates[3 * known + 1], value = s$y[known, run])
  i <- seq_len(3 * quarters + seen)
  a <- nc_align(target, x = data.frame(date = dates[i], value = s$value[i, run]),
                months = months, transform = if (kind == "level") "log_diff")
  r <- nc_bridge(target ~ x, data = a, ar_order = 0)
  stopifnot(r$target_period == dates[3 * quarters + 1])
  c(r$ci_lower, r$ci_upper)
}

cases <- expand.grid(seen = 1:2, rho = c(0, 0.5, 0.9), kind = c("rate", "level"),
                     r2 = c(0.8, 0.5, 0.2), stringsAsFactors = FALSE)
held <- t(mapply(function(kind, rho, r2, seen) {
  s <- simulate(kind, rho, r2, seen)
  now <- s$x_seen[quarters, ]
  y <- s$y[known, ]
  same <- interval(s$x_seen[known, ], y, now)
  whole <- interval(s$x[known, ], y, now)
  for (run in seq_len(checked)) suppressMessages(stopifnot(
    all.equal(from_package(s, run, kind, seen, NULL), same[run, ]),
    all.equal(from_package(s, run, kind, seen, 3), whole[run, ])
  ))
  outcome <- s$y[quarters, ]
  inside <- function(ci) mean(outcome >= ci[, 1] & outcome <= ci[, 2])
  c(same = inside(same), whole = inside(whole))
}, cases$kind, cases$rho, cases$r2, cases$seen))

out <- data.frame(Indicator = cases$kind, R2 = cases$r2, Persistence = cases$rho,
                  Months = cases$seen, round(100 * held, 1), row.names = NULL)
write.csv(out, "paper/tables/coverage.csv", row.names = FALSE)
print(out)
