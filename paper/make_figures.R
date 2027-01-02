# Draws the five figures and writes the three tables of the nowcast paper.
#
# Data: paper/data holds the FRED series as downloaded in April 2026, except
# consumer sentiment (UMCSENT). The University of Michigan holds the copyright
# in that series, so it is downloaded from FRED when the file is not there, and
# cut to the months available in April 2026. Its past values are not revised.
# Run from the package root: Rscript paper/make_figures.R
# Set NOWCAST_PAPER to use another copy of this folder.

suppressPackageStartupMessages({
  if (requireNamespace("devtools", quietly = TRUE) && file.exists("DESCRIPTION")) {
    devtools::load_all(".", quiet = TRUE)
  } else {
    library(nowcast)
  }
  library(ggplot2)
  library(showtext)
})

paper <- Sys.getenv("NOWCAST_PAPER", "paper")
fig_dir <- file.path(paper, "figures")
tab_dir <- file.path(paper, "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

font_add("HelveticaNeue",
         regular = "/System/Library/Fonts/Helvetica.ttc",
         bold = "/System/Library/Fonts/Helvetica.ttc",
         italic = "/System/Library/Fonts/Helvetica.ttc")
showtext_auto()
showtext_opts(dpi = 300)

ok_blue <- "#0072B2"
ok_red  <- "#D55E00"
fam <- "HelveticaNeue"

theme_wp <- function(base_size = 10) {
  theme_bw(base_size = base_size, base_family = fam) +
    theme(
      panel.border = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey85"),
      axis.line = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks.length = unit(2.5, "pt"),
      axis.text = element_text(size = base_size, colour = "grey20"),
      axis.title = element_text(size = base_size, colour = "grey20"),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1, family = fam),
      legend.key.height = unit(10, "pt"),
      legend.key.width = unit(22, "pt"),
      legend.margin = margin(4, 0, 0, 0),
      plot.margin = margin(6, 10, 6, 6)
    )
}
save_fig <- function(name, plot, height) {
  ggsave(file.path(fig_dir, name), plot, width = 5.5, height = height,
         device = cairo_pdf)
}
percent <- function(x) paste0(x, "%")

# --- Data -------------------------------------------------------------------
umcsent <- file.path(paper, "data", "UMCSENT.csv")
if (!file.exists(umcsent)) {
  download.file("https://fred.stlouisfed.org/graph/fredgraph.csv?id=UMCSENT",
                umcsent, quiet = TRUE)
  d <- read.csv(umcsent)
  write.csv(d[as.Date(d$observation_date) <= as.Date("2026-02-01"), ], umcsent,
            row.names = FALSE, quote = FALSE)
}
read_fred <- function(id, from = as.Date("2001-10-01")) {
  d <- read.csv(file.path(paper, "data", paste0(id, ".csv")))
  d <- data.frame(date = as.Date(d$observation_date),
                  value = suppressWarnings(as.numeric(d[[id]])))
  d[d$date >= from & !is.na(d$value), ]
}
gdp       <- read_fred("GDPC1")    # real GDP, quarterly
retail    <- read_fred("RSAFS")    # retail sales, nominal, monthly
indpro    <- read_fred("INDPRO")   # industrial production, monthly
payrolls  <- read_fred("PAYEMS")   # nonfarm payrolls, monthly
sentiment <- read_fred("UMCSENT")  # consumer sentiment, monthly

gdp_growth <- nc_transform(gdp, "log_diff")

# Average the levels to quarters, then take growth rates. `months` is the number
# of months used from every quarter. The default follows the data: at download,
# two for retail sales and sentiment and three for the others.
align <- function(months = NULL) {
  nc_align(gdp_growth, retail = retail, indpro = indpro, payrolls = payrolls,
           sentiment = sentiment, months = months,
           transform = c(retail = "log_diff", indpro = "log_diff",
                         payrolls = "log_diff", sentiment = "diff"))
}
aligned <- align(3)
aligned_now <- align()

# The other order, as in the April 2026 version of the paper: monthly growth
# rates first, then their average over the quarter
aligned_mg <- nc_align(gdp_growth, retail = nc_transform(retail, "log_diff"),
                       indpro = nc_transform(indpro, "log_diff"),
                       payrolls = nc_transform(payrolls, "log_diff"),
                       sentiment = nc_transform(sentiment, "diff"), months = 3)

# --- Backtests --------------------------------------------------------------
all_four <- target ~ retail + indpro + payrolls + sentiment
run <- function(formula, data = aligned, ...) {
  suppressMessages(nc_backtest(formula, data, start = 40, ...))
}
bt <- list(
  mean     = run(target ~ 1, ar_order = 0),
  ar1      = run(target ~ 1),
  bridge   = run(all_four),
  no_ar    = run(all_four, ar_order = 0),
  two      = run(target ~ retail + indpro),
  other    = run(target ~ payrolls + sentiment),
  rolling  = run(all_four, window = "rolling", window_size = 40),
  monthly  = run(all_four, data = aligned_mg),
  one      = run(all_four, data = align(1)),
  two_mth  = run(all_four, data = align(2)),
  now      = run(all_four, data = aligned_now)
)
dates <- bt$bridge$results$date
stopifnot(all(vapply(bt, function(b) identical(b$results$date, dates), NA)))
in_2020 <- format(dates, "%Y") == "2020"
rmse <- function(b, keep = TRUE) sqrt(mean(b$results$error[keep]^2))

# --- Figure 1: which months each series had when the data were downloaded ---
months <- seq(as.Date("2025-04-01"), as.Date("2026-03-01"), by = "month")
series <- list(`Retail sales` = retail, `Industrial production` = indpro,
               `Nonfarm payrolls` = payrolls, `Consumer sentiment` = sentiment)
df1 <- do.call(rbind, lapply(names(series), function(nm) {
  data.frame(series = nm, month = months,
             available = months %in% series[[nm]]$date)
}))
df1$series <- factor(df1$series, levels = rev(names(series)))
df1$available <- factor(df1$available, c(TRUE, FALSE),
                        c("Published", "Not yet published"))
df1$label <- factor(format(df1$month, "%b\n%Y"), unique(format(months, "%b\n%Y")))
p1 <- ggplot(df1, aes(label, series, fill = available)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_manual(values = c(Published = ok_blue,
                               `Not yet published` = "grey85")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = NULL, y = NULL) +
  theme_wp() +
  theme(axis.text.x = element_text(size = 7.5), axis.ticks = element_blank(),
        axis.line = element_blank(), panel.grid.major.y = element_blank())
save_fig("fig1_ragged_edge.pdf", p1, 2.3)

# --- Figure 2: nowcast against realised growth ------------------------------
r <- bt$bridge$results
lab2 <- c("Realised GDP growth", "Bridge-equation nowcast")
df2 <- data.frame(date = rep(r$date, 2), value = c(r$actual, r$nowcast),
                  series = factor(rep(lab2, each = nrow(r)), lab2))
p2 <- ggplot(df2, aes(date, value, colour = series, linetype = series)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey60") +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("grey30", ok_blue)) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Quarterly GDP growth") +
  theme_wp() +
  theme(legend.key.width = unit(38, "pt"))  # room for the long dash
save_fig("fig2_backtest.pdf", p2, 3.2)

# --- Figure 3: expanding and rolling windows --------------------------------
lab3 <- c("Expanding", "Rolling (40 quarters)")
df3 <- data.frame(date = rep(dates, 2),
                  error = c(bt$bridge$results$error, bt$rolling$results$error),
                  window = factor(rep(lab3, each = length(dates)), lab3))
p3 <- ggplot(df3, aes(date, error, colour = window, linetype = window)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey50") +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = c(ok_blue, ok_red)) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Nowcast minus realised growth") +
  theme_wp() +
  theme(legend.key.width = unit(34, "pt"))  # room for the long dash
save_fig("fig3_window.pdf", p3, 3.2)

# --- Figure 4: coefficients of the indicators -------------------------------
now <- nc_bridge(all_four, aligned_now)
ci <- confint(now$model)
ind <- c(retail = "Retail sales", indpro = "Industrial production",
         payrolls = "Nonfarm payrolls", sentiment = "Consumer sentiment")
df4 <- data.frame(var = factor(ind, rev(ind)), est = coef(now$model)[names(ind)],
                  lo = ci[names(ind), 1], hi = ci[names(ind), 2])
p4 <- ggplot(df4, aes(est, var)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey50") +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.2,
                colour = ok_blue, linewidth = 0.5) +
  geom_point(colour = ok_blue, size = 2.5) +
  labs(x = "Coefficient, with 95% confidence interval", y = NULL) +
  theme_wp()
save_fig("fig4_coefficients.pdf", p4, 2.3)

# --- Figure 5: order of averaging, with Diebold-Mariano tests ----------------
dm_all <- nc_dm_test(bt$monthly$results$error, bt$bridge$results$error)
dm_ex  <- nc_dm_test(bt$monthly$results$error[!in_2020],
                     bt$bridge$results$error[!in_2020])
lab5 <- c("Average the monthly growth rates", "Growth of the quarterly average")
grp <- c(sprintf("All %d quarters\nDM = %.2f, p = %.2f", length(dates),
                 dm_all$statistic, dm_all$p_value),
         sprintf("%d quarters without 2020\nDM = %.2f, p = %.2f", sum(!in_2020),
                 dm_ex$statistic, dm_ex$p_value))
df5 <- data.frame(
  method = factor(rep(lab5, 2), lab5), sample = factor(rep(grp, each = 2), grp),
  rmse = c(rmse(bt$monthly), rmse(bt$bridge),
           rmse(bt$monthly, !in_2020), rmse(bt$bridge, !in_2020))
)
p5 <- ggplot(df5, aes(sample, rmse, fill = method)) +
  geom_col(position = position_dodge(0.72), width = 0.66) +
  geom_text(aes(label = sprintf("%.2f", rmse)), vjust = 1.6, size = 3.2,
            family = fam, colour = "white", position = position_dodge(0.72)) +
  scale_fill_manual(values = c(ok_red, ok_blue)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = "Root-mean-squared error") +
  theme_wp()
save_fig("fig5_dm.pdf", p5, 3.2)

# --- Tables -----------------------------------------------------------------
rows <- c(mean = "Historical mean", ar1 = "AR(1), no indicators",
          bridge = "Bridge, four indicators and AR(1)",
          no_ar = "Bridge, four indicators, no AR term",
          two = "Bridge, retail and industrial production",
          other = "Bridge, payrolls and sentiment",
          monthly = "Bridge, averaging monthly growth rates")
metrics <- do.call(rbind, lapply(names(rows), function(n) {
  m <- bt[[n]]$metrics
  data.frame(Specification = rows[[n]], RMSE = m$rmse, MAE = m$mae,
             Bias = m$bias, ex2020 = rmse(bt[[n]], !in_2020))
}))
metrics[-1] <- lapply(metrics[-1], round, 3)
write.csv(metrics, file.path(tab_dir, "metrics.csv"), row.names = FALSE)

covered <- function(b) with(b$results, actual >= ci_lower & actual <= ci_upper)
by_month <- do.call(rbind, lapply(c("one", "two_mth", "bridge"), function(n) {
  data.frame(rmse = rmse(bt[[n]]), ex2020 = rmse(bt[[n]], !in_2020),
             covered = sum(covered(bt[[n]])))
}))
# One or two months fed into an equation fitted to whole quarters, as nc_align()
# did before
mismatch <- do.call(rbind, lapply(1:2, function(m) {
  early <- align(m)$data
  full <- aligned$data
  p <- t(vapply(match(dates, full$date), function(i) {
    f <- suppressMessages(nc_bridge(all_four, full[seq_len(i - 1), ],
                                    newdata = early[i, ]))
    c(f$nowcast, f$ci_lower, f$ci_upper)
  }, numeric(3)))
  y <- r$actual
  data.frame(rmse = sqrt(mean((p[, 1] - y)^2)),
             ex2020 = sqrt(mean((p[!in_2020, 1] - y[!in_2020])^2)),
             covered = sum(y >= p[, 2] & y <= p[, 3]))
}))
by_month <- rbind(by_month, mismatch)
by_month <- cbind(
  Months = c("One", "Two", "Three", "One, equation fitted to whole quarters",
             "Two, equation fitted to whole quarters"),
  round(by_month, 3)
)
write.csv(by_month, file.path(tab_dir, "months.csv"), row.names = FALSE)

q <- r[in_2020, ]
pandemic <- data.frame(
  Quarter = paste("2020", paste0("Q", 1:4)),
  Realised = sprintf("%.1f", q$actual),
  Nowcast = sprintf("%.1f", q$nowcast),
  Interval = sprintf("%.1f to %.1f", q$ci_lower, q$ci_upper),
  Monthly = sprintf("%.1f", bt$monthly$results$nowcast[in_2020])
)
write.csv(pandemic, file.path(tab_dir, "pandemic.csv"), row.names = FALSE)

# --- Numbers quoted in the text ---------------------------------------------
cat("\n--- Numbers quoted in the paper\n")
print(metrics); print(pandemic); print(by_month)
k <- covered(bt$bridge)
cat(sprintf("intervals: %d of %d, %d of %d without 2020\n", sum(k), length(k),
            sum(k[!in_2020]), sum(!in_2020)))
cat(sprintf("as at April 2026: RMSE %.2f, %.2f without 2020\n", rmse(bt$now),
            rmse(bt$now, !in_2020)))
cat(sprintf("rolling RMSE %.2f, %.2f without 2020\n", rmse(bt$rolling),
            rmse(bt$rolling, !in_2020)))
print(cbind(dates[in_2020], bt$rolling$results[in_2020, 2:4]))
print(round(cbind(df4[-1], p = summary(now$model)$coefficients[names(ind), 4]), 3))
# The effect of one standard deviation of each indicator, with and without 2020
effects <- function(keep) {
  d <- model.frame(now$model)[keep, ]
  f <- lm(target ~ ., data = d)
  rbind(coefficient = coef(f)[names(ind)],
        `one sd` = coef(f)[names(ind)] * vapply(d[names(ind)], sd, 0),
        p = summary(f)$coefficients[names(ind), 4])
}
ordinary <- format(now$fitted_values$date, "%Y") != "2020"
cat("\nAll", length(ordinary), "quarters\n"); print(round(effects(TRUE), 3))
cat("Without 2020\n"); print(round(effects(ordinary), 3))
# How much of GDP growth the indicators explain when the quarter is over
full <- suppressMessages(nc_bridge(all_four, aligned))
k <- format(full$fitted_values$date, "%Y") != "2020"
cat("R-squared, whole quarters:", round(full$details$r_squared, 2), " without 2020:",
    round(summary(lm(target ~ ., data = model.frame(full$model)[k, ]))$r.squared, 2), "\n")
cat("AR term:", round(coef(now$model)[[".ar_1"]], 2), " n:", now$details$n_obs, "\n")
print(now)
spring <- as.Date("2020-04-01")
print(round(rbind(monthly = unlist(aligned_mg$data[aligned_mg$data$date == spring, names(ind)]),
                  quarterly = unlist(aligned$data[aligned$data$date == spring, names(ind)])), 1))
# How alike the two measures are, over the complete quarters outside 2020
k <- !is.na(aligned$data$target) & format(aligned$data$date, "%Y") != "2020"
cat("Correlation of the two measures:",
    round(diag(cor(aligned$data[k, names(ind)], aligned_mg$data[k, names(ind)])), 2), "\n")
print(nc_ragged_edge(nc_align(gdp_growth, retail = retail, indpro = indpro,
                              payrolls = payrolls, sentiment = sentiment)))
# Clark and West (2007), for a small model nested in a large one
cw <- function(small, large, keep = TRUE) {
  a <- small$results; b <- large$results
  f <- (a$error^2 - b$error^2 + (a$nowcast - b$nowcast)^2)[keep]
  t <- mean(f) / (sd(f) / sqrt(length(f)))
  sprintf("t = %.2f, p = %.3f", t, pnorm(-t))
}
cat("Clark-West, mean v bridge:", cw(bt$mean, bt$bridge), "| without 2020:",
    cw(bt$mean, bt$bridge, !in_2020), "\n")
cat("Clark-West, no AR v AR:", cw(bt$no_ar, bt$bridge), "| without 2020:",
    cw(bt$no_ar, bt$bridge, !in_2020), "\n")
