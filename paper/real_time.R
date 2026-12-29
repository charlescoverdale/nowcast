# The four-indicator equation in real time: each quarter from 2012 to 2025 is
# nowcast on the day before its first GDP release, from the figures published by
# then. Writes paper/tables/real_time.csv. Run from the package root:
#
#   Rscript paper/real_time.R
#
# The figures as they stood at each date are the vintages that ALFRED keeps. They
# need a free key from https://fred.stlouisfed.org/docs/api/api_key.html in the
# environment variable FRED_API_KEY. Consumer sentiment is not revised, so it
# comes from the file that paper/make_figures.R downloads: run that first.
# Set NOWCAST_VINTAGES to a folder to keep the downloads.

library(nowcast)

folder <- Sys.getenv("NOWCAST_VINTAGES", tempdir())
latest <- as.Date("2026-04-20") # the vintage of the files in paper/data

# Every value of a series between two dates, with the days it was the current one
vintages <- function(id) {
  file <- file.path(folder, paste0(id, ".csv"))
  if (!file.exists(file)) {
    key <- Sys.getenv("FRED_API_KEY")
    if (!nzchar(key)) stop("Set FRED_API_KEY to a key for the FRED API.")
    url <- paste0(
      "https://api.stlouisfed.org/fred/series/observations?file_type=json",
      "&observation_start=2001-10-01&realtime_start=2011-10-01&realtime_end=", latest,
      "&series_id=", id, "&api_key=", key
    )
    # An error from the download would show the key
    d <- tryCatch(suppressWarnings(jsonlite::fromJSON(url)), error = function(e) NULL)
    if (is.null(d)) stop("The download of ", id, " failed.")
    stopifnot(d$count == nrow(d$observations))
    write.csv(d$observations, file, row.names = FALSE)
    Sys.sleep(1)
  }
  d <- read.csv(file, colClasses = "character")
  d <- data.frame(date = as.Date(d$date), value = suppressWarnings(as.numeric(d$value)),
                  from = as.Date(d$realtime_start), to = as.Date(d$realtime_end))
  d[!is.na(d$value), ]
}
as_of <- function(d, day) {
  d <- d[d$from <= day & d$to >= day, c("date", "value")]
  d[order(d$date), ]
}

gdp <- vintages("GDPC1")
monthly <- lapply(c(retail = "RSAFS", indpro = "INDPRO", payrolls = "PAYEMS"), vintages)
sentiment <- read.csv("paper/data/UMCSENT.csv")
sentiment <- data.frame(date = as.Date(sentiment[[1]]),
                        value = suppressWarnings(as.numeric(sentiment[[2]])))
sentiment <- sentiment[sentiment$date >= as.Date("2001-10-01"), ]

quarters <- seq(as.Date("2012-01-01"), as.Date("2025-10-01"), by = "quarter")
one <- function(quarter) {
  release <- min(gdp$from[gdp$date == quarter])
  growth <- nc_transform(as_of(gdp, release - 1), "log_diff")
  end <- seq(quarter, by = "3 months", length.out = 2)[2]
  known <- lapply(monthly, function(d) {
    d <- as_of(d, release - 1)
    d[d$date < end, ]
  })
  aligned <- suppressMessages(nc_align(
    growth, retail = known$retail, indpro = known$indpro, payrolls = known$payrolls,
    sentiment = sentiment[sentiment$date < end, ],
    transform = c(retail = "log_diff", indpro = "log_diff", payrolls = "log_diff",
                  sentiment = "diff")
  ))
  r <- suppressMessages(nc_bridge(target ~ retail + indpro + payrolls + sentiment, aligned))
  stopifnot(r$target_period == quarter, max(growth$date) < quarter)
  first <- nc_transform(as_of(gdp, release), "log_diff")
  data.frame(quarter, release, months = min(aligned$months_used), nowcast = r$nowcast,
             lower = r$ci_lower, upper = r$ci_upper, mean = mean(growth$value),
             first = first$value[first$date == quarter])
}
r <- do.call(rbind, lapply(seq_along(quarters), function(i) one(quarters[i])))
now <- nc_transform(as_of(gdp, latest), "log_diff")
r$revised <- now$value[match(r$quarter, now$date)]

rmse <- function(e) sqrt(mean(e^2))
normal <- format(r$quarter, "%Y") != "2020"
out <- do.call(rbind, lapply(c("first", "revised"), function(v) {
  data.frame(scored = v, bridge = rmse(r$nowcast - r[[v]]), mean = rmse(r$mean - r[[v]]),
             bridge_ex2020 = rmse((r$nowcast - r[[v]])[normal]),
             mean_ex2020 = rmse((r$mean - r[[v]])[normal]),
             covered = sum(r[[v]] >= r$lower & r[[v]] <= r$upper))
}))
out[2:5] <- round(out[2:5], 3)
write.csv(out, "paper/tables/real_time.csv", row.names = FALSE)

print(out)
cat("quarters:", nrow(r), " fewest months of an indicator:", min(r$months), "\n")
print(r[!normal, ], digits = 2)
