# What GDP growth in the first quarter of 2026, the quarter that the paper nowcasts,
# turned out to be at each release. Writes tables/outcome.csv for the paper: the day
# of the release and growth on the quarter before, in per cent (100 times the
# difference in logs, as in the paper). Run from the package root:
#
#   Rscript paper/outcome.R
#
# ALFRED needs a free key from https://fred.stlouisfed.org/docs/api/api_key.html in
# the environment variable FRED_API_KEY.

key <- Sys.getenv("FRED_API_KEY")
if (!nzchar(key)) stop("Set FRED_API_KEY to a key for the FRED API.")
quarters <- c("2025-10-01", "2026-01-01")
url <- paste0(
  "https://api.stlouisfed.org/fred/series/observations?file_type=json&series_id=GDPC1",
  "&observation_start=", quarters[1], "&observation_end=", quarters[2],
  "&realtime_start=2026-04-20&realtime_end=9999-12-31&api_key=", key
)
# An error from the download would show the key
d <- tryCatch(suppressWarnings(jsonlite::fromJSON(url)), error = function(e) NULL)
if (is.null(d)) stop("The download of GDPC1 failed.")
d <- d$observations

growth <- function(day) {
  now <- d[d$realtime_start <= day & d$realtime_end >= day, ]
  100 * diff(log(as.numeric(now$value[match(quarters, now$date)])))
}
from <- sort(unique(d$realtime_start[d$date == quarters[2]]))
out <- data.frame(from = from, growth = round(vapply(from, growth, 0), 4), row.names = NULL)
stopifnot(!anyNA(out$growth))
for (folder in c("paper/tables", "paper/rj_submit/tables")) {
  write.csv(out, file.path(folder, "outcome.csv"), row.names = FALSE)
}
print(out)
