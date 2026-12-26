# Summarise Ragged-Edge Data Availability

Shows which series have data through which date, highlighting the ragged
edge where indicators have different publication lags.

## Usage

``` r
nc_ragged_edge(data)
```

## Arguments

- data:

  An `nc_dataset` object, or a data frame with a `date` column.

## Value

A data frame with columns:

- series:

  Name of the series.

- first_date, last_date:

  First and last date with a value.

- n_obs:

  Number of values.

- n_missing:

  For a data frame, rows without a value. For an `nc_dataset`, gaps in
  the aligned periods: quarters (or years) without a value for the
  target, and months without a value for an indicator. Indicators that
  are not monthly or more frequent are counted in quarters (or years)
  too.

## Details

For an `nc_dataset` the dates come from the series given to
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md),
before aggregation, so a monthly indicator is reported to the month.

## Examples

``` r
target <- data.frame(
  date = as.Date(c("2020-01-01", "2020-04-01", "2020-07-01")),
  value = c(0.5, -0.3, 0.8)
)
ind <- data.frame(
  date = seq(as.Date("2020-01-01"), as.Date("2020-09-01"), by = "month"),
  value = rnorm(9)
)
ds <- nc_align(target, indicator = ind)
nc_ragged_edge(ds)
#>      series first_date  last_date n_obs n_missing
#> 1    target 2020-01-01 2020-07-01     3         0
#> 2 indicator 2020-01-01 2020-09-01     9         0
```
