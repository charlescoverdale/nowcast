# Temporal Aggregation

Aggregate a time series from a higher frequency to a lower frequency.
For example, convert monthly data to quarterly by taking the mean, sum,
or last observation.

## Usage

``` r
nc_aggregate(data, to = c("quarterly", "annual"), fun = mean)
```

## Arguments

- data:

  A data frame with columns `date` (Date) and `value` (numeric), and one
  row for each date.

- to:

  Character. Target frequency: `"quarterly"` or `"annual"`.

- fun:

  Function that turns the observations of a period into one number
  (default [mean](https://rdrr.io/r/base/mean.html)).

## Value

A data frame with columns `date` and `value` at the target frequency.

## Details

The default, [mean](https://rdrr.io/r/base/mean.html), suits rates and
indices. For a total, use `fun = sum`. For the last value of each
period, use `fun = function(x) tail(x, 1)`.

To prepare monthly indicators for a nowcast, give them to
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md)
as they are: it allows for a quarter that is not over, and this function
does not. For the growth of a quarterly average, aggregate the levels
first and then use
[`nc_transform()`](https://charlescoverdale.github.io/nowcast/reference/nc_transform.md).
The mean of monthly growth rates is something else; see
[`nc_align()`](https://charlescoverdale.github.io/nowcast/reference/nc_align.md).

Observations are sorted by date first. A period with no data is `NA`
whatever the function. For monthly or quarterly data, a message (a
warning with `fun = sum`) names the periods with only part of their
observations.

## Examples

``` r
monthly <- data.frame(
  date = seq(as.Date("2020-01-01"), as.Date("2020-12-01"), by = "month"),
  value = rnorm(12)
)
nc_aggregate(monthly, to = "quarterly")
#>         date       value
#> 1 2020-01-01 -1.19399669
#> 2 2020-04-01  0.58813101
#> 3 2020-07-01 -0.77111419
#> 4 2020-10-01 -0.06914093
nc_aggregate(monthly, to = "annual", fun = sum)
#>         date     value
#> 1 2020-01-01 -4.338362
```
