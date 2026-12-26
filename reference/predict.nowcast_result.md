# Predict Method for Nowcast Results

Generate predictions from a fitted nowcast model for new indicator data.

## Usage

``` r
# S3 method for class 'nowcast_result'
predict(object, newdata, ...)
```

## Arguments

- object:

  A `nowcast_result` object.

- newdata:

  A data frame with indicator values and, optionally, a `date` column.

- ...:

  Additional arguments (currently unused).

## Value

A numeric vector of predictions.

## Details

Target lags are filled in from the data the model was fitted on. With a
`date` column in `newdata`, each row uses the lags for its own period.
Without one, every row is taken to be the period after the last
published target. Lags given in `newdata` as `.ar_1`, `.ar_2` and so on
are used as they are.
