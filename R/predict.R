#' Predict Method for Nowcast Results
#'
#' Generate predictions from a fitted nowcast model for new indicator data.
#'
#' Target lags are filled in from the data the model was fitted on. With a
#' `date` column in `newdata`, each row uses the lags for its own period.
#' Without one, every row is taken to be the period after the last published
#' target. Lags given in `newdata` as `.ar_1`, `.ar_2` and so on are used as
#' they are.
#'
#' @param object A `nowcast_result` object.
#' @param newdata A data frame with indicator values and, optionally, a
#'   `date` column.
#' @param ... Additional arguments (currently unused).
#'
#' @return A numeric vector of predictions.
#'
#' @export
predict.nowcast_result <- function(object, newdata, ...) {

  if (is.null(object$model)) {
    cli_abort("No fitted model available for prediction.")
  }

  ar_order <- object$details$ar_order
  if (!is.null(ar_order)) {
    newdata <- add_ar_lags(newdata, object$details$target_history, ar_order)
  }
  as.numeric(stats::predict(object$model, newdata = newdata))
}
