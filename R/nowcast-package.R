#' @keywords internal
"_PACKAGE"

# cli's cli_abort(), cli_warn() and cli_inform() call rlang, which cli only suggests
#' @importFrom cli cli_abort cli_warn cli_inform cli_h1 cli_bullets
#' @importFrom rlang abort
#' @importFrom stats lm predict residuals coef fitted sd var complete.cases
#' @importFrom grDevices rgb
#' @importFrom graphics arrows lines plot points polygon legend
NULL
