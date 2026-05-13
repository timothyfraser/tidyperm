#' Extract variable names from a formula
#'
#' Returns the outcome and predictor names as a character vector, with the
#' outcome in position 1. Uses [stats::terms()] so transformations like
#' `log(x)` collapse to their constituent variables.
#'
#' @param formula A model formula.
#' @return Character vector `c(outcome, predictors)`.
#' @export
get_vars <- function(formula) {
  tt <- stats::terms(formula)
  y  <- all.vars(formula[[2]])
  x  <- attr(tt, "term.labels")
  c(y, x)
}
