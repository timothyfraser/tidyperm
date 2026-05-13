#' QR-decomposition fit (low-level helper for QAP/QAP-DSP)
#'
#' Thin wrapper around [base::qr()] that stores the response alongside the
#' decomposition so the [format_fit()] / [get_p()] pipeline can pull out
#' fitted values, residuals, coefficients, and test statistics without
#' redoing the factorisation. Promoted from the prototype block in
#' `vignettes/qap.Rmd`.
#'
#' @param y Numeric response vector.
#' @param x Numeric design matrix (including an intercept column if you
#'   want one fitted).
#' @param tol Tolerance forwarded to [base::qr()].
#' @return A length-2 list `list(qr_obj, y)`.
#' @seealso [format_fit()], [get_p()], [qap_dsp()].
#' @export
get_fit <- function(y, x, tol = 1e-7) {
  list(qr(x, tol = tol), y)
}
