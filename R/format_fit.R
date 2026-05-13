#' Format a QR fit as a model-info list
#'
#' Companion to [get_fit()]. Given the output of [get_fit()], unpack
#' coefficients, fitted values, residuals, rank, degrees of freedom, and a
#' test statistic (raw coefficient or t-value). Promoted from the prototype
#' block in `vignettes/qap.Rmd`.
#'
#' @param qr_output Output of [get_fit()].
#' @param formula The model formula (carried through for downstream use).
#' @param stat Either `"beta"` (return raw coefficients as the statistic)
#'   or `"t"` (return t-values, which is what Dekker semi-partialling
#'   recommends).
#' @return A list with elements `formula`, `coefficients`, `fitted.values`,
#'   `residuals`, `rank`, `n`, `df.residual`, `stat`, and (if `stat = "t"`)
#'   `se`.
#' @seealso [get_fit()], [get_p()], [qap_dsp()].
#' @export
format_fit <- function(qr_output, formula, stat = c("beta", "t")) {
  stat <- match.arg(stat)
  fit <- list()
  fit$formula        <- formula
  fit$coefficients   <- qr.coef(qr_output[[1]], qr_output[[2]])
  fit$fitted.values  <- qr.fitted(qr_output[[1]], qr_output[[2]])
  fit$residuals      <- qr.resid(qr_output[[1]], qr_output[[2]])
  fit$rank           <- qr_output[[1]]$rank
  fit$n              <- length(qr_output[[2]])
  fit$df.residual    <- fit$n - fit$rank

  if (stat == "beta") {
    fit$stat <- fit$coefficients
  } else {
    fit$se <- sqrt(
      diag(chol2inv(qr_output[[1]]$qr)) *
        sum(fit$residuals^2) / fit$df.residual
    )
    fit$stat <- fit$coefficients / fit$se
  }
  fit
}
