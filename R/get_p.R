#' Collect permutation p-values
#'
#' Compare an observed test statistic vector against a `reps x p` matrix of
#' randomisation statistics and return one-sided (greater / lesser) and
#' two-sided p-values. Promoted from the prototype block in
#' `vignettes/qap.Rmd`.
#'
#' @param fit_obs A list with element `stat` (length `p`) — typically the
#'   output of [format_fit()].
#' @param stat_rand A `reps x p` matrix of test statistics from the
#'   permutation distribution.
#' @return `fit_obs` with three new elements:
#'   \describe{
#'     \item{`P.greater`}{One-sided (`rand >= obs`) p-value per term.}
#'     \item{`P.lesser`}{One-sided (`rand <= obs`) p-value per term.}
#'     \item{`P.values`}{Two-sided (`|rand| >= |obs|`) p-value per term.}
#'   }
#' @seealso [format_fit()], [qap()], [qap_dsp()].
#' @export
get_p <- function(fit_obs, stat_rand) {
  fit_obs$P.greater <- apply(sweep(stat_rand, 2, fit_obs$stat, ">="), 2, mean)
  fit_obs$P.lesser  <- apply(sweep(stat_rand, 2, fit_obs$stat, "<="), 2, mean)
  fit_obs$P.values  <- apply(sweep(abs(stat_rand), 2, abs(fit_obs$stat), ">="), 2, mean)
  class(fit_obs)    <- c("tidyperm_fit", class(fit_obs))
  fit_obs
}

#' AIC for a QR fit
#'
#' Promoted from the prototype block in `vignettes/qap.Rmd`. Computes an
#' AIC-like statistic from the QR decomposition.
#'
#' @param qr_output Output of [get_fit()].
#' @return A numeric AIC value.
#' @export
get_aic <- function(qr_output) {
  q   <- log(abs(prod(diag(qr_output[[1]]$qr))))
  p   <- qr_output[[1]]$rank - 1
  n   <- nrow(qr_output[[1]]$qr)
  p - q * n
}
