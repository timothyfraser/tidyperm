#' QAP with Dekker semi-partialling (QAP-DSP)
#'
#' Multiple-regression QAP with Dekker semi-partialling (Dekker, Krackhardt
#' & Snijders, 2007). For each predictor *i*, the residuals of regressing
#' it on the other predictors are computed; those residuals are then
#' reshaped back to an `n x n` matrix and permuted via the node-permutation
#' engine. The resulting permuted predictor replaces predictor *i* in the
#' design, the model is refit, and predictor *i*'s test statistic is
#' recorded. The procedure controls for collinearity among predictors that
#' simple node-relabelling QAP does not.
#'
#' Lifted from the prototype block in `vignettes/qap.Rmd` and promoted to
#' a first-class function.
#'
#' @param graph A `tbl_graph`.
#' @param formula A model formula whose terms are edge attributes of
#'   `graph`.
#' @param reps Number of permutation replicates.
#' @param stat Either `"t"` (default, Dekker recommendation) or `"beta"`.
#' @return A `tidyperm_fit` list (see [get_p()]). Includes element
#'   `stat_rand` (a `reps x p` matrix of permuted statistics) and `AIC`.
#' @seealso [qap()], [get_perm()], [format_fit()], [get_p()].
#' @export
qap_dsp <- function(graph, formula, reps = 1000, stat = c("t", "beta")) {
  stat <- match.arg(stat)

  graph <- tidygraph::as_tbl_graph(graph)
  vars  <- get_vars(formula)
  ynm   <- vars[1]
  xnms  <- vars[-1]

  a    <- get_adj(graph, vars)
  n    <- get_n(graph)

  y_full <- as.numeric(a[, , ynm])
  x_full <- cbind(intercept = 1,
                  vapply(xnms, function(v) as.numeric(a[, , v]),
                         numeric(n * n)))
  keep   <- stats::complete.cases(y_full, x_full)
  nx     <- ncol(x_full)

  if (nx <= 1)
    stop("Need at least one predictor besides the intercept.")

  obs     <- get_fit(y_full[keep], x_full[keep, , drop = FALSE])
  fit_obs <- format_fit(obs, formula, stat = stat)
  fit_obs$AIC <- get_aic(obs)

  stat_rand <- matrix(0, reps, nx)

  # Dekker semi-partialling, per predictor.
  for (i in seq_len(nx)) {
    other  <- x_full[keep, -i, drop = FALSE]
    xcor   <- get_fit(x_full[keep, i], other)
    e_i    <- qr.resid(xcor[[1]], xcor[[2]])

    # Place the kept residuals back into a full n*n vector, then matrix-ise.
    e_full <- rep(NA_real_, n * n)
    e_full[keep] <- e_i
    em <- matrix(e_full, n, n)

    for (j in seq_len(reps)) {
      perm <- cpp_sample_perm(n)
      emh  <- as.numeric(cpp_perm_nodes(em, perm))
      xhat <- x_full
      xhat[, i] <- emh
      keep_j <- keep & !is.na(emh)
      fit_j  <- format_fit(
        get_fit(y_full[keep_j], xhat[keep_j, , drop = FALSE]),
        formula, stat = stat)
      stat_rand[j, i] <- fit_j$stat[i]
    }
  }

  colnames(stat_rand) <- c("(Intercept)", xnms)
  fit_obs <- get_p(fit_obs, stat_rand)
  fit_obs$stat_rand <- stat_rand
  fit_obs
}
