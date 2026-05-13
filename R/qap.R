#' Quadratic Assignment Procedure (QAP)
#'
#' Edgewise QAP: fit `formula` on an edgewise dataset of adjacency
#' matrices, then refit on `reps` permuted networks (rows + columns of the
#' outcome matrix permuted by the same vector) to build a null
#' distribution of test statistics.
#'
#' QAP tests the null that the response matrix is independent of the
#' predictor matrices, by relabelling the nodes uniformly at random.
#'
#' @param graph A `tbl_graph` whose **edge** attributes name the variables
#'   in `formula`.
#' @param formula A model formula. The outcome and predictors must all be
#'   edge attributes of `graph`.
#' @param reps Number of permutation replicates.
#' @param stat One of `"t"` (Dekker recommendation) or `"beta"`.
#' @return A `tidyperm_fit` list (see [get_p()]).
#' @seealso [qap_dsp()] for Dekker semi-partialling, [get_perm()] for
#'   the model-agnostic permutation engine.
#' @export
qap <- function(graph, formula, reps = 1000, stat = c("t", "beta")) {
  stat <- match.arg(stat)

  graph <- tidygraph::as_tbl_graph(graph)
  vars  <- get_vars(formula)
  ynm   <- vars[1]
  xnms  <- vars[-1]

  a    <- get_adj(graph, vars)
  n    <- get_n(graph)
  yarr <- a[, , ynm]
  if (is.null(dim(yarr))) yarr <- matrix(yarr, n, n)

  y_full <- as.numeric(yarr)
  x_full <- cbind(intercept = 1,
                  vapply(xnms, function(v) as.numeric(a[, , v]),
                         numeric(n * n)))
  keep   <- stats::complete.cases(y_full, x_full)
  nx     <- ncol(x_full)

  fit_obs <- format_fit(get_fit(y_full[keep], x_full[keep, , drop = FALSE]),
                        formula, stat = stat)

  stat_rand <- matrix(0, reps, nx)
  for (j in seq_len(reps)) {
    perm <- cpp_sample_perm(n)
    yhat <- as.numeric(cpp_perm_nodes(yarr, perm))
    fit_j <- format_fit(
      get_fit(yhat[keep], x_full[keep, , drop = FALSE]),
      formula, stat = stat)
    stat_rand[j, ] <- fit_j$stat
  }

  colnames(stat_rand) <- c("(Intercept)", xnms)
  fit_obs <- get_p(fit_obs, stat_rand)
  fit_obs$stat_rand <- stat_rand
  fit_obs
}
