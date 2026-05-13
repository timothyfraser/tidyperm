#' Snijders-Borgatti vertex bootstrap (low-level engine)
#'
#' Implements the network (vertex) bootstrap algorithm of Snijders & Borgatti
#' (1999). Given an adjacency matrix and a bootstrap selector (a vector of
#' node indices of the same length as `nrow(matrix)`, typically sampled with
#' replacement from `seq_len(nrow(matrix))`), it returns a new adjacency
#' matrix `x` such that `x[j, k] = matrix[boot[j], boot[k]]`, except on the
#' diagonal where the same vertex would be paired with itself. In that case
#' a random off-diagonal dyad is drawn and placed symmetrically into
#' `x[j, k]` and `x[k, j]` to avoid manufacturing self-loops.
#'
#' This is a thin R wrapper around the C++ implementation in
#' `src/netboot.cpp`. Use [get_boot()] for the full
#' resample-the-graph-and-refit-the-model pipeline.
#'
#' @param matrix A square adjacency matrix.
#' @param boot An integer vector of length `nrow(matrix)` giving 1-based
#'   row/column indices to resample. Character vectors are coerced via
#'   `match()` against `rownames(matrix)`.
#' @return A bootstrapped adjacency matrix of the same dimensions as `matrix`.
#' @export
#' @source <https://github.com/cran/snowboot/blob/master/src/vertboot_matrix_rcpp.cpp>
#' @source Snijders, T.A.B. & Borgatti, S.P. (1999). Non-parametric standard
#'   errors and tests for network statistics. *Connections* 22(2), 61-70.
#' @examples
#' \dontrun{
#' library(tidyperm)
#' library(igraph)
#' library(tidygraph)
#' data("pokemon")
#'
#' a <- pokemon %>%
#'   dplyr::filter(generation == 1) %>%
#'   tidygraph::as.igraph() %>%
#'   igraph::as_adjacency_matrix(attr = "damage", sparse = FALSE)
#'
#' boot <- sample.int(nrow(a), replace = TRUE)
#' netboot(a, boot)
#' }
netboot <- function(matrix, boot) {
  if (!is.matrix(matrix)) {
    matrix <- as.matrix(matrix)
  }
  storage.mode(matrix) <- "double"

  if (is.character(boot)) {
    rn <- rownames(matrix)
    if (is.null(rn)) stop("`boot` is character but `matrix` has no rownames.")
    boot <- match(boot, rn)
    if (anyNA(boot)) stop("Some entries of `boot` are not rownames of `matrix`.")
  }
  boot <- as.integer(boot)

  cpp_netboot(matrix, boot)
}
