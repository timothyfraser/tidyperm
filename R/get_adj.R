#' Extract an array of adjacency matrices from a tidygraph
#'
#' Builds an `n x n x k` array, where `k = length(vars)`, by extracting one
#' adjacency matrix per edge attribute in `vars`. Used by [qap()],
#' [qap_dsp()], and the `get_perm()` family to assemble edgewise modelling
#' data.
#'
#' @param graph A `tbl_graph`.
#' @param vars Character vector of variable names. The first entry should
#'   be the outcome edge attribute; the rest are predictors.
#' @param names Optional name of a node attribute to use for dimnames; if
#'   `NULL`, integer indices are used.
#' @return An `n x n x length(vars)` numeric array with dimnames
#'   `list(names, names, vars)`.
#' @seealso [get_format()], [get_vars()].
#' @export
get_adj <- function(graph, vars, names = NULL) {
  graph <- tidygraph::activate(graph, "nodes")
  n     <- get_n(graph)
  nm    <- get_names(graph, names = names)

  a <- array(NA_real_,
             dim = c(n, n, length(vars)),
             dimnames = list(nm, nm, vars))

  for (v in vars) {
    a[, , v] <- as.matrix(igraph::as_adj(graph, type = "both", attr = v))
  }
  a
}
