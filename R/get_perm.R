#' Network permutation tests
#'
#' Run a network permutation test by repeatedly permuting the adjacency
#' matrix of `graph` according to one of several schemes, refitting a
#' user-supplied model on each permuted graph, and stacking the results.
#'
#' The supported schemes correspond to the five usual ways one might
#' permute a network while preserving different aspects of its structure:
#'
#' \describe{
#'   \item{`"nodes"`}{Classic QAP. Apply the same permutation to the rows
#'     and columns of the adjacency matrix. Node attributes are kept in
#'     place, so the test asks whether the observed dependence between
#'     node-level covariates and the edge structure exceeds what random
#'     relabellings of the network would produce. Engine:
#'     [cpp_perm_nodes()].}
#'   \item{`"nodes_blocked"`}{Within-block QAP. Permute nodes only within
#'     groups defined by `block` (a node attribute), preserving the
#'     block structure of the network. Engine:
#'     [cpp_sample_perm_blocked()] + [cpp_perm_nodes()].}
#'   \item{`"edges"`}{Shuffle the off-diagonal cells of the adjacency
#'     matrix uniformly at random. Equivalent to drawing a random matrix
#'     with the same multiset of edge weights but no respect for graph
#'     topology. Engine: [cpp_perm_edges()].}
#'   \item{`"edges_blocked"`}{Shuffle edge values only within blocks of
#'     edges sharing the same value of an edge attribute `block`. Engine:
#'     [cpp_perm_edges_blocked()].}
#'   \item{`"edges_blocked_dyad"`}{Stratify cells by the pair
#'     `(node_block[from], node_block[to])` (a node attribute named in
#'     `block`) and shuffle within each stratum. Useful for
#'     "shuffle edges, blocked by source/destination trait". Engine:
#'     [cpp_perm_edges_dyad_blocked()].}
#' }
#'
#' @param graph A `tbl_graph`.
#' @param formula A model formula.
#' @param attr Name of the edge attribute used as the adjacency weight.
#'   `NULL` for unweighted networks.
#' @param reps Number of permutation replicates.
#' @param scheme One of `"nodes"`, `"nodes_blocked"`, `"edges"`,
#'   `"edges_blocked"`, `"edges_blocked_dyad"`.
#' @param block For `"nodes_blocked"` / `"edges_blocked_dyad"`, the name
#'   of a node attribute. For `"edges_blocked"`, the name of an edge
#'   attribute. Ignored for the other schemes.
#' @param fn Modelling function (default [stats::lm()]).
#' @param prep Optional `function(graph) -> graph` to recompute derived
#'   node attributes after permutation.
#' @param include_diag Whether to include the diagonal in edge-shuffle
#'   schemes (default `FALSE`).
#' @param ... Further arguments forwarded to `fn`.
#' @return A tibble with columns `replicate`, `term`, `estimate`, `type`.
#' @seealso [get_boot()], [get_jack()], [qap()], [qap_dsp()].
#' @export
get_perm <- function(graph, formula, attr = NULL, reps = 1000,
                     scheme = c("nodes", "nodes_blocked",
                                "edges", "edges_blocked",
                                "edges_blocked_dyad"),
                     block = NULL,
                     fn = stats::lm, prep = NULL,
                     include_diag = FALSE,
                     ...) {

  scheme <- match.arg(scheme)

  graph    <- tidygraph::as_tbl_graph(graph)
  graph    <- tidygraph::activate(graph, "nodes")
  nodes_df <- tibble::as_tibble(graph)
  n        <- nrow(nodes_df)

  a <- graph %>%
    tidygraph::as.igraph() %>%
    igraph::as_adjacency_matrix(attr = attr, sparse = FALSE)

  # Pre-compute block vectors / matrices once.
  node_block <- NULL
  edge_block_mat <- NULL
  if (scheme %in% c("nodes_blocked", "edges_blocked_dyad")) {
    if (is.null(block))
      stop("`block` must name a node attribute for scheme '", scheme, "'.")
    if (!block %in% names(nodes_df))
      stop("Node attribute '", block, "' not found.")
    node_block <- as.integer(as.factor(nodes_df[[block]]))
  }
  if (scheme == "edges_blocked") {
    if (is.null(block))
      stop("`block` must name an edge attribute for scheme 'edges_blocked'.")
    edges_df <- tibble::as_tibble(tidygraph::activate(graph, "edges"))
    if (!block %in% names(edges_df))
      stop("Edge attribute '", block, "' not found.")
    edge_block_mat <- matrix(NA_integer_, n, n)
    eb <- as.integer(as.factor(edges_df[[block]]))
    for (k in seq_len(nrow(edges_df))) {
      edge_block_mat[edges_df$from[k], edges_df$to[k]] <- eb[k]
    }
  }

  permute <- switch(
    scheme,
    nodes              = function() cpp_perm_nodes(a, cpp_sample_perm(n)),
    nodes_blocked      = function() cpp_perm_nodes(a, cpp_sample_perm_blocked(node_block)),
    edges              = function() cpp_perm_edges(a, include_diag),
    edges_blocked      = function() cpp_perm_edges_blocked(a, edge_block_mat, include_diag),
    edges_blocked_dyad = function() cpp_perm_edges_dyad_blocked(a, node_block, include_diag)
  )

  one_rep <- function(i) {
    ahat <- permute()
    ghat <- igraph::graph_from_adjacency_matrix(
      ahat,
      mode     = "directed",
      weighted = if (is.null(attr)) NULL else attr,
      diag     = TRUE
    )
    ghat <- tidygraph::as_tbl_graph(ghat)
    ghat <- tidygraph::activate(ghat, "nodes")
    ghat <- dplyr::mutate(ghat, !!!as.list(nodes_df))

    if (!is.null(prep)) ghat <- prep(ghat)

    model_df <- tibble::as_tibble(tidygraph::activate(ghat, "nodes"))
    fit      <- fn(formula = formula, data = model_df, ...)

    out <- get_stat(fit)
    dplyr::mutate(out, replicate = i, .before = 1)
  }

  purrr::map_dfr(seq_len(reps), one_rep)
}
