#' Network jackknife
#'
#' Leave-k-nodes-out jackknife resampler for tidygraph objects. For each
#' subset of `drop` nodes (size `k`), drop those nodes from the network,
#' refit the model, and stack the tidy result tables. By default we do the
#' usual leave-one-out variant: every node is dropped in turn, yielding
#' `n` replicates. Supply `reps` (with `k > 1`) for random leave-k-out.
#'
#' @param graph A `tbl_graph`.
#' @param formula A model formula.
#' @param attr Edge attribute used as adjacency weight (or `NULL`).
#' @param k Number of nodes to drop per replicate. Default `1`
#'   (classic node-drop jackknife).
#' @param reps If `NULL` (the default) and `k == 1`, drop every node
#'   in turn (`n` replicates). Otherwise draw `reps` random size-`k`
#'   subsets without replacement.
#' @param fn Modelling function.
#' @param prep Optional `function(graph) -> graph` to recompute derived
#'   node attributes after node-drop.
#' @param ... Further arguments forwarded to `fn`.
#' @return A tibble with columns `replicate`, `dropped`, `term`,
#'   `estimate`, `type`. `dropped` is a list-column of dropped node indices.
#' @seealso [get_boot()], [get_perm()].
#' @export
get_jack <- function(graph, formula, attr = NULL, k = 1, reps = NULL,
                     fn = stats::lm, prep = NULL, ...) {

  graph    <- tidygraph::as_tbl_graph(graph)
  graph    <- tidygraph::activate(graph, "nodes")
  nodes_df <- tibble::as_tibble(graph)
  n        <- nrow(nodes_df)

  if (k < 1 || k >= n) stop("`k` must be in 1..n-1.")

  a <- graph %>%
    tidygraph::as.igraph() %>%
    igraph::as_adjacency_matrix(attr = attr, sparse = FALSE)

  # Build the list of drop-sets.
  if (k == 1 && is.null(reps)) {
    drops <- as.list(seq_len(n))
  } else {
    if (is.null(reps)) reps <- n
    drops <- replicate(reps, sort(sample.int(n, k)), simplify = FALSE)
  }

  one_rep <- function(i) {
    drop_idx <- drops[[i]]
    ahat     <- cpp_netjack(a, as.integer(drop_idx))
    keep_df  <- nodes_df[-drop_idx, , drop = FALSE]

    ghat <- igraph::graph_from_adjacency_matrix(
      ahat,
      mode     = "directed",
      weighted = if (is.null(attr)) NULL else attr,
      diag     = TRUE
    )
    ghat <- tidygraph::as_tbl_graph(ghat)
    ghat <- tidygraph::activate(ghat, "nodes")
    ghat <- dplyr::mutate(ghat, !!!as.list(keep_df))

    if (!is.null(prep)) ghat <- prep(ghat)

    model_df <- tibble::as_tibble(tidygraph::activate(ghat, "nodes"))
    fit      <- fn(formula = formula, data = model_df, ...)

    out <- get_stat(fit)
    dplyr::mutate(out,
                  replicate = i,
                  dropped   = list(drop_idx),
                  .before   = 1)
  }

  purrr::map_dfr(seq_len(length(drops)), one_rep)
}
