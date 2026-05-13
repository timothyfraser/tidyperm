#' Extract node names from a tidygraph
#'
#' Returns a character/integer vector of node identifiers. If `names` is
#' supplied, the corresponding node attribute is returned; otherwise an
#' integer sequence `1..n` is used.
#'
#' @param graph A `tbl_graph`.
#' @param names Optional name of a node attribute to use as the identifier.
#' @return A vector of length `get_n(graph)`.
#' @export
get_names <- function(graph, names = NULL) {
  nodes <- tibble::as_tibble(tidygraph::activate(graph, "nodes"))
  if (is.null(names)) return(seq_len(nrow(nodes)))
  if (!names %in% colnames(nodes))
    stop("Node attribute '", names, "' not found.")
  unname(unlist(nodes[, names], use.names = FALSE))
}
