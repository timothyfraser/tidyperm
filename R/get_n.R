#' Number of nodes in a tidygraph
#'
#' @param graph A `tbl_graph`.
#' @return Integer node count.
#' @export
get_n <- function(graph) {
  nrow(tibble::as_tibble(tidygraph::activate(graph, "nodes")))
}
