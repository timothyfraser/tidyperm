#' Network vertex bootstrap with model refit
#'
#' Wrapper around [netboot()] that runs the Snijders-Borgatti vertex
#' bootstrap `reps` times, refits a user-supplied model on each bootstrapped
#' graph, and stacks the tidy coefficient/goodness-of-fit tables into a
#' single long tibble. Designed to feel like the `infer` workflow: the
#' caller hands in a `tbl_graph`, a model formula, and (optionally) the
#' modelling function to use.
#'
#' If your outcome or predictors are derived from the network itself
#' (e.g. mean incoming damage = `centrality_degree(...) / n()`), pass a
#' `prep` function that recomputes those columns from the bootstrapped
#' graph. Otherwise the node attributes are simply carried along with the
#' bootstrapped row indices.
#'
#' @param graph A `tbl_graph` (or anything coercible by
#'   [tidygraph::as_tbl_graph()]).
#' @param formula A model formula.
#' @param attr Name of the edge attribute that supplies the adjacency
#'   weights. If `NULL`, an unweighted adjacency is used.
#' @param reps Number of bootstrap replicates.
#' @param fn Modelling function. Must accept `formula` and `data`
#'   arguments (e.g. [stats::lm()], [stats::glm()]).
#' @param prep Optional function taking a `tbl_graph` and returning a
#'   `tbl_graph`. Run once on each bootstrapped graph before model fitting
#'   so derived node attributes can be recomputed.
#' @param ... Further arguments forwarded to `fn`.
#' @return A tibble with columns `replicate`, `term`, `estimate`, `type`.
#' @seealso [netboot()], [get_perm()], [get_jack()], [get_stat()].
#' @export
#' @examples
#' \dontrun{
#' library(tidyperm)
#' library(dplyr)
#' library(tidygraph)
#'
#' data("pokemon")
#'
#' g <- pokemon %>% filter(generation == 1)
#'
#' prep <- function(g) {
#'   g %>%
#'     activate("nodes") %>%
#'     mutate(damage_mean = centrality_degree(
#'       weights = .E()$damage, loops = TRUE, mode = "in") / n())
#' }
#'
#' get_boot(prep(g),
#'          formula = damage_mean ~ base_total + capture_rate + legendary + dragon,
#'          attr = "damage", reps = 50, prep = prep)
#' }
get_boot <- function(graph, formula, attr = NULL, reps = 1000,
                     fn = stats::lm, prep = NULL, ...) {

  graph <- tidygraph::as_tbl_graph(graph)
  graph <- tidygraph::activate(graph, "nodes")

  nodes_df <- tibble::as_tibble(graph)
  n <- nrow(nodes_df)

  a <- graph %>%
    tidygraph::as.igraph() %>%
    igraph::as_adjacency_matrix(attr = attr, sparse = FALSE)

  one_rep <- function(i) {
    boot     <- sample.int(n, replace = TRUE)
    ahat     <- netboot(a, boot)
    boot_df  <- nodes_df[boot, , drop = FALSE]

    ghat <- igraph::graph_from_adjacency_matrix(
      ahat,
      mode     = "directed",
      weighted = if (is.null(attr)) NULL else attr,
      diag     = TRUE
    )
    ghat <- tidygraph::as_tbl_graph(ghat)
    ghat <- tidygraph::activate(ghat, "nodes")
    ghat <- dplyr::mutate(ghat, !!!as.list(boot_df))

    if (!is.null(prep)) ghat <- prep(ghat)

    model_df <- tibble::as_tibble(tidygraph::activate(ghat, "nodes"))
    fit      <- fn(formula = formula, data = model_df, ...)

    out <- get_stat(fit)
    dplyr::mutate(out, replicate = i, .before = 1)
  }

  purrr::map_dfr(seq_len(reps), one_rep)
}
