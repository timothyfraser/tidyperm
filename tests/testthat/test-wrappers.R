make_graph <- function(n = 8, seed = 1L) {
  set.seed(seed)
  m <- abs(matrix(stats::rnorm(n * n), n, n))
  diag(m) <- 0
  g <- igraph::graph_from_adjacency_matrix(m, mode = "directed", weighted = "w")
  g <- tidygraph::as_tbl_graph(g)
  g <- tidygraph::activate(g, "nodes")
  g <- dplyr::mutate(g,
                     name  = letters[seq_len(n)],
                     x     = stats::rnorm(n),
                     z     = stats::rnorm(n),
                     y     = 0.7 * x - 0.3 * z + stats::rnorm(n, 0, 0.5),
                     group = rep(c("a", "b"), length.out = n))
  g
}

test_that("get_stat extracts coef + gof from lm", {
  m <- stats::lm(hp ~ cyl + disp, data = mtcars)
  s <- get_stat(m)
  expect_s3_class(s, "tbl_df")
  expect_true(all(c("term", "estimate", "type") %in% colnames(s)))
  expect_true("coef" %in% s$type && "gof" %in% s$type)
})

test_that("get_vars returns y first then predictors", {
  expect_equal(get_vars(y ~ a + b + c), c("y", "a", "b", "c"))
})

test_that("get_perm scheme = 'nodes' produces a long replicate tibble", {
  g <- make_graph(8)
  out <- get_perm(g, y ~ x + z, reps = 5, scheme = "nodes")
  expect_s3_class(out, "tbl_df")
  expect_true(all(c("replicate", "term", "estimate", "type") %in% colnames(out)))
  expect_equal(length(unique(out$replicate)), 5L)
})

test_that("get_perm scheme = 'nodes_blocked' requires a block attribute", {
  g <- make_graph(10)
  expect_error(get_perm(g, y ~ x, reps = 2, scheme = "nodes_blocked"),
               "block")
  out <- get_perm(g, y ~ x, reps = 3,
                  scheme = "nodes_blocked", block = "group")
  expect_equal(length(unique(out$replicate)), 3L)
})

test_that("get_perm edges schemes run", {
  g <- make_graph(8)
  out_e   <- get_perm(g, y ~ x, reps = 2, scheme = "edges")
  out_ebd <- get_perm(g, y ~ x, reps = 2,
                      scheme = "edges_blocked_dyad", block = "group")
  expect_equal(length(unique(out_e$replicate)),   2L)
  expect_equal(length(unique(out_ebd$replicate)), 2L)
})

test_that("get_boot runs and returns a long tibble", {
  g <- make_graph(8)
  out <- get_boot(g, y ~ x + z, reps = 3)
  expect_s3_class(out, "tbl_df")
  expect_equal(length(unique(out$replicate)), 3L)
})

test_that("get_jack with k = 1 yields n replicates", {
  g <- make_graph(6)
  out <- get_jack(g, y ~ x + z)
  expect_equal(length(unique(out$replicate)), 6L)
  expect_true("dropped" %in% colnames(out))
})

test_that("get_fit / format_fit / get_p give one-sided + two-sided p-values", {
  set.seed(11)
  y <- stats::rnorm(40)
  X <- cbind(intercept = 1, a = stats::rnorm(40), b = stats::rnorm(40))
  fit <- format_fit(get_fit(y, X), y ~ a + b, stat = "t")
  stat_rand <- matrix(stats::rnorm(50 * ncol(X)), 50, ncol(X))
  p <- get_p(fit, stat_rand)
  expect_true(all(c("P.greater", "P.lesser", "P.values") %in% names(p)))
  expect_length(p$P.values, ncol(X))
  expect_true(all(p$P.values >= 0 & p$P.values <= 1))
})

edge_attr_graph <- function(n = 12, seed = 3L) {
  set.seed(seed)
  g <- tidygraph::create_ring(n, directed = TRUE)
  ne <- igraph::ecount(tidygraph::as.igraph(g))
  g <- tidygraph::activate(g, "edges")
  dplyr::mutate(g,
                y = stats::rnorm(ne),
                a = stats::rnorm(ne),
                b = stats::rnorm(ne))
}

test_that("qap returns a tidyperm_fit-like object with stat_rand", {
  g   <- edge_attr_graph(12, seed = 3)
  fit <- qap(g, y ~ a + b, reps = 10)
  expect_true(is.list(fit))
  expect_true("stat_rand" %in% names(fit))
  expect_equal(dim(fit$stat_rand), c(10L, 3L))
  expect_true("P.values" %in% names(fit))
})

test_that("qap_dsp runs and produces a stat_rand matrix", {
  g   <- edge_attr_graph(12, seed = 5)
  fit <- qap_dsp(g, y ~ a + b, reps = 5)
  expect_true("stat_rand" %in% names(fit))
  expect_equal(dim(fit$stat_rand), c(5L, 3L))
  expect_true(is.numeric(fit$AIC))
})
