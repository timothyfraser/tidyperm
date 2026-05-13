make_mat <- function(n = 6, seed = 1L) {
  set.seed(seed)
  m <- matrix(stats::rnorm(n * n), n, n)
  diag(m) <- 0
  dimnames(m) <- list(letters[seq_len(n)], letters[seq_len(n)])
  m
}

test_that("cpp_netboot preserves off-diagonal entries under the identity bootstrap", {
  m <- make_mat(8)
  out <- tidyperm:::cpp_netboot(m, seq_len(nrow(m)))
  # Algorithm rule: when boot[j] == boot[k] (always true on the diagonal),
  # a fresh non-self-loop dyad is drawn. So only off-diagonal must match.
  off <- row(m) != col(m)
  expect_equal(out[off], m[off])
})

test_that("cpp_netboot preserves dimnames", {
  m <- make_mat(5)
  out <- tidyperm:::cpp_netboot(m, seq_len(nrow(m)))
  expect_equal(dimnames(out), dimnames(m))
})

test_that("cpp_netjack drops the requested rows and columns", {
  m <- make_mat(7)
  out <- tidyperm:::cpp_netjack(m, c(2L, 5L))
  expect_equal(out, m[-c(2, 5), -c(2, 5)])
})

test_that("cpp_perm_nodes is exactly m[perm, perm]", {
  m <- make_mat(6)
  perm <- c(3L, 1L, 5L, 2L, 6L, 4L)
  expect_equal(tidyperm:::cpp_perm_nodes(m, perm), m[perm, perm])
})

test_that("cpp_sample_perm returns a valid permutation", {
  set.seed(42)
  p <- tidyperm:::cpp_sample_perm(50L)
  expect_setequal(p, seq_len(50))
  expect_length(p, 50L)
})

test_that("cpp_sample_perm_blocked permutes only within blocks", {
  set.seed(42)
  block <- c(1L, 1L, 1L, 2L, 2L, 3L, 3L, 3L, 3L)
  p <- tidyperm:::cpp_sample_perm_blocked(block)
  # Each destination must share its source block.
  expect_equal(block[p], block)
  expect_setequal(p, seq_along(block))
})

test_that("cpp_perm_edges preserves the multiset of off-diagonal cells", {
  m <- make_mat(8)
  set.seed(7)
  out <- tidyperm:::cpp_perm_edges(m, include_diag = FALSE)
  # Diagonal must stay fixed.
  expect_equal(diag(out), diag(m))
  # Off-diagonal values are the same multiset.
  off <- function(x) sort(x[row(x) != col(x)])
  expect_equal(off(out), off(m))
})

test_that("cpp_perm_edges_blocked shuffles only within blocks", {
  m <- matrix(1:25, 5, 5); diag(m) <- 0
  eb <- matrix(0L, 5, 5)
  eb[m > 0 & m <= 12] <- 1L
  eb[m > 12]          <- 2L
  diag(eb) <- NA_integer_
  set.seed(1)
  out <- tidyperm:::cpp_perm_edges_blocked(m, eb, include_diag = FALSE)
  off1 <- sort(m[eb == 1L])
  off2 <- sort(m[eb == 2L])
  expect_equal(sort(out[eb == 1L]), off1)
  expect_equal(sort(out[eb == 2L]), off2)
  expect_equal(diag(out), diag(m))   # NA-block cells fixed
})

test_that("cpp_perm_edges_dyad_blocked shuffles within (src, dst) strata", {
  m <- make_mat(6)
  node_block <- c(1L, 1L, 2L, 2L, 3L, 3L)
  set.seed(2)
  out <- tidyperm:::cpp_perm_edges_dyad_blocked(m, node_block, include_diag = FALSE)

  # For every (a, b) block pair the multiset of values must be preserved.
  for (a in unique(node_block)) {
    for (b in unique(node_block)) {
      rows <- which(node_block == a)
      cols <- which(node_block == b)
      cells <- expand.grid(i = rows, j = cols)
      cells <- cells[cells$i != cells$j, , drop = FALSE]
      old <- sort(mapply(function(i, j) m[i, j],   cells$i, cells$j))
      new <- sort(mapply(function(i, j) out[i, j], cells$i, cells$j))
      expect_equal(new, old)
    }
  }
})
