// Edge permutations for networks.
//
//   cpp_perm_edges(m, include_diag)
//       Random reshuffle of the matrix cells. By default the diagonal is
//       held fixed (most network applications have meaningless self-loops);
//       set include_diag = true to permute every cell.
//
//   cpp_perm_edges_blocked(m, edge_block, include_diag)
//       Edge_block is an n x n integer matrix labelling each cell. Cells
//       with the same label are shuffled amongst themselves. Cells labelled
//       NA_integer_ (or any negative value) are held fixed. The diagonal is
//       held fixed unless include_diag = true.
//
//   cpp_perm_edges_dyad_blocked(m, node_block, include_diag)
//       Convenience: stratify cell (i,j) by the pair
//       (node_block[i], node_block[j]) and shuffle within each pair.
//       Useful for "shuffle edges, blocked by source/destination trait".

#include <Rcpp.h>
#include <algorithm>
#include <unordered_map>
#include <utility>
#include <vector>
using namespace Rcpp;

static void shuffle_indices(std::vector<int>& v) {
  const int n = (int) v.size();
  for (int i = n - 1; i > 0; --i) {
    int j = (int) (unif_rand() * (i + 1));
    if (j > i) j = i;
    std::swap(v[i], v[j]);
  }
}

// [[Rcpp::export]]
NumericMatrix cpp_perm_edges(NumericMatrix m, bool include_diag = false) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_perm_edges: 'm' must be square.");

  // Collect indices and values of the cells that are eligible to move.
  std::vector<int> cells;
  std::vector<double> vals;
  cells.reserve((std::size_t) n * n);
  vals.reserve((std::size_t) n * n);
  for (int j = 0; j < n; ++j) {
    for (int i = 0; i < n; ++i) {
      if (!include_diag && i == j) continue;
      cells.push_back(i + j * n);
      vals.push_back(m(i, j));
    }
  }

  std::vector<int> order(cells.size());
  for (std::size_t k = 0; k < cells.size(); ++k) order[k] = (int) k;

  GetRNGstate();
  shuffle_indices(order);
  PutRNGstate();

  NumericMatrix out = clone(m);
  for (std::size_t k = 0; k < cells.size(); ++k) {
    const int dst = cells[k];
    out[dst] = vals[order[k]];
  }
  return out;
}

// [[Rcpp::export]]
NumericMatrix cpp_perm_edges_blocked(NumericMatrix m,
                                     IntegerMatrix edge_block,
                                     bool include_diag = false) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_perm_edges_blocked: 'm' must be square.");
  if (edge_block.nrow() != n || edge_block.ncol() != n)
    stop("cpp_perm_edges_blocked: 'edge_block' must match dim(m).");

  // For each block label, collect (cellIndex, value) pairs.
  std::unordered_map<int, std::vector<int> >    block_cells;
  std::unordered_map<int, std::vector<double> > block_vals;

  for (int j = 0; j < n; ++j) {
    for (int i = 0; i < n; ++i) {
      if (!include_diag && i == j) continue;
      const int b = edge_block(i, j);
      if (b == NA_INTEGER || b < 0) continue;  // fixed cell
      block_cells[b].push_back(i + j * n);
      block_vals[b].push_back(m(i, j));
    }
  }

  NumericMatrix out = clone(m);
  GetRNGstate();
  for (std::unordered_map<int, std::vector<int> >::iterator it = block_cells.begin();
       it != block_cells.end(); ++it) {
    std::vector<int>& cells = it->second;
    std::vector<double>& vals = block_vals[it->first];
    std::vector<int> order(cells.size());
    for (std::size_t k = 0; k < cells.size(); ++k) order[k] = (int) k;
    shuffle_indices(order);
    for (std::size_t k = 0; k < cells.size(); ++k) {
      out[cells[k]] = vals[order[k]];
    }
  }
  PutRNGstate();
  return out;
}

struct PairHash {
  std::size_t operator()(const std::pair<int,int>& p) const {
    return ((std::size_t) p.first) * 2654435761u
         ^ ((std::size_t) p.second);
  }
};

// [[Rcpp::export]]
NumericMatrix cpp_perm_edges_dyad_blocked(NumericMatrix m,
                                          IntegerVector node_block,
                                          bool include_diag = false) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_perm_edges_dyad_blocked: 'm' must be square.");
  if (node_block.size() != n)
    stop("cpp_perm_edges_dyad_blocked: length(node_block) must equal nrow(m).");

  typedef std::pair<int,int> Key;
  std::unordered_map<Key, std::vector<int>,    PairHash> block_cells;
  std::unordered_map<Key, std::vector<double>, PairHash> block_vals;

  for (int j = 0; j < n; ++j) {
    for (int i = 0; i < n; ++i) {
      if (!include_diag && i == j) continue;
      const int bi = node_block[i];
      const int bj = node_block[j];
      if (bi == NA_INTEGER || bj == NA_INTEGER) continue;
      Key key(bi, bj);
      block_cells[key].push_back(i + j * n);
      block_vals[key].push_back(m(i, j));
    }
  }

  NumericMatrix out = clone(m);
  GetRNGstate();
  for (std::unordered_map<Key, std::vector<int>, PairHash>::iterator it = block_cells.begin();
       it != block_cells.end(); ++it) {
    std::vector<int>& cells = it->second;
    std::vector<double>& vals = block_vals[it->first];
    std::vector<int> order(cells.size());
    for (std::size_t k = 0; k < cells.size(); ++k) order[k] = (int) k;
    shuffle_indices(order);
    for (std::size_t k = 0; k < cells.size(); ++k) {
      out[cells[k]] = vals[order[k]];
    }
  }
  PutRNGstate();
  return out;
}
