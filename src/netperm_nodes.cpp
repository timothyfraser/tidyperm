// Node permutations for networks (QAP family).
//
//   cpp_perm_nodes(m, perm)   - classic QAP: return m[perm, perm], where
//                               perm is a length-n 1-based permutation.
//   cpp_sample_perm(n)        - a uniform random permutation of 1..n.
//   cpp_sample_perm_blocked(block)
//                             - a permutation that only reshuffles within
//                               each block label (within-block QAP).

#include <Rcpp.h>
#include <algorithm>
#include <unordered_map>
#include <vector>
using namespace Rcpp;

// [[Rcpp::export]]
NumericMatrix cpp_perm_nodes(NumericMatrix m, IntegerVector perm) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_perm_nodes: 'm' must be square.");
  if (perm.size() != n) stop("cpp_perm_nodes: length(perm) must equal nrow(m).");

  NumericMatrix out(n, n);
  for (int j = 0; j < n; ++j) {
    const int pj = perm[j] - 1;
    for (int i = 0; i < n; ++i) {
      out(i, j) = m(perm[i] - 1, pj);
    }
  }

  List dn = m.attr("dimnames");
  if (dn.size() == 2 && !Rf_isNull(dn[0]) && !Rf_isNull(dn[1])) {
    CharacterVector rn = dn[0];
    CharacterVector cn = dn[1];
    CharacterVector rn_out(n), cn_out(n);
    for (int i = 0; i < n; ++i) {
      rn_out[i] = rn[perm[i] - 1];
      cn_out[i] = cn[perm[i] - 1];
    }
    out.attr("dimnames") = List::create(rn_out, cn_out);
  }
  return out;
}

// Fisher-Yates shuffle of a vector of 0-based indices, using R's RNG.
static void fisher_yates(std::vector<int>& v) {
  const int n = (int) v.size();
  for (int i = n - 1; i > 0; --i) {
    int j = (int) (unif_rand() * (i + 1));
    if (j > i) j = i;  // guard against unif_rand() == 1.0
    std::swap(v[i], v[j]);
  }
}

// [[Rcpp::export]]
IntegerVector cpp_sample_perm(int n) {
  if (n < 0) stop("cpp_sample_perm: n must be non-negative.");
  std::vector<int> idx(n);
  for (int i = 0; i < n; ++i) idx[i] = i;
  GetRNGstate();
  fisher_yates(idx);
  PutRNGstate();
  IntegerVector out(n);
  for (int i = 0; i < n; ++i) out[i] = idx[i] + 1;  // 1-based
  return out;
}

// [[Rcpp::export]]
IntegerVector cpp_sample_perm_blocked(IntegerVector block) {
  const int n = block.size();
  // Group positions by block label.
  std::unordered_map<int, std::vector<int> > groups;
  groups.reserve(n);
  for (int i = 0; i < n; ++i) groups[block[i]].push_back(i);

  IntegerVector out(n);
  GetRNGstate();
  for (std::unordered_map<int, std::vector<int> >::iterator it = groups.begin();
       it != groups.end(); ++it) {
    std::vector<int> positions = it->second;     // sorted in input order
    std::vector<int> shuffled  = positions;
    fisher_yates(shuffled);
    for (std::size_t k = 0; k < positions.size(); ++k) {
      out[positions[k]] = shuffled[k] + 1;       // 1-based destination
    }
  }
  PutRNGstate();
  return out;
}
