// Network jackknife: leave-k-nodes-out subnetwork
//
// Given an n x n adjacency matrix and a vector of 1-based node indices to
// drop, return the (n - length(drop)) x (n - length(drop)) submatrix obtained
// by deleting the corresponding rows and columns. Dimnames are preserved.

#include <Rcpp.h>
#include <algorithm>
#include <vector>
using namespace Rcpp;

// [[Rcpp::export]]
NumericMatrix cpp_netjack(NumericMatrix m, IntegerVector drop) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_netjack: 'm' must be square.");

  std::vector<int> dropv(drop.begin(), drop.end());
  std::sort(dropv.begin(), dropv.end());
  dropv.erase(std::unique(dropv.begin(), dropv.end()), dropv.end());

  std::vector<int> keep;
  keep.reserve(n);
  std::size_t di = 0;
  for (int i = 1; i <= n; ++i) {
    if (di < dropv.size() && dropv[di] == i) { ++di; continue; }
    keep.push_back(i - 1);  // 0-based
  }

  const int k = (int) keep.size();
  NumericMatrix out(k, k);
  for (int j = 0; j < k; ++j) {
    for (int i = 0; i < k; ++i) {
      out(i, j) = m(keep[i], keep[j]);
    }
  }

  List dn = m.attr("dimnames");
  if (dn.size() == 2 && !Rf_isNull(dn[0]) && !Rf_isNull(dn[1])) {
    CharacterVector rn = dn[0];
    CharacterVector cn = dn[1];
    CharacterVector rn_keep(k), cn_keep(k);
    for (int i = 0; i < k; ++i) {
      rn_keep[i] = rn[keep[i]];
      cn_keep[i] = cn[keep[i]];
    }
    out.attr("dimnames") = List::create(rn_keep, cn_keep);
  }
  return out;
}
