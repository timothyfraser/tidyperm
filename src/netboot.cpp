// Vertex bootstrap for networks
// Snijders, T.A.B. and Borgatti, S.P. (1999). Non-parametric Standard Errors
// and Tests for Network Statistics. Connections 22(2): 61-70.
//
// Faithfully ports the loop in R/netboot.R (itself a hand-port of
// snowboot::vertboot_matrix_rcpp). When the bootstrap draws the same vertex
// twice (a == b), the diagonal of the resampled matrix would inherit the
// original diagonal (often zero / a self-loop). To avoid that, we redraw a
// random off-diagonal dyad (a', b') and place m(a',b') symmetrically into
// (j,k) and (k,j) of the new matrix.

#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericMatrix cpp_netboot(NumericMatrix m, IntegerVector boot) {
  const int n = m.nrow();
  if (m.ncol() != n) stop("cpp_netboot: 'm' must be square.");
  if (boot.size() != n) stop("cpp_netboot: length(boot) must equal nrow(m).");

  NumericMatrix x(n, n);

  GetRNGstate();
  for (int j = 0; j < n; ++j) {
    for (int k = 0; k < n; ++k) {
      int a = boot[j] - 1;  // 1-based -> 0-based
      int b = boot[k] - 1;
      if (a != b) {
        x(j, k) = m(a, b);
      } else {
        // Resample a random off-diagonal dyad.
        int aa = (int) (unif_rand() * n); if (aa >= n) aa = n - 1;
        int bb = (int) (unif_rand() * n); if (bb >= n) bb = n - 1;
        while (aa == bb) {
          bb = (int) (unif_rand() * n); if (bb >= n) bb = n - 1;
        }
        const double v = m(aa, bb);
        x(j, k) = v;
        x(k, j) = v;
      }
    }
  }
  PutRNGstate();

  // Preserve dimnames if present.
  List dn = m.attr("dimnames");
  if (dn.size() == 2) x.attr("dimnames") = dn;
  return x;
}
