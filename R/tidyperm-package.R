#' tidyperm: Flexible Tidy Permutations and Bootstrapping for Networks
#'
#' `tidyperm` provides a small, tidy-friendly toolbox for inference on
#' network-structured data: vertex bootstrap, network jackknife, and a family
#' of network permutations (node, edge, and block-constrained variants),
#' along with QAP and QAP-DSP wrappers. The heavy resampling loops are
#' implemented in C++ via the `Rcpp` package.
#'
#' @keywords internal
#' @useDynLib tidyperm, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom magrittr %>%
"_PACKAGE"

#' Pipe operator
#'
#' See `magrittr::\link[magrittr]{\%>\%}` for details.
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL
