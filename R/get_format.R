#' Reshape an array of adjacency matrices into modellable data
#'
#' Given the `n x n x k` array produced by [get_adj()], reshape it for
#' modelling. By default returns the array unchanged. With
#' `type = "edgewise"` it stacks the matrices into an `(n*n) x k` numeric
#' matrix (one row per cell of the network). Supply `myfun` for a custom
#' reshape.
#'
#' @param data An array of adjacency matrices from [get_adj()].
#' @param type Optional preset. Currently only `"edgewise"`.
#' @param myfun Optional `function(array) -> any` for a custom reshape.
#' @return Either the original array, the edgewise matrix, or the result
#'   of `myfun(data)`.
#' @seealso [get_adj()].
#' @export
get_format <- function(data, type = NULL, myfun = NULL) {
  if (!is.null(myfun)) return(myfun(data))
  if (is.null(type))   return(data)
  if (type == "edgewise") {
    vars  <- dimnames(data)[[3]]
    dims  <- dim(data)
    out   <- matrix(data, nrow = dims[1] * dims[2], ncol = dims[3])
    colnames(out) <- vars
    return(out)
  }
  stop("Unknown 'type': ", type)
}
