#' Tidy coefficients + goodness-of-fit from a model
#'
#' Convenience wrapper around `broom::tidy()` + `broom::glance()` that
#' stacks coefficients and goodness-of-fit statistics into a single long
#' tibble with columns `term`, `estimate`, `type`.
#'
#' @param model A model object understood by [broom::tidy()] and
#'   [broom::glance()] (e.g. `lm`, `glm`).
#' @return A tibble with columns `term`, `estimate`, `type`. `type` is
#'   either `"coef"` (coefficient) or `"gof"` (goodness-of-fit).
#' @export
#' @examples
#' m <- stats::lm(hp ~ cyl + disp, data = mtcars)
#' get_stat(m)
get_stat <- function(model) {
  coef <- broom::tidy(model)
  coef <- dplyr::mutate(dplyr::select(coef, "term", "estimate"), type = "coef")

  gof  <- broom::glance(model)
  gof  <- tidyr::pivot_longer(gof, cols = dplyr::everything(),
                              names_to = "term", values_to = "estimate")
  gof  <- dplyr::mutate(gof, type = "gof")

  tibble::as_tibble(dplyr::bind_rows(coef, gof))
}
