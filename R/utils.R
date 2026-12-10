#' @noRd
is_finite_numeric <- function(x) {
  is.numeric(x) &&
    length(x) > 0 &&
    !anyNA(x) &&
    all(is.finite(x))
}

#' @noRd
is_integerish_numeric <- function(x, tol = sqrt(.Machine$double.eps)) {
  is_finite_numeric(x) &&
    all(abs(x - round(x)) <= tol)
}

#' Resolved certainty: an inclusion probability numerically equal to one
#'
#' Takes inclusion probabilities, never expected hits.
#' @noRd
is_certainty_probability <- function(p, tol = 100 * .Machine$double.eps) {
  is.finite(p) & p >= 1 - tol
}
