## The positive semidefinite policy for dense variance blocks

#' Check a dense variance block, and reject or project an indefinite one
#'
#' Negative eigenvalues within `100 * eps * max(1, lambda_max)` are rounding
#' and are clipped. A larger negative eigenvalue is rejected by default. With
#' `psd = "projection"`, the negative eigenvalues are set to zero, which gives
#' the nearest positive semidefinite matrix in the Frobenius norm (Higham
#' 1988), with a warning and a record of what changed.
#' @param m A symmetric matrix.
#' @param where A label of the block, such as "stage 1, pool 3".
#' @return A list with the PSD `matrix`, its eigen `values` and `vectors`,
#'   and `projection`, NULL when nothing beyond rounding changed, otherwise
#'   the smallest eigenvalue, the relative Frobenius change and the number
#'   of directions lost.
#' @noRd
variance_psd_check <- function(
  m,
  where,
  psd = c("no_projection", "projection"),
  call = rlang::caller_env()
) {
  psd <- with_error_class(rlang::arg_match(psd), "samplyr_error_internal")
  m <- (m + t(m)) / 2
  eig <- eigen(m, symmetric = TRUE)
  values <- eig$values
  tol <- 100 * .Machine$double.eps * max(1, values[1L])
  lambda_min <- values[length(values)]
  negative <- values < -tol
  projection <- NULL
  if (any(negative)) {
    if (identical(psd, "no_projection")) {
      abort_samplyr(
        c(
          "The variance form of {where} is not positive semidefinite.",
          "i" = "Its smallest eigenvalue is {signif(lambda_min, 3)}, so some
                 linear combinations would get a negative variance.",
          "i" = "Use {.code psd = \"projection\"} in {.arg variance_options} to
                 project it to the nearest positive semidefinite form, which
                 changes the estimator."
        ),
        class = "samplyr_error_variance_indefinite",
        call = call
      )
    }
    projected <- pmax(values, 0)
    change <- sqrt(sum((values - projected)^2)) / sqrt(sum(values^2))
    projection <- list(
      lambda_min = lambda_min,
      frobenius = change,
      directions_lost = sum(negative)
    )
    warn_samplyr(
      c(
        "The variance form of {where} was projected to the nearest positive
         semidefinite form.",
        "i" = "Its smallest eigenvalue was {signif(lambda_min, 3)}, and the
               projection changed it by {signif(100 * change, 3)}% in the
               Frobenius norm, dropping {sum(negative)} direction{?s}.",
        "i" = "The change is measured on the matrix and does not describe the
               coverage of the intervals."
      ),
      class = "samplyr_warning_psd_projected"
    )
  }
  values <- pmax(values, 0)
  list(
    matrix = eig$vectors %*% (values * t(eig$vectors)),
    values = values,
    vectors = eig$vectors,
    projection = projection
  )
}
