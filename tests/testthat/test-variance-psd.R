## The positive semidefinite policy for dense variance blocks

## A symmetric matrix with chosen eigenvalues, rotated so the check cannot
## read them off the diagonal.
with_eigenvalues <- function(values) {
  q <- qr.Q(qr(matrix(c(2, 1, 0, 1, 3, 1, 0, 1, 4), 3, 3)))
  q %*% diag(values) %*% t(q)
}

test_that("an indefinite form is an error by class", {
  m <- with_eigenvalues(c(2, 1, -0.5))
  expect_error(
    variance_psd_check(m, "stage 1, pool 2"),
    class = "samplyr_error_variance_indefinite"
  )
})

test_that("projection warns by class and records its effect", {
  m <- with_eigenvalues(c(2, 1, -0.5))
  expect_warning(
    res <- variance_psd_check(m, "stage 1, pool 2", psd = "projection"),
    class = "samplyr_warning_psd_projected"
  )
  expect_equal(res$values, c(2, 1, 0))
  expect_equal(res$matrix, with_eigenvalues(c(2, 1, 0)), tolerance = 1e-12)
  expect_equal(res$projection$lambda_min, -0.5)
  expect_equal(res$projection$directions_lost, 1L)
  expect_equal(res$projection$frobenius, 0.5 / sqrt(4 + 1 + 0.25))
})

test_that("rounding below zero is clipped without an error", {
  # The tolerance is 100 * eps * 3, about 6.7e-14, so -3e-14 is rounding,
  # and it stays negative after the rotation.
  m <- with_eigenvalues(c(3, 1, -3e-14))
  expect_lt(min(eigen(m, symmetric = TRUE, only.values = TRUE)$values), 0)
  expect_no_condition(res <- variance_psd_check(m, "stage 1"))
  expect_null(res$projection)
  expect_true(all(res$values >= 0))
  expect_equal(res$matrix, m, tolerance = 1e-12)
})

test_that("a PSD form passes unchanged", {
  m <- with_eigenvalues(c(5, 2, 0.5))
  res <- variance_psd_check(m, "stage 1")
  expect_null(res$projection)
  expect_equal(res$matrix, m, tolerance = 1e-12)
  expect_equal(res$values, c(5, 2, 0.5))
})
