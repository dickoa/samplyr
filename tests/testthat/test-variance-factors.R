## Replicate factors drawn from a structured variance form

## A form with two terms over shared rows, so a replicate variance is exact
## only if the entries between terms and between blocks are.
factor_test_form <- function() {
  variance_form(
    list(
      variance_term(
        c(1, 1, 2, 3, 3, 4),
        list(variance_kernel_srswor(4, 0.2)),
        list(1:4)
      ),
      variance_term(
        c(NA, 1, 2, 3, 4, 5),
        list(
          variance_kernel_poisson(c(0.5, 0.25)),
          variance_kernel_deville(c(0.6, 0.3, 0.5))
        ),
        list(1:2, 3:5)
      )
    ),
    6
  )
}

## The replicate covariance matrix of the totals of U's columns, as survey
## computes it from replicate weights.
replicate_covariance <- function(rep, u) {
  totals <- crossprod(rep$factors, u)
  full <- colSums(u)
  centre <- if (rep$mse) full else colMeans(totals)
  rep$scale * crossprod(sweep(totals, 2L, centre))
}

factor_test_values <- function() {
  set.seed(11)
  matrix(stats::rnorm(6 * 4), 6, 4)
}

## Exactness (rung 1)

test_that("exact and Fay replicates reproduce the form for every total", {
  form <- factor_test_form()
  u <- factor_test_values()
  target <- t(u) %*% variance_form_dense(form) %*% u
  cases <- list(
    exact_mse = list(method = "exact", mse = TRUE),
    exact_mean = list(method = "exact", mse = FALSE),
    fay_mse = list(method = "fay", mse = TRUE),
    fay_mean = list(method = "fay", mse = FALSE)
  )
  checked <- character(0)
  for (case in names(cases)) {
    set.seed(3)
    rep <- variance_replicate_factors(
      form,
      replicates = 9L,
      method = cases[[case]]$method,
      mse = cases[[case]]$mse
    )
    expect_equal(
      replicate_covariance(rep, u),
      target,
      tolerance = 1e-10,
      info = case
    )
    # The replicate mean of a total is the full-sample total.
    expect_equal(
      colMeans(crossprod(rep$factors, u)),
      colSums(u),
      tolerance = 1e-12,
      info = case
    )
    checked <- c(checked, case)
  }
  expect_setequal(checked, names(cases))
})

test_that("exactness survives a tau above one", {
  # A large perturbation forces tau > 1, which rescales every factor alike.
  form <- variance_form(
    list(variance_term(
      1:3,
      list(variance_block_diagonal(c(40, 10, 5))),
      list(1:3)
    )),
    3
  )
  u <- diag(3)
  for (method in c("exact", "fay")) {
    set.seed(5)
    rep <- variance_replicate_factors(form, replicates = 6L, method = method)
    expect_gt(rep$tau, 1)
    expect_equal(
      replicate_covariance(rep, u),
      diag(c(40, 10, 5)),
      tolerance = 1e-10,
      info = method
    )
  }
})

test_that("Fay's draws have orthogonal centered rows for any rank", {
  checked <- integer(0)
  for (r in c(1L, 3L, 7L, 11L, 20L, 50L)) {
    q <- variance_fay_draws(r)
    expect_equal(nrow(q), r)
    expect_gt(ncol(q), r)
    expect_equal(rowSums(q), rep(0, r), tolerance = 1e-12, info = r)
    expect_equal(tcrossprod(q), diag(r), tolerance = 1e-12, info = r)
    checked <- c(checked, r)
  }
  expect_setequal(checked, c(1L, 3L, 7L, 11L, 20L, 50L))
})

test_that("exact replicates require more replicates than the rank", {
  form <- factor_test_form()
  r <- sum(variance_form_ranks(form))
  expect_equal(r, 7L)
  expect_error(
    variance_replicate_factors(form, replicates = r, method = "exact"),
    class = "samplyr_error_replicates_below_rank"
  )
  expect_no_error(
    variance_replicate_factors(form, replicates = r + 1L, method = "exact")
  )
})

## The choice of tau (rung 1)

test_that("tau is the smallest value keeping weighted factors above the floor", {
  form <- variance_form(
    list(variance_term(
      1:4,
      list(variance_block_diagonal(c(9, 1, 25, 0.01))),
      list(1:4)
    )),
    4
  )
  set.seed(8)
  rep <- variance_replicate_factors(form, replicates = 50L)
  expect_gt(rep$tau, 1)
  expect_equal(min(rep$factors), 0.01)
  # A row of weight zero does not constrain tau.
  set.seed(8)
  free <- variance_replicate_factors(
    form,
    replicates = 50L,
    weights = c(1, 1, 0, 1)
  )
  expect_equal(min(free$factors[-3, ]), 0.01)
  expect_lt(free$tau, rep$tau)
  expect_lt(min(free$factors[3, ]), 0.01)
  # Small perturbations keep tau at one.
  small <- variance_form(
    list(variance_term(
      1:2,
      list(variance_block_diagonal(c(1e-4, 1e-4))),
      list(1:2)
    )),
    2
  )
  expect_equal(variance_replicate_factors(small, replicates = 20L)$tau, 1)
})

## The stochastic bootstrap (rung 3)

# One draw of R replicates estimates the variance with relative standard
# error about sqrt(2 / R), 0.045 at R = 1000. Over ten seeds the mean
# relative error has standard error about 0.014, and the band is four of
# those. A single seed is within five of its standard errors.
test_that("bootstrap replicate variances are unbiased within a band fixed in advance", {
  form <- factor_test_form()
  u <- c(3, -1, 2, 4, 0.5, -2)
  target <- drop(t(u) %*% variance_form_dense(form) %*% u)
  errors <- vapply(
    1:10,
    function(seed) {
      set.seed(seed)
      rep <- variance_replicate_factors(form, replicates = 1000L)
      replicate_covariance(rep, matrix(u))[1, 1] / target - 1
    },
    numeric(1)
  )
  expect_lt(abs(mean(errors)), 4 * sqrt(2 / 1000) / sqrt(10))
  expect_true(all(abs(errors) < 5 * sqrt(2 / 1000)))
})

test_that("a form of rank zero has no replicate factors", {
  form <- variance_form(
    list(variance_term(1:2, list(variance_block_diagonal(c(0, 0))), list(1:2))),
    2
  )
  expect_error(
    variance_replicate_factors(form),
    class = "samplyr_error_internal"
  )
})
