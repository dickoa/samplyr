## Variance-form tools the tests use and no route of the package calls

# Deville's approximations for fixed-size unequal probabilities
variance_kernel_deville <- function(pik, type = 1L) {
  n <- length(pik)
  q <- 1 - pik
  c_k <- if (identical(type, 1L)) {
    q * n / (n - 1)
  } else {
    q / (1 - sum((q / sum(q))^2))
  }
  variance_block_centered(c_k, sqrt(c_k) / sqrt(sum(c_k)))
}

# Beaumont and Emond (2022), a Poisson second phase within a pool
variance_kernel_beaumont_emond <- function(pik) {
  n <- length(pik)
  variance_block_centered(n / (n - 1) * (1 - pik), rep(1 / sqrt(n), n))
}

# Horvitz-Thompson from the sampled units' joint probabilities. Its matrix is indefinite in general, even under CPS, as the HT variance
# estimator can be negative. Replication needs a PSD form, so HT is
# evaluated unchecked (`psd = "none"`) or projected on request.
variance_kernel_ht <- function(pik, pikl, where, psd = "none") {
  m <- (pikl - tcrossprod(pik)) / pikl
  diag(m) <- 1 - pik
  variance_block_dense_matrix(m, where, psd = psd)
}

# The dense n_rows x n_rows matrix of a form
variance_form_dense <- function(form) {
  out <- matrix(0, form$n_rows, form$n_rows)
  for (term in form$terms) {
    s <- matrix(0, term$n_units, term$n_units)
    for (b in seq_along(term$blocks)) {
      m <- term$members[[b]]
      s[m, m] <- variance_block_dense(term$blocks[[b]])
    }
    g <- matrix(0, form$n_rows, term$n_units)
    inside <- which(!is.na(term$unit))
    g[cbind(inside, term$unit[inside])] <- 1
    out <- out + g %*% s %*% t(g)
  }
  out
}

# The variance of the weighted total of y under the input's form
variance_input_total <- function(input, form, y) {
  u <- input$weight * y
  u[input$weight == 0] <- 0
  variance_form_quad(form, u)[1, 1]
}
