## Structured variance forms

#' Structured variance forms on the weighted-value scale
#'
#' A form is the matrix \eqn{\Sigma} of a variance estimator
#' \eqn{\hat V = u^\top \Sigma u}, with \eqn{u_k = w_k y_k} on the analysis
#' rows. It is stored as independent terms, never as a dense matrix. A term
#' maps rows to its units through an index (`unit`, `NA` for a row outside
#' the term) and holds disjoint blocks over those units. A block is one
#' stage kernel on one pool.
#'
#' Tier 1 blocks are diagonal, \eqn{S = \mathrm{diag}(a)}. Tier 2 blocks are
#' \eqn{S = A^{1/2}(I - v v^\top)A^{1/2}} with \eqn{A = \mathrm{diag}(a)},
#' \eqn{a \ge 0} and \eqn{\lVert v \rVert = 1}, positive semidefinite by
#' construction. Each block evaluates its quadratic form and applies a
#' factor \eqn{B} with \eqn{B B^\top = S} and as many columns as its rank,
#' both in time linear in its size.
#' @name variance_form
#' @noRd
NULL

abort_variance_form <- function(
  message,
  call = rlang::caller_env(),
  envir = parent.frame()
) {
  abort_samplyr(
    message,
    class = "samplyr_error_internal",
    call = call,
    envir = envir
  )
}

#' A tier 1 block, diag(a)
#' @noRd
variance_block_diagonal <- function(a, call = rlang::caller_env()) {
  check_variance_block_scale(a, call)
  structure(
    list(tier = 1L, kind = "diagonal", a = a),
    class = "samplyr_variance_block"
  )
}

#' A tier 2 block, A^(1/2) (I - v v^T) A^(1/2)
#' @noRd
variance_block_centered <- function(a, v, call = rlang::caller_env()) {
  check_variance_block_scale(a, call)
  if (
    length(v) != length(a) || any(!is.finite(v)) || abs(sum(v^2) - 1) > 1e-10
  ) {
    abort_variance_form(
      "A centered block needs a unit vector of its size.",
      call = call
    )
  }
  if (length(a) < 2L) {
    abort_variance_form(
      "A centered block needs at least two units.",
      call = call
    )
  }
  structure(
    list(tier = 2L, kind = "projector", a = a, v = v),
    class = "samplyr_variance_block"
  )
}

#' A tier 2 block, P A P with P = I - 1 1^T / n
#' @noRd
variance_block_centered_diagonal <- function(a, call = rlang::caller_env()) {
  check_variance_block_scale(a, call)
  if (length(a) < 2L) {
    abort_variance_form(
      "A centered block needs at least two units.",
      call = call
    )
  }
  structure(
    list(tier = 2L, kind = "centered_diagonal", a = a),
    class = "samplyr_variance_block"
  )
}

#' A tier 3 block of squared differences over pairs of its units
#'
#' `z' S z = sum_p c_p (z_i - z_j)^2`, PSD by construction. The factor has
#' one column per pair, so a cycle carries one column more than its rank,
#' and the column count is reported as the rank.
#' @param pairs A two-column integer matrix of unit positions.
#' @noRd
variance_block_difference <- function(pairs, c, n, call = rlang::caller_env()) {
  pairs <- matrix(as.integer(pairs), ncol = 2L)
  if (
    length(c) != nrow(pairs) ||
      any(!is.finite(c)) ||
      any(c < 0) ||
      any(pairs < 1L | pairs > n) ||
      any(pairs[, 1] == pairs[, 2])
  ) {
    abort_variance_form(
      "A difference block needs valid pairs and weights.",
      call = call
    )
  }
  structure(
    list(
      tier = 3L,
      kind = "difference",
      pairs = pairs,
      c = c,
      n = as.integer(n)
    ),
    class = "samplyr_variance_block"
  )
}

#' A tier 3 block of squared linear combinations of its units
#'
#' `z' S z = sum_r c_r (sum_j x_rj z_j)^2`, PSD by construction, with the
#' coefficients given as triplets: row `i`, unit position `j`, value `x`.
#' The factor has one column per row, and the column count is reported as
#' the rank, as for a difference block.
#' @noRd
variance_block_rows <- function(i, j, x, c, n, call = rlang::caller_env()) {
  i <- as.integer(i)
  j <- as.integer(j)
  if (
    length(i) != length(j) ||
      length(i) != length(x) ||
      any(!is.finite(x)) ||
      any(!is.finite(c)) ||
      any(c < 0) ||
      any(i < 1L | i > length(c)) ||
      any(j < 1L | j > n) ||
      anyDuplicated(cbind(i, j)) > 0L
  ) {
    abort_variance_form(
      "A rows block needs valid triplets and weights.",
      call = call
    )
  }
  structure(
    list(
      tier = 3L,
      kind = "rows",
      i = i,
      j = j,
      x = x,
      c = c,
      n = as.integer(n)
    ),
    class = "samplyr_variance_block"
  )
}

#' The rows of a rows block applied to Z, one row of the result per row
#' @noRd
variance_rows_apply <- function(block, z) {
  out <- matrix(0, length(block$c), ncol(z))
  sums <- rowsum(block$x * z[block$j, , drop = FALSE], block$i)
  out[as.integer(rownames(sums)), ] <- sums
  out
}

#' A block of a positive diagonal plus a low-rank part, D + U W U'
#'
#' With G = D^(-1/2) U = Q R (thin, pivoted QR of rank k), the block is
#' D^(1/2) (I + Q (M - I) Q') D^(1/2) with M = I + R W R', so it is PSD
#' exactly when the k x k matrix M is, and its factor
#' D^(1/2) (I + Q (M^(1/2) - I) Q') applies in time O(m k) per column. A
#' diagonal that is not positive, or a projection request, falls back to a
#' dense block, refused above `max_dense` units.
#' @noRd
variance_block_lowrank <- function(
  d,
  u,
  w,
  where,
  psd = "refuse",
  max_dense = 2000,
  call = rlang::caller_env()
) {
  u <- as.matrix(u)
  w <- as.matrix(w)
  m <- length(d)
  if (
    any(!is.finite(d)) ||
      nrow(u) != m ||
      ncol(u) != nrow(w) ||
      nrow(w) != ncol(w)
  ) {
    abort_variance_form(
      "A low-rank block needs a diagonal and matching U, W.",
      call = call
    )
  }
  w <- (w + t(w)) / 2
  dense <- function() {
    if (m > max_dense) {
      abort_samplyr(
        c(
          "The variance form of {where} has no structured factor, and its
           {m} units exceed the {max_dense} a dense block takes.",
          "i" = "Raise {.field max_pool} in {.arg variance_options} to build
                 it densely."
        ),
        class = "samplyr_error_variance_pool_too_large",
        call = call
      )
    }
    variance_block_dense_matrix(
      diag(d, m) + u %*% w %*% t(u),
      where,
      psd = psd,
      call = call
    )
  }
  # Unchecked, for evaluating an estimator whose form may be indefinite.
  if (m == 0L || identical(psd, "none")) {
    return(dense())
  }
  if (any(d <= 100 * .Machine$double.eps * max(1, abs(d)))) {
    return(dense())
  }
  root_d <- sqrt(d)
  g <- u / root_d
  k <- 0L
  q <- matrix(0, m, 0)
  r <- matrix(0, 0, ncol(u))
  if (ncol(u) > 0L) {
    decomposition <- qr(g, tol = 1e-12)
    k <- decomposition$rank
    if (k > 0L) {
      q <- qr.Q(decomposition)[, seq_len(k), drop = FALSE]
      r <- qr.R(decomposition)[seq_len(k), , drop = FALSE]
      r <- r[, order(decomposition$pivot), drop = FALSE]
    }
  }
  small <- diag(k) + r %*% w %*% t(r)
  eig <- eigen((small + t(small)) / 2, symmetric = TRUE)
  tol <- 100 * .Machine$double.eps * max(1, abs(eig$values))
  if (k > 0L && min(eig$values) < -tol) {
    # Projection is defined on the dense matrix, so it takes that route.
    if (identical(psd, "project")) {
      return(dense())
    }
    abort_samplyr(
      c(
        "The variance form of {where} is not positive semidefinite.",
        "i" = "Some linear combinations would get a negative variance.",
        "i" = "Projection to the nearest positive semidefinite form is
               available only as an explicit option, since it changes the
               estimator."
      ),
      class = "samplyr_error_variance_indefinite",
      call = call
    )
  }
  values <- pmax(eig$values, 0)
  root_minus_identity <- if (k > 0L) {
    eig$vectors %*% (sqrt(values) * t(eig$vectors)) - diag(k)
  } else {
    matrix(0, 0, 0)
  }
  structure(
    list(
      tier = 3L,
      kind = "lowrank",
      d = d,
      u = u,
      w = w,
      root_d = root_d,
      q = q,
      root_minus_identity = root_minus_identity,
      fscale = 1
    ),
    class = "samplyr_variance_block"
  )
}

#' A tier 4 block from a dense symmetric matrix, through the PSD policy
#'
#' The factor keeps the eigenvectors of the eigenvalues above the clipping
#' tolerance, scaled by their square roots, so its column count is the rank.
#' @noRd
variance_block_dense_matrix <- function(
  m,
  where,
  psd = "refuse",
  call = rlang::caller_env()
) {
  # Unchecked, for evaluating an estimator whose form may be indefinite. It
  # has a quadratic form and no factor.
  if (identical(psd, "none")) {
    return(structure(
      list(tier = 4L, kind = "raw", matrix = m),
      class = "samplyr_variance_block"
    ))
  }
  checked <- variance_psd_check(m, where, psd = psd, call = call)
  tol <- 100 * .Machine$double.eps * max(1, checked$values[1L])
  keep <- checked$values > tol
  factor <- checked$vectors[, keep, drop = FALSE] *
    rep(sqrt(checked$values[keep]), each = nrow(m))
  structure(
    list(
      tier = 4L,
      kind = "dense",
      factor = factor,
      projection = checked$projection
    ),
    class = "samplyr_variance_block"
  )
}

check_variance_block_scale <- function(a, call) {
  if (!is.numeric(a) || length(a) == 0L || any(!is.finite(a)) || any(a < 0)) {
    abort_variance_form(
      "A block scale must be finite and nonnegative.",
      call = call
    )
  }
}

## Kernels on one pool, in the weighted-value scale

#' SRS without replacement, sampling fraction f
#' @noRd
variance_kernel_srswor <- function(n, f = 0) {
  variance_block_centered(rep((1 - f) * n / (n - 1), n), rep(1 / sqrt(n), n))
}

#' SRS or PPS with replacement, on u = y / (n p)
#' @noRd
variance_kernel_wr <- function(n) variance_kernel_srswor(n, f = 0)

#' Poisson or Bernoulli, on u = y / pi
#' @noRd
variance_kernel_poisson <- function(pik) variance_block_diagonal(1 - pik)

#' Deville's approximations for fixed-size unequal probabilities
#' @noRd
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

#' Beaumont and Emond (2022), a Poisson second phase within a pool
#' @noRd
variance_kernel_beaumont_emond <- function(pik) {
  n <- length(pik)
  variance_block_centered(n / (n - 1) * (1 - pik), rep(1 / sqrt(n), n))
}

#' Brewer's approximation as survey's pps = "brewer" computes it,
#' n / (n - 1) sum (1 - pi_k) (z_k - mean(z))^2
#' @noRd
variance_kernel_brewer <- function(pik) {
  n <- length(pik)
  variance_block_centered_diagonal(n / (n - 1) * (1 - pik))
}

#' Horvitz-Thompson from the sampled units' joint probabilities
#'
#' Its matrix is indefinite in general, even under CPS, as the HT variance
#' estimator can be negative. Replication needs a PSD form, so HT is
#' evaluated unchecked (`psd = "none"`) or projected on request.
#' @noRd
variance_kernel_ht <- function(pik, pikl, where, psd = "none") {
  m <- (pikl - tcrossprod(pik)) / pikl
  diag(m) <- 1 - pik
  variance_block_dense_matrix(m, where, psd = psd)
}

#' Sen-Yates-Grundy for a fixed size, the Laplacian of
#' W_kl = (pi_k pi_l - pi_kl) / pi_kl
#'
#' Its weights can be negative, since a fixed size does not make them
#' nonnegative, so the count of such pairs is kept with the block and the
#' PSD policy decides.
#' @noRd
variance_kernel_syg <- function(pik, pikl, where, psd = "refuse") {
  w <- (tcrossprod(pik) - pikl) / pikl
  diag(w) <- 0
  m <- diag(rowSums(w), length(pik)) - w
  block <- variance_block_dense_matrix(m, where, psd = psd)
  block$negative_pairs <- sum(w[upper.tri(w)] < 0)
  block
}

#' A minimum-replacement pool read with replacement on its extra hits
#'
#' A unit's hits are the whole part of its expected hits or one more. The
#' units holding the extra hit are read as independent draws, each with the
#' mean of its hits' weighted values, so the block acts on the units' sums
#' through the factor 1 / hits.
#' @param hits The realized hits of each unit holding an extra hit.
#' @noRd
variance_kernel_pmr_wr <- function(hits) {
  m <- length(hits)
  variance_block_centered(m / (m - 1) / hits^2, rep(1 / sqrt(m), m))
}

#' Brewer's approximation on the extra hits of a minimum-replacement pool
#'
#' The extra hits are read as a high-entropy sample without replacement
#' with inclusion probabilities `frac`, which assumes an order of the pool
#' unrelated to the outcome. With A = m / (m - 1) (1 - f) and P the
#' centering, the block D P A P D with D = 1 / hits is a diagonal plus a
#' part of rank 2.
#' @noRd
variance_kernel_pmr_brewer <- function(
  frac,
  hits,
  where,
  psd = "refuse",
  call = rlang::caller_env()
) {
  m <- length(frac)
  a <- m / (m - 1) * (1 - frac)
  w <- matrix(c(0, -1 / m, -1 / m, sum(a) / m^2), 2L)
  variance_block_lowrank(
    a / hits^2,
    cbind(a / hits, 1 / hits),
    w,
    where,
    psd = psd,
    call = call
  )
}

#' Sen-Yates-Grundy on the extra hits of a minimum-replacement pool
#'
#' The extra hits form a sample of fixed size without replacement, with
#' inclusion probabilities the fractional parts `frac` of the expected hits
#' and joint probabilities read from the joint expectations
#' E(K_i K_j) = a_i a_j + a_i f_j + a_j f_i + pi_ij, where `whole` holds the
#' a_i (Chauvet 2021 for Chromy's method). A pair never selected together
#' leaves no unbiased form.
#' @noRd
variance_kernel_pmr_syg <- function(
  frac,
  whole,
  hits,
  joint,
  where,
  psd = "refuse",
  call = rlang::caller_env()
) {
  pikl <- joint - tcrossprod(whole) - outer(whole, frac) - outer(frac, whole)
  diag(pikl) <- frac
  if (any(pikl <= 1e-12)) {
    abort_samplyr(
      c(
        "The exact form of {where} needs every pair of its units to have a
         positive chance of selection together.",
        "x" = "Some pairs are never selected together.",
        "i" = "Use {.code minimum_replacement = \"approximate\"}."
      ),
      class = "samplyr_error_variance_joint_zero",
      call = call
    )
  }
  w <- (tcrossprod(frac) - pikl) / pikl
  diag(w) <- 0
  m <- (diag(rowSums(w), length(frac)) - w) / tcrossprod(hits)
  block <- variance_block_dense_matrix(m, where, psd = psd)
  block$negative_pairs <- sum(w[upper.tri(w)] < 0)
  block
}

#' The factor a minimum-replacement stage passes to the stages below a hit
#'
#' Hits draw their lower stages independently, so a unit of K hits adds K
#' times one hit's lower-stage variance. The with-replacement reading
#' already holds 1 / K of it for a unit with an extra hit, which leaves
#' 1 - 1 / K^2 per hit. The exact form holds f (1 - f) / (a + 1) of it in
#' expectation, against the mu it needs, which leaves
#' 1 - f (1 - f) / ((a + 1) mu) per hit. Brewer's approximation holds about
#' (1 - f) / K of it, which leaves 1 - (1 - f) / K^2.
#' @noRd
variance_pmr_multiplier <- function(hits, whole, frac, form) {
  if (identical(form, "syg")) {
    return(1 - frac * (1 - frac) / ((whole + 1) * (whole + frac)))
  }
  held <- if (identical(form, "brewer")) 1 - frac else 1
  ifelse(hits > whole, 1 - held / hits^2, 1)
}

#' Draws with replacement read on their residuals
#'
#' m / (m - q) times the sum of squared residuals of the draws' values on
#' the columns `a`, of rank q: the reading with replacement of the part of
#' the outcome the balancing variables do not fit.
#' @param a One row per draw.
#' @noRd
variance_kernel_wr_residual <- function(a, where, call = rlang::caller_env()) {
  a <- as.matrix(a)
  m <- nrow(a)
  if (any(!is.finite(a))) {
    abort_variance_form(
      "A balanced block needs one row of balancing values
                         per draw.",
      call = call
    )
  }
  decomposition <- qr(a, tol = 1e-10)
  q <- decomposition$rank
  if (m - q < 1L) {
    abort_samplyr(
      c(
        "The balanced sample of {where} has {m} hit{?s} beyond the whole
         parts for {q} independent balancing constraint{?s}.",
        "i" = "Its variance is estimated from the residuals of the
               balancing variables, which need more hits than
               constraints."
      ),
      class = "samplyr_error_variance_balanced_rank",
      call = call
    )
  }
  scale <- m / (m - q)
  basis <- qr.Q(decomposition)[, seq_len(q), drop = FALSE]
  block <- variance_block_lowrank(
    rep(scale, m),
    sqrt(scale) * basis,
    -diag(q),
    where,
    call = call
  )
  block$constraints <- q
  block
}

#' Successive differences in the sampler's order (Wolter 2007; Ash 2014)
#'
#' SD1 sums the n - 1 consecutive differences with the factor
#' n / (2 (n - 1)), SD2 the n differences around the circle with 1 / 2,
#' each times its finite population factor `fpc`, one value or one per pair
#' in the order of the pairs.
#' @noRd
variance_kernel_sd <- function(n, type = c("sd1", "sd2"), fpc = 1) {
  type <- with_error_class(rlang::arg_match(type), "samplyr_error_internal")
  if (n < 2L) {
    abort_variance_form("Successive differences need at least two units.")
  }
  if (identical(type, "sd1") || n == 2L) {
    pairs <- cbind(seq_len(n - 1L), seq_len(n - 1L) + 1L)
  } else {
    pairs <- cbind(c(seq_len(n - 1L), n), c(seq_len(n - 1L) + 1L, 1L))
  }
  scale <- if (identical(type, "sd1")) {
    n / (2 * (n - 1))
  } else if (n == 2L) {
    # The circle of two units passes the same pair twice.
    1
  } else {
    1 / 2
  }
  fpc <- rep_len(fpc, nrow(pairs))
  variance_block_difference(pairs, scale * fpc, n)
}

#' Successive differences with the finite population factor of each pair,
#' 1 - (pi_i + pi_j) / 2, which is 1 - f at equal probabilities
#' @noRd
variance_kernel_sd_pik <- function(pik, type) {
  block <- variance_kernel_sd(length(pik), type)
  block$c <- block$c *
    (1 - (pik[block$pairs[, 1]] + pik[block$pairs[, 2]]) / 2)
  block
}

#' The local mean form of spatially balanced samples (Grafstrom and Schelin
#' 2014): sum_i n_i / (n_i - 1) (z_i - mean of z over N_i)^2, where N_i holds
#' unit i and its neighbors and n_i is its size. It carries no finite
#' population factor.
#' @param unit,neighbor Positions of each unit and of one of its neighbors,
#'   one pair per row, every unit having at least one neighbor.
#' @noRd
variance_kernel_local_mean <- function(
  unit,
  neighbor,
  n,
  call = rlang::caller_env()
) {
  unit <- as.integer(unit)
  neighbor <- as.integer(neighbor)
  size <- 1L + tabulate(unit, n)
  if (n < 2L || any(size < 2L) || any(unit == neighbor)) {
    abort_variance_form(
      "A local mean block needs a neighbor for every unit.",
      call = call
    )
  }
  self <- seq_len(n)
  variance_block_rows(
    i = c(self, unit),
    j = c(self, neighbor),
    x = c(1 - 1 / size, -1 / size[unit]),
    c = size / (size - 1),
    n = n,
    call = call
  )
}

#' Deville and Tille (2005) for a balanced sample: the residuals of
#' z = y / pi on A = x / pi, weighted by c_k = (1 - pi_k) n / (n - q), q
#' the rank of the weighted A,
#'   S = D^(1/2) (I - Q Q') D^(1/2),  D = diag(c),  D^(1/2) A = Q R.
#' @param a The balancing variables over the probabilities, one row per
#'   unit, with the columns that fix the sample size.
#' @param landing The covariance of the HT totals of the columns of `a`
#'   over the design, or NULL. With it the block adds b' V b, the variance
#'   the landing phase gives the fitted part, b the coefficient of z on a:
#'   with D^(1/2) A = Q R on the q independent columns,
#'   S = D^(1/2) (I - Q (I - R^-T V R^-1) Q') D^(1/2).
#' @return The block, with `constraints`, the rank q.
#' @noRd
variance_kernel_deville_tille <- function(
  pik,
  a,
  where,
  landing = NULL,
  call = rlang::caller_env()
) {
  a <- as.matrix(a)
  n <- length(pik)
  if (nrow(a) != n || any(!is.finite(a))) {
    abort_variance_form(
      "A balanced block needs one row of balancing values
                         per unit.",
      call = call
    )
  }
  base <- 1 - pik
  decomposition <- qr(sqrt(base) * a, tol = 1e-10)
  q <- decomposition$rank
  if (n - q < 1L) {
    abort_samplyr(
      c(
        "The balanced sample of {where} has {n} unit{?s} outside certainty
         for {q} independent balancing constraint{?s}.",
        "i" = "Its variance is estimated from the residuals of the
               balancing variables, which need more units than
               constraints."
      ),
      class = "samplyr_error_variance_balanced_rank",
      call = call
    )
  }
  c_k <- base * n / (n - q)
  basis <- qr.Q(decomposition)[, seq_len(q), drop = FALSE]
  inner <- -diag(q)
  if (!is_null(landing)) {
    kept <- decomposition$pivot[seq_len(q)]
    # sqrt(c) A = Q R_c on the kept columns, R_c the factor above rescaled.
    r_c <- sqrt(n / (n - q)) *
      qr.R(decomposition)[seq_len(q), seq_len(q), drop = FALSE]
    half <- backsolve(r_c, diag(q))
    inner <- inner +
      crossprod(half, landing[kept, kept, drop = FALSE]) %*%
        half
    inner <- (inner + t(inner)) / 2
  }
  block <- variance_block_lowrank(
    c_k,
    sqrt(c_k) * basis,
    inner,
    where,
    call = call
  )
  block$constraints <- q
  block
}

## Operations on one block

#' @noRd
variance_block_size <- function(block) {
  switch(
    block$kind,
    dense = nrow(block$factor),
    raw = nrow(block$matrix),
    difference = block$n,
    rows = block$n,
    lowrank = length(block$d),
    length(block$a)
  )
}

#' The block times c, for the multiplier of a stage's term
#' @noRd
variance_block_scale <- function(block, c) {
  if (identical(block$kind, "dense")) {
    block$factor <- block$factor * sqrt(c)
  } else if (identical(block$kind, "raw")) {
    block$matrix <- block$matrix * c
  } else if (block$kind %in% c("difference", "rows")) {
    block$c <- block$c * c
  } else if (identical(block$kind, "lowrank")) {
    block$d <- block$d * c
    block$w <- block$w * c
    block$fscale <- block$fscale * sqrt(c)
  } else {
    block$a <- block$a * c
  }
  block
}

#' t(Z) S Z for a matrix Z with one row per unit of the block
#' @noRd
variance_block_quad <- function(block, z) {
  z <- as.matrix(z)
  switch(
    block$kind,
    diagonal = crossprod(z * sqrt(block$a)),
    projector = {
      za <- z * sqrt(block$a)
      crossprod(za) - tcrossprod(crossprod(za, block$v))
    },
    centered_diagonal = {
      zc <- z - rep(colMeans(z), each = nrow(z))
      crossprod(zc * sqrt(block$a))
    },
    dense = crossprod(crossprod(block$factor, z)),
    raw = crossprod(z, block$matrix %*% z),
    difference = {
      d <- z[block$pairs[, 1], , drop = FALSE] -
        z[block$pairs[, 2], , drop = FALSE]
      crossprod(d * sqrt(block$c))
    },
    rows = crossprod(variance_rows_apply(block, z) * sqrt(block$c)),
    lowrank = {
      uz <- crossprod(block$u, z)
      crossprod(z * sqrt(block$d)) + crossprod(uz, block$w %*% uz)
    }
  )
}

#' Where a projector block's v lies inside the support of a
#' @noRd
variance_block_projector <- function(block) {
  support <- block$a > 0
  abs(sum(block$v[support]^2) - 1) <= 1e-10
}

#' @noRd
variance_block_rank <- function(block) {
  if (identical(block$kind, "raw")) {
    abort_variance_form("An unchecked variance block has no factor.")
  }
  if (identical(block$kind, "dense")) {
    return(ncol(block$factor))
  }
  if (identical(block$kind, "difference")) {
    return(nrow(block$pairs))
  }
  if (identical(block$kind, "rows")) {
    return(length(block$c))
  }
  if (identical(block$kind, "lowrank")) {
    return(length(block$d))
  }
  m <- sum(block$a > 0)
  full <- m == length(block$a)
  switch(
    block$kind,
    diagonal = m,
    projector = if (m > 0L && variance_block_projector(block)) m - 1L else m,
    centered_diagonal = if (full) m - 1L else m
  )
}

#' The Householder reflector Q_h sending e_1 to the unit vector w, applied
#' to E with a zero row on top. Columns 2 to n of Q_h span the complement of
#' w.
#' @noRd
householder_complement <- function(w, e) {
  x <- rbind(0, e)
  h <- -w
  h[1L] <- h[1L] + 1
  hh <- sum(h^2)
  if (hh > 1e-24) {
    x <- x - (2 / hh) * h %*% crossprod(h, x)
  }
  x
}

#' B E for a factor B of the block with rank(S) columns
#'
#' E has one row per column of B. On the support P of a, a projector block
#' whose v lies in P uses the reflector of v_P. Otherwise it has full rank
#' on P and uses (I - g v v^T), the symmetric square root of I - v v^T. A
#' centered diagonal block P A P has, with every a_k > 0, the null vector
#' A^(-1/2) 1 in its factor P A^(1/2), which the reflector of that vector
#' removes. With some a_k = 0 its factor has full rank on the support.
#' @noRd
variance_block_factor <- function(block, e) {
  e <- as.matrix(e)
  rank <- variance_block_rank(block)
  if (nrow(e) != rank) {
    abort_variance_form("The factor draws do not match the block's rank.")
  }
  if (identical(block$kind, "dense")) {
    return(block$factor %*% e)
  }
  if (identical(block$kind, "lowrank")) {
    x <- e
    if (ncol(block$q) > 0L) {
      x <- x + block$q %*% (block$root_minus_identity %*% crossprod(block$q, e))
    }
    return(block$fscale * block$root_d * x)
  }
  if (identical(block$kind, "difference")) {
    w <- sqrt(block$c) * e
    out <- matrix(0, block$n, ncol(e))
    sums <- rowsum(rbind(w, -w), c(block$pairs[, 1], block$pairs[, 2]))
    out[as.integer(rownames(sums)), ] <- sums
    return(out)
  }
  if (identical(block$kind, "rows")) {
    w <- sqrt(block$c) * e
    out <- matrix(0, block$n, ncol(e))
    sums <- rowsum(block$x * w[block$i, , drop = FALSE], block$j)
    out[as.integer(rownames(sums)), ] <- sums
    return(out)
  }
  n <- length(block$a)
  support <- which(block$a > 0)
  if (identical(block$kind, "diagonal") && length(support) == n) {
    return(sqrt(block$a) * e)
  }
  out <- matrix(0, n, ncol(e))
  if (rank == 0L) {
    return(out)
  }
  root <- sqrt(block$a[support])
  switch(
    block$kind,
    diagonal = {
      out[support, ] <- root * e
    },
    projector = {
      v <- block$v[support]
      if (variance_block_projector(block)) {
        out[support, ] <- root * householder_complement(v, e)
      } else {
        s <- sum(v^2)
        g <- if (s > 0) (1 - sqrt(1 - s)) / s else 0
        out[support, ] <- root * (e - g * v %*% crossprod(v, e))
      }
    },
    centered_diagonal = {
      if (length(support) == n) {
        w <- 1 / root
        out[] <- root * householder_complement(w / sqrt(sum(w^2)), e)
      } else {
        out[support, ] <- root * e
      }
      out <- out - rep(colMeans(out), each = n)
    }
  )
  out
}

#' The coefficient matrix of a rows block, one row per row
#' @noRd
variance_rows_matrix <- function(block) {
  l <- matrix(0, length(block$c), block$n)
  l[cbind(block$i, block$j)] <- block$x
  l
}

#' The dense matrix of a block, for tests
#' @noRd
variance_block_dense <- function(block) {
  if (identical(block$kind, "dense")) {
    return(tcrossprod(block$factor))
  }
  if (identical(block$kind, "raw")) {
    return(block$matrix)
  }
  if (identical(block$kind, "lowrank")) {
    return(diag(block$d, length(block$d)) + block$u %*% block$w %*% t(block$u))
  }
  if (identical(block$kind, "difference")) {
    l <- matrix(0, nrow(block$pairs), block$n)
    l[cbind(seq_len(nrow(block$pairs)), block$pairs[, 1])] <- 1
    l[cbind(seq_len(nrow(block$pairs)), block$pairs[, 2])] <- -1
    return(crossprod(l * sqrt(block$c)))
  }
  if (identical(block$kind, "rows")) {
    return(crossprod(variance_rows_matrix(block) * sqrt(block$c)))
  }
  n <- length(block$a)
  switch(
    block$kind,
    diagonal = diag(block$a, n),
    projector = {
      root <- sqrt(block$a)
      m <- diag(n) - tcrossprod(block$v)
      root * m * rep(root, each = n)
    },
    centered_diagonal = {
      p <- diag(n) - matrix(1 / n, n, n)
      p %*% diag(block$a, n) %*% p
    }
  )
}

## Terms and forms

#' A term: rows mapped to units, and blocks partitioning the units
#'
#' `unit` gives each analysis row's unit position, NA outside the term.
#' `members` lists the unit positions of each block. A unit may have no row,
#' as a selected unit with no surviving row still counts in its pool.
#' @noRd
variance_term <- function(
  unit,
  blocks,
  members,
  n_units = NULL,
  call = rlang::caller_env()
) {
  unit <- as.integer(unit)
  n_units <- n_units %||% max(c(0L, unit), na.rm = TRUE)
  covered <- sort(unlist(members))
  if (
    !identical(covered, seq_len(n_units)) ||
      any(unit[!is.na(unit)] > n_units) ||
      length(blocks) != length(members) ||
      !all(vapply(
        seq_along(blocks),
        function(b) {
          variance_block_size(blocks[[b]]) == length(members[[b]])
        },
        logical(1)
      ))
  ) {
    abort_variance_form(
      "A variance term's blocks must partition its units.",
      call = call
    )
  }
  structure(
    list(
      unit = unit,
      blocks = blocks,
      members = lapply(members, as.integer),
      n_units = n_units
    ),
    class = "samplyr_variance_term"
  )
}

#' @noRd
variance_form <- function(terms, n_rows, call = rlang::caller_env()) {
  if (!all(vapply(terms, function(t) length(t$unit) == n_rows, logical(1)))) {
    abort_variance_form(
      "Every variance term must cover the analysis rows.",
      call = call
    )
  }
  structure(
    list(terms = terms, n_rows = n_rows),
    class = "samplyr_variance_form"
  )
}

#' Totals of the columns of U over a term's units
#' @noRd
variance_term_totals <- function(term, u) {
  u <- as.matrix(u)
  out <- matrix(0, term$n_units, ncol(u))
  inside <- !is.na(term$unit)
  if (any(inside)) {
    sums <- rowsum(u[inside, , drop = FALSE], term$unit[inside])
    out[as.integer(rownames(sums)), ] <- sums
  }
  out
}

#' t(U) Sigma U, the variances and covariances of the totals of U's columns
#' @noRd
variance_form_quad <- function(form, u) {
  u <- as.matrix(u)
  out <- matrix(0, ncol(u), ncol(u))
  for (term in form$terms) {
    totals <- variance_term_totals(term, u)
    for (b in seq_along(term$blocks)) {
      out <- out +
        variance_block_quad(
          term$blocks[[b]],
          totals[term$members[[b]], , drop = FALSE]
        )
    }
  }
  out
}

#' The ranks of the blocks, in the order their draws are consumed
#' @noRd
variance_form_ranks <- function(form) {
  unlist(lapply(form$terms, function(term) {
    vapply(term$blocks, variance_block_rank, integer(1))
  }))
}

#' Row perturbations D = sum_t G_t B_t E_t
#'
#' `e` is either the draws stacked by block, one row per unit of rank, or a
#' function of a block's rank returning that block's draws, so a stochastic
#' draw never holds the whole stack. Each block's rows are added to the
#' result in place, so no matrix of a term's units is formed.
#' @noRd
variance_form_perturb <- function(form, e, replicates = NULL) {
  ranks <- variance_form_ranks(form)
  draw <- if (is.function(e)) {
    e
  } else {
    e <- as.matrix(e)
    if (nrow(e) != sum(ranks)) {
      abort_variance_form("The factor draws do not match the form's rank.")
    }
    replicates <- ncol(e)
    starts <- cumsum(c(0L, ranks))
    position <- 0L
    function(r) {
      position <<- position + 1L
      e[starts[position] + seq_len(r), , drop = FALSE]
    }
  }
  out <- NULL
  for (term in form$terms) {
    inside <- which(!is.na(term$unit))
    rows_of_unit <- split(
      inside,
      factor(term$unit[inside], levels = seq_len(term$n_units))
    )
    for (b in seq_along(term$blocks)) {
      block <- term$blocks[[b]]
      members <- term$members[[b]]
      f <- variance_block_factor(block, draw(variance_block_rank(block)))
      rows <- unlist(rows_of_unit[members], use.names = FALSE)
      if (length(rows) == 0L) {
        next
      }
      counts <- lengths(rows_of_unit[members])
      if (any(counts != 1L)) {
        f <- f[rep.int(seq_along(members), counts), , drop = FALSE]
      }
      whole <- length(rows) == form$n_rows && !is.unsorted(rows)
      if (is_null(out) && whole) {
        out <- f
      } else {
        out <- out %||% matrix(0, form$n_rows, replicates)
        if (whole) {
          out <- out + f
        } else {
          out[rows, ] <- out[rows, , drop = FALSE] + f
        }
      }
    }
  }
  out %||% matrix(0, form$n_rows, replicates)
}

#' The dense n_rows x n_rows matrix of a form, for tests
#' @noRd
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
