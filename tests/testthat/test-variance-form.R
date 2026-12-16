## Structured variance forms

## A CPS design on six units, its sampled pairs those of units 1, 3 and 4
cps_test_design <- function() enum_cps(c(1, 2, 0.5, 3, 1.5, 1), 3)
cps_test_pik <- function() enum_mean_hits(cps_test_design())[c(1, 3, 4)]
cps_test_joint <- function() {
  enum_joint_hits(cps_test_design())[c(1, 3, 4), c(1, 3, 4)]
}

## Closed forms of each kernel (rung 1)

test_that("the SRSWOR kernel is the textbook centered form", {
  n <- 4
  f <- 0.25
  expected <- (1 - f) * n / (n - 1) * (diag(n) - matrix(1 / n, n, n))
  expect_equal(variance_block_dense(variance_kernel_srswor(n, f)), expected)
  expect_equal(
    variance_block_dense(variance_kernel_wr(n)),
    n / (n - 1) * (diag(n) - matrix(1 / n, n, n))
  )
})

test_that("Deville's kernels are diag(c) - c c' / sum(c)", {
  pik <- c(0.2, 0.5, 0.7, 0.4, 0.2)
  q <- 1 - pik
  n <- length(pik)
  for (type in 1:2) {
    c_k <- if (type == 1L) q * n / (n - 1) else q / (1 - sum((q / sum(q))^2))
    expect_equal(
      variance_block_dense(variance_kernel_deville(pik, type)),
      diag(c_k) - tcrossprod(c_k) / sum(c_k)
    )
  }
})

test_that("Deville's kernels are SRSWOR at equal probabilities", {
  pik <- rep(0.3, 5)
  srs <- variance_block_dense(variance_kernel_srswor(5, 0.3))
  expect_equal(variance_block_dense(variance_kernel_deville(pik, 1L)), srs)
  expect_equal(variance_block_dense(variance_kernel_deville(pik, 2L)), srs)
})

test_that("the Beaumont-Emond kernel scales the centered form by 1 - pi", {
  pik <- c(0.5, 0.25, 0.75)
  n <- 3
  d <- diag(sqrt(1 - pik))
  expected <- n / (n - 1) * d %*% (diag(n) - matrix(1 / n, n, n)) %*% d
  expect_equal(
    variance_block_dense(variance_kernel_beaumont_emond(pik)),
    expected
  )
})

test_that("Brewer's kernel is n / (n - 1) P A P", {
  pik <- c(0.2, 0.5, 0.7, 0.4)
  n <- 4
  p <- diag(n) - matrix(1 / n, n, n)
  expect_equal(
    variance_block_dense(variance_kernel_brewer(pik)),
    n / (n - 1) * p %*% diag(1 - pik) %*% p
  )
})

test_that("Brewer's kernel is survey's pps = \"brewer\" (route check)", {
  # Rung 4: survey is another implementation, so this shows agreement with
  # today's linearized route, not correctness.
  skip_if_not_installed("survey")
  pik <- c(0.12, 0.4, 0.25, 0.6, 0.31, 0.08, 0.55)
  y <- c(3, 10, 4, 15, 7, 2, 12)
  d <- data.frame(y = y, p = pik)
  linearized <- as.numeric(stats::vcov(survey::svytotal(
    ~y,
    survey::svydesign(ids = ~1, probs = ~p, fpc = ~p, data = d, pps = "brewer")
  )))
  expect_equal(
    variance_block_quad(variance_kernel_brewer(pik), y / pik)[1, 1],
    linearized
  )
})

test_that("successive differences are the sums of squared differences", {
  z <- c(3, 1, 4, 1, 5)
  n <- 5
  expect_equal(
    variance_block_quad(variance_kernel_sd(n, "sd1", fpc = 0.8), z)[1, 1],
    0.8 * n / (2 * (n - 1)) * sum(diff(z)^2)
  )
  expect_equal(
    variance_block_quad(variance_kernel_sd(n, "sd2", fpc = 0.8), z)[1, 1],
    0.8 / 2 * (sum(diff(z)^2) + (z[n] - z[1])^2)
  )
  # Per-pair factors weight each difference.
  expect_equal(
    variance_block_quad(
      variance_kernel_sd(4, "sd1", fpc = c(0.9, 0.5, 0.7)),
      z[1:4]
    )[1, 1],
    4 / 6 * sum(c(0.9, 0.5, 0.7) * diff(z[1:4])^2)
  )
})

test_that("the SD kernels are svrep's matrices (route check)", {
  # Rung 4: svrep is another implementation of the same definitions.
  skip_if_not_installed("svrep")
  skip_if_not_installed("Matrix")
  checked <- character(0)
  for (n in c(2L, 3L, 6L)) {
    for (type in c("sd1", "sd2")) {
      ours <- variance_block_dense(variance_kernel_sd(n, type, fpc = 1 - 0.2))
      theirs <- as.matrix(svrep:::make_sd_matrix(
        n,
        f = 0.2,
        type = toupper(type)
      ))
      expect_equal(
        ours,
        unname(theirs),
        tolerance = 1e-12,
        info = paste(type, n)
      )
      checked <- c(checked, paste(type, n))
    }
  }
  expect_length(checked, 6L)
})

test_that("the joint-probability kernels have their closed forms", {
  pik <- cps_test_pik()
  pikl <- cps_test_joint()
  ht <- (pikl - tcrossprod(pik)) / pikl
  diag(ht) <- 1 - pik
  expect_equal(
    variance_block_dense(variance_kernel_ht(pik, pikl, "t")),
    ht,
    tolerance = 1e-12
  )
  # SYG: (1/2) sum_kl W_kl (z_k - z_l)^2.
  z <- c(2, -1, 4)
  w <- (tcrossprod(pik) - pikl) / pikl
  diag(w) <- 0
  syg <- sum(w * outer(z, z, "-")^2) / 2
  expect_equal(
    variance_block_quad(variance_kernel_syg(pik, pikl, "t"), z)[1, 1],
    syg
  )
})

test_that("the Poisson kernel is diag(1 - pi)", {
  pik <- c(0.1, 0.6, 1)
  expect_equal(
    variance_block_dense(variance_kernel_poisson(pik)),
    diag(1 - pik)
  )
})

test_that("the local mean kernel is the sum of squared local residuals", {
  # Neighborhoods of unequal sizes, as ties give.
  unit <- c(1, 1, 2, 3, 3, 4, 5, 5)
  neighbor <- c(2, 3, 1, 1, 4, 3, 4, 3)
  z <- c(1.5, -2, 0.25, 4, 3)
  expected <- sum(vapply(
    1:5,
    function(i) {
      group <- c(i, neighbor[unit == i])
      m <- length(group)
      m / (m - 1) * (z[i] - mean(z[group]))^2
    },
    0
  ))
  block <- variance_kernel_local_mean(unit, neighbor, 5)
  expect_equal(variance_block_quad(block, z)[1, 1], expected)
  # No finite population factor: a constant has no variance, and nothing
  # else is scaled by the probabilities.
  expect_equal(variance_block_quad(block, rep(7, 5))[1, 1], 0)
  expect_error(
    variance_kernel_local_mean(c(1, 2), c(2, 1), 3),
    class = "samplyr_error_internal"
  )
})

test_that("the Deville-Tille kernel is the weighted residual sum of squares", {
  pik <- c(0.2, 0.5, 0.7, 0.4, 0.3, 0.6)
  x <- cbind(pik, c(3, 1, 4, 1, 5, 9), c(2, 7, 1, 8, 2, 8))
  a <- x / pik
  z <- c(1.5, -2, 0.25, 4, 3, 1)
  n <- length(pik)
  c_k <- (1 - pik) * n / (n - 3)
  residual <- stats::lm.wfit(a, z, c_k)$residuals
  block <- variance_kernel_deville_tille(pik, a, "test")
  expect_equal(block$constraints, 3L)
  expect_equal(variance_block_quad(block, z)[1, 1], sum(c_k * residual^2))
  # Balanced on its size alone, it is Deville's first approximation.
  expect_equal(
    variance_block_dense(variance_kernel_deville_tille(pik, a[, 1], "test")),
    variance_block_dense(variance_kernel_deville(pik, 1L))
  )
  # A dependent column costs no degree of freedom.
  twice <- variance_kernel_deville_tille(pik, cbind(a, a[, 2] * 2), "test")
  expect_equal(twice$constraints, 3L)
  expect_equal(variance_block_dense(twice), variance_block_dense(block))
})

test_that("a balanced pool with no unit beyond its constraints is refused", {
  pik <- c(0.2, 0.5, 0.7)
  a <- cbind(1, c(3, 1, 4), c(2, 7, 1))
  expect_error(
    variance_kernel_deville_tille(pik, a, "stage 1, pool 1"),
    class = "samplyr_error_variance_balanced_rank"
  )
  expect_snapshot(
    variance_kernel_deville_tille(pik, a, "stage 1, pool 1"),
    error = TRUE
  )
})

## Every block kind, swept for the properties of a factored PSD form

block_kinds <- function() {
  list(
    diagonal = variance_kernel_poisson(c(0.2, 0.9, 0.5)),
    diagonal_with_zero = variance_kernel_poisson(c(0.2, 1, 0.5, 1)),
    srswor = variance_kernel_srswor(5, 0.4),
    wr = variance_kernel_wr(2),
    deville_1 = variance_kernel_deville(c(0.2, 0.5, 0.7, 0.4)),
    deville_2 = variance_kernel_deville(c(0.2, 0.5, 0.7, 0.4), 2L),
    # c_k = 0 for a unit of probability one, with v zero there too.
    deville_with_certainty = variance_kernel_deville(c(0.3, 1, 0.6)),
    beaumont_emond = variance_kernel_beaumont_emond(c(0.6, 0.3, 0.9)),
    # a_k = 0 where v is not, so v is outside the support and the block has
    # full rank on it.
    beaumont_emond_with_certainty = variance_kernel_beaumont_emond(c(
      0.6,
      1,
      0.9
    )),
    brewer = variance_kernel_brewer(c(0.2, 0.5, 0.7, 0.4)),
    # a_k = 0 for a unit of probability one: full rank on the others.
    brewer_with_certainty = variance_kernel_brewer(c(0.2, 1, 0.7)),
    syg = variance_kernel_syg(cps_test_pik(), cps_test_joint(), "test"),
    sd1 = variance_kernel_sd(5, "sd1", fpc = 0.8),
    sd1_per_pair = variance_kernel_sd(4, "sd1", fpc = c(0.9, 0.5, 0.7)),
    # A cycle has one factor column more than its rank.
    sd2 = variance_kernel_sd(5, "sd2", fpc = 0.8),
    sd2_two = variance_kernel_sd(2, "sd2"),
    # One factor column per unit, and every row sums to zero.
    local_mean = variance_kernel_local_mean(
      unit = c(1, 1, 2, 3, 3, 4, 5, 5),
      neighbor = c(2, 3, 1, 1, 4, 3, 4, 3),
      n = 5
    ),
    # One factor column per unit, for a rank of n minus the constraints.
    deville_tille = variance_kernel_deville_tille(
      c(0.2, 0.5, 0.7, 0.4, 0.3),
      cbind(1, c(3, 1, 4, 1, 5) / c(0.2, 0.5, 0.7, 0.4, 0.3)),
      "test"
    )
  )
}

## Factor columns beyond the matrix rank, by kind
block_extra_columns <- function() {
  c(sd2 = 1L, local_mean = 1L, deville_tille = 2L)
}


test_that("every block's factor reproduces it with as many columns as its rank", {
  checked <- character(0)
  for (kind in names(block_kinds())) {
    block <- block_kinds()[[kind]]
    dense <- variance_block_dense(block)
    rank <- variance_block_rank(block)
    extra <- block_extra_columns()[kind]
    extra <- if (is.na(extra)) 0L else extra[[1]]
    expect_equal(qr(dense, tol = 1e-9)$rank, rank - extra, info = kind)
    factor <- variance_block_factor(block, diag(rank))
    expect_equal(ncol(factor), rank, info = kind)
    expect_equal(tcrossprod(factor), dense, tolerance = 1e-12, info = kind)
    # Units outside the support have no draw, except in a centered block,
    # where the centering spreads the others' draws to them.
    if (block$kind %in% c("diagonal", "projector")) {
      expect_true(all(factor[block$a == 0, ] == 0), info = kind)
    }
    expect_equal(dense, t(dense), info = kind)
    expect_gte(
      min(eigen(dense, symmetric = TRUE, only.values = TRUE)$values),
      -1e-12
    )
    checked <- c(checked, kind)
  }
  expect_setequal(checked, names(block_kinds()))
  expect_equal(
    vapply(block_kinds(), variance_block_rank, integer(1)),
    c(
      diagonal = 3L,
      diagonal_with_zero = 2L,
      srswor = 4L,
      wr = 1L,
      deville_1 = 3L,
      deville_2 = 3L,
      deville_with_certainty = 1L,
      beaumont_emond = 2L,
      beaumont_emond_with_certainty = 2L,
      brewer = 3L,
      brewer_with_certainty = 2L,
      syg = 2L,
      sd1 = 4L,
      sd1_per_pair = 3L,
      sd2 = 5L,
      sd2_two = 1L,
      local_mean = 5L,
      deville_tille = 5L
    )
  )
})

test_that("a block's quadratic form agrees with its dense matrix", {
  z <- cbind(c(1.5, -2, 0.25, 4, 3), c(0, 1, 1, -1, 2))
  for (kind in names(block_kinds())) {
    block <- block_kinds()[[kind]]
    zb <- z[seq_len(variance_block_size(block)), , drop = FALSE]
    expect_equal(
      variance_block_quad(block, zb),
      t(zb) %*% variance_block_dense(block) %*% zb,
      info = kind
    )
  }
})

test_that("a block's entries are those of its dense matrix", {
  # The two-phase forms use blocks entry by entry.
  for (kind in names(block_kinds())) {
    block <- block_kinds()[[kind]]
    dense <- variance_block_dense(block)
    n <- nrow(dense)
    i <- rev(seq_len(n))[seq_len(min(n, 3L))]
    j <- seq_len(min(n, 2L))
    expect_equal(
      variance_block_entries(block, i, j),
      dense[i, j, drop = FALSE],
      info = kind,
      ignore_attr = TRUE
    )
    expect_equal(
      variance_block_entries(block, i, diagonal = TRUE),
      diag(dense)[i],
      info = kind
    )
  }
})

test_that("scaling a block by c scales its matrix by c", {
  # The multiplier of a stage's term reaches every kind through this.
  blocks <- c(
    block_kinds(),
    list(ht = variance_kernel_ht(cps_test_pik(), cps_test_joint(), "test"))
  )
  for (kind in names(blocks)) {
    block <- blocks[[kind]]
    expect_equal(
      variance_block_dense(variance_block_scale(block, 0.36)),
      0.36 * variance_block_dense(block),
      info = kind
    )
  }
})

test_that("a block does not depend on the order of its units", {
  pik <- c(0.2, 0.5, 0.7, 0.4)
  perm <- c(3, 1, 4, 2)
  expect_equal(
    variance_block_dense(variance_kernel_deville(pik[perm], 2L)),
    variance_block_dense(variance_kernel_deville(pik, 2L))[perm, perm]
  )
})

test_that("blocks stop with an error on what has no centered form", {
  expect_error(variance_kernel_srswor(1), class = "samplyr_error_internal")
  expect_error(
    variance_block_centered(c(1, 1), c(1, 1)),
    class = "samplyr_error_internal"
  )
  expect_error(
    variance_block_diagonal(c(1, -1)),
    class = "samplyr_error_internal"
  )
  expect_error(
    variance_term(1:3, list(variance_kernel_wr(2)), list(1:2)),
    class = "samplyr_error_internal"
  )
})

## Forms against enumeration of every sample (rung 2)

## The expectation of the estimator over every sample, against the true
## variance of the HT total.
form_expectation <- function(design, estimator) {
  sum(design$prob * apply(design$hits, 1L, estimator))
}

test_that("the SRSWOR form is unbiased over every sample", {
  y <- c(3, 1, 4, 1, 5, 9)
  N <- 6
  n <- 3
  design <- enum_srswor(N, n)
  estimator <- function(hits) {
    u <- (N / n) * y[hits == 1]
    form <- variance_form(
      list(variance_term(
        seq_len(n),
        list(variance_kernel_srswor(n, n / N)),
        list(seq_len(n))
      )),
      n
    )
    variance_form_quad(form, u)[1, 1]
  }
  expect_equal(
    form_expectation(design, estimator),
    enum_variance(design, enum_ht_total(y, rep(n / N, N)))
  )
})

test_that("a stratified form adds its blocks and stays unbiased", {
  y <- c(2, 7, 1, 8, 2, 8, 1)
  stratum <- c(1, 1, 1, 2, 2, 2, 2)
  design <- enum_independent(enum_srswor(3, 2), enum_srswor(4, 2))
  pik <- c(rep(2 / 3, 3), rep(1 / 2, 4))
  estimator <- function(hits) {
    s <- which(hits == 1)
    h <- stratum[s]
    form <- variance_form(
      list(variance_term(
        seq_along(s),
        list(
          variance_kernel_srswor(2, 2 / 3),
          variance_kernel_srswor(2, 1 / 2)
        ),
        list(which(h == 1), which(h == 2))
      )),
      length(s)
    )
    variance_form_quad(form, y[s] / pik[s])[1, 1]
  }
  expect_equal(
    form_expectation(design, estimator),
    enum_variance(design, enum_ht_total(y, pik))
  )
})

test_that("the Poisson form is unbiased over every sample", {
  y <- c(4, 1, 6, 2)
  pik <- c(0.25, 0.5, 0.75, 0.5)
  design <- enum_poisson(pik)
  estimator <- function(hits) {
    s <- which(hits == 1)
    if (length(s) == 0L) {
      return(0)
    }
    form <- variance_form(
      list(variance_term(
        seq_along(s),
        list(variance_kernel_poisson(pik[s])),
        list(seq_along(s))
      )),
      length(s)
    )
    variance_form_quad(form, y[s] / pik[s])[1, 1]
  }
  expect_equal(
    form_expectation(design, estimator),
    enum_variance(design, enum_ht_total(y, pik))
  )
})

test_that("the with-replacement form is unbiased over every ordered draw", {
  y <- c(5, 1, 3)
  p <- c(0.5, 0.25, 0.25)
  n <- 3
  design <- enum_ppswr(p, n)
  # One row per draw occurrence, u = y / (n p).
  estimator <- function(hits) {
    draws <- rep(seq_along(hits), hits)
    form <- variance_form(
      list(variance_term(
        seq_len(n),
        list(variance_kernel_wr(n)),
        list(seq_len(n))
      )),
      n
    )
    variance_form_quad(form, y[draws] / (n * p[draws]))[1, 1]
  }
  expect_equal(
    form_expectation(design, estimator),
    enum_variance(design, enum_ht_total(y, n * p))
  )
})

test_that("a form on clusters aggregates its rows to their units", {
  # Four clusters of unequal sizes, SRSWOR of two; the analysis rows are
  # the elements of the sampled clusters.
  cluster <- c(1, 1, 2, 3, 3, 3, 4)
  y <- c(2, 5, 1, 3, 3, 0, 7)
  design <- enum_srswor(4, 2)
  estimator <- function(hits) {
    rows <- which(cluster %in% which(hits == 1))
    unit <- match(cluster[rows], unique(cluster[rows]))
    form <- variance_form(
      list(variance_term(
        unit,
        list(variance_kernel_srswor(2, 1 / 2)),
        list(1:2)
      )),
      length(rows)
    )
    variance_form_quad(form, 2 * y[rows])[1, 1]
  }
  totals <- as.vector(tapply(y, cluster, sum))
  expect_equal(
    form_expectation(design, estimator),
    enum_variance(design, enum_ht_total(totals, rep(1 / 2, 4)))
  )
})

test_that("HT and SYG are unbiased over every CPS and Sampford sample", {
  y <- c(4, 9, 1, 7, 3, 6)
  designs <- list(
    cps = enum_cps(c(1, 2, 0.5, 3, 1.5, 1), 3),
    sampford = enum_sampford(c(0.3, 0.6, 0.45, 0.75, 0.5, 0.4))
  )
  checked <- character(0)
  for (name in names(designs)) {
    design <- designs[[name]]
    pik <- enum_mean_hits(design)
    joint <- enum_joint_hits(design)
    truth <- enum_variance(design, enum_ht_total(y, pik))
    for (kernel in c("ht", "syg")) {
      build <- if (kernel == "ht") variance_kernel_ht else variance_kernel_syg
      estimator <- function(hits) {
        s <- which(hits == 1)
        block <- build(pik[s], joint[s, s], "test")
        variance_block_quad(block, y[s] / pik[s])[1, 1]
      }
      expect_equal(
        form_expectation(design, estimator),
        truth,
        tolerance = 1e-10,
        info = paste(name, kernel)
      )
      checked <- c(checked, paste(name, kernel))
    }
  }
  expect_setequal(
    checked,
    c("cps ht", "cps syg", "sampford ht", "sampford syg")
  )
})

test_that("HT's form is indefinite under CPS and has no factor", {
  # The HT variance estimator can be negative, so its matrix cannot feed
  # replication unprojected.
  block <- variance_kernel_ht(cps_test_pik(), cps_test_joint(), "test")
  expect_lt(
    min(
      eigen(
        variance_block_dense(block),
        symmetric = TRUE,
        only.values = TRUE
      )$values
    ),
    -0.05
  )
  expect_error(variance_block_rank(block), class = "samplyr_error_internal")
  expect_error(
    variance_kernel_ht(
      cps_test_pik(),
      cps_test_joint(),
      "test",
      psd = "no_projection"
    ),
    class = "samplyr_error_variance_indefinite"
  )
})

test_that("SYG weights of the wrong sign are an error, or projected on request", {
  # Two samples, {1, 2} and {3, 4}, with probability 1/2 each: pi_12 = 1/2
  # exceeds pi_1 pi_2 = 1/4, and the SYG form on {1, 2} is negative.
  design <- enum_design(rbind(c(1, 1, 0, 0), c(0, 0, 1, 1)), c(0.5, 0.5))
  pik <- enum_mean_hits(design)[1:2]
  pikl <- enum_joint_hits(design)[1:2, 1:2]
  expect_error(
    variance_kernel_syg(pik, pikl, "stage 1, pool 1"),
    class = "samplyr_error_variance_indefinite"
  )
  expect_warning(
    block <- variance_kernel_syg(
      pik,
      pikl,
      "stage 1, pool 1",
      psd = "projection"
    ),
    class = "samplyr_warning_psd_projected"
  )
  expect_equal(block$negative_pairs, 1L)
  expect_equal(variance_block_rank(block), 0L)
})

## Composition of terms (rung 1)

two_term_form <- function() {
  # Rows 1 to 5 in clusters 1, 1, 2, 3, 3 with an SRSWOR term over the
  # clusters, and a diagonal term over rows 2 to 5.
  variance_form(
    list(
      variance_term(
        c(1, 1, 2, 3, 3),
        list(variance_kernel_srswor(3, 0.2)),
        list(1:3)
      ),
      variance_term(
        c(NA, 1, 2, 3, 4),
        list(
          variance_kernel_poisson(c(0.5, 0.25)),
          variance_kernel_deville(c(0.6, 0.3))
        ),
        list(1:2, 3:4)
      )
    ),
    5
  )
}

test_that("a form's dense matrix is the sum of its terms", {
  form <- two_term_form()
  g <- cbind(c(1, 1, 0, 0, 0), c(0, 0, 1, 0, 0), c(0, 0, 0, 1, 1))
  first <- g %*% variance_block_dense(variance_kernel_srswor(3, 0.2)) %*% t(g)
  second <- matrix(0, 5, 5)
  second[2:3, 2:3] <- diag(c(0.5, 0.75))
  second[4:5, 4:5] <- variance_block_dense(variance_kernel_deville(c(0.6, 0.3)))
  expect_equal(variance_form_dense(form), first + second)
  u <- cbind(c(1, 2, -1, 0.5, 3), c(2, 0, 1, 1, -2))
  expect_equal(variance_form_quad(form, u), t(u) %*% (first + second) %*% u)
})

test_that("perturbations from one draw per rank reproduce the whole form", {
  # E = I makes D a factor of the full form, so D D' must contain the entries
  # between terms and between blocks, not only those within a block.
  form <- two_term_form()
  r <- sum(variance_form_ranks(form))
  expect_equal(variance_form_ranks(form), c(2L, 2L, 1L))
  d <- variance_form_perturb(form, diag(r))
  expect_equal(tcrossprod(d), variance_form_dense(form), tolerance = 1e-12)
})

test_that("a unit with no row counts in its block and adds nothing", {
  # Three units in the block, the third without rows.
  term <- variance_term(
    c(1, 2),
    list(variance_kernel_srswor(3, 0)),
    list(1:3),
    n_units = 3
  )
  form <- variance_form(list(term), 2)
  u <- c(4, 1)
  z <- c(4, 1, 0)
  expect_equal(
    variance_form_quad(form, u)[1, 1],
    drop(t(z) %*% variance_block_dense(variance_kernel_srswor(3, 0)) %*% z)
  )
  # The unit without rows is between the others, so totals must be placed
  # by unit position and not in the order rowsum() returns them.
  deville <- variance_kernel_deville(c(0.2, 0.5, 0.7))
  term <- variance_term(c(3, 1, 3), list(deville), list(1:3))
  form <- variance_form(list(term), 3)
  u <- c(4, 1, 2)
  z <- c(1, 0, 6)
  expect_equal(
    variance_form_quad(form, u)[1, 1],
    drop(t(z) %*% variance_block_dense(deville) %*% z)
  )
})

## Diagonal plus low rank

lowrank_fixture <- function() {
  set.seed(9)
  m <- 6
  u <- cbind(stats::rnorm(m), rep(1, m), stats::rnorm(m))
  # A W that is indefinite alone, made PSD overall by the diagonal.
  w <- matrix(c(0.3, -0.1, 0, -0.1, -0.05, 0.02, 0, 0.02, 0.2), 3, 3)
  list(d = seq(1, 2, length.out = m), u = u, w = w)
}

test_that("a low-rank block reproduces D + U W U'", {
  f <- lowrank_fixture()
  expect_lt(min(eigen(f$w, symmetric = TRUE, only.values = TRUE)$values), 0)
  block <- variance_block_lowrank(f$d, f$u, f$w, "test")
  dense <- diag(f$d) + f$u %*% f$w %*% t(f$u)
  expect_identical(block$kind, "lowrank")
  expect_equal(variance_block_dense(block), dense)
  factor <- variance_block_factor(block, diag(variance_block_rank(block)))
  expect_equal(tcrossprod(factor), dense, tolerance = 1e-12)
  z <- cbind(c(1, -2, 0.5, 3, 1, 0), c(2, 0, 1, 1, -1, 4))
  expect_equal(variance_block_quad(block, z), t(z) %*% dense %*% z)
  scaled <- variance_block_scale(block, 0.25)
  expect_equal(
    tcrossprod(variance_block_factor(scaled, diag(6))),
    0.25 * dense,
    tolerance = 1e-12
  )
})

test_that("a low-rank block with dependent columns keeps its factor", {
  f <- lowrank_fixture()
  # The duplicate comes second, so the pivoted QR moves it to the end and
  # the factor must undo that order.
  u <- cbind(f$u[, 1], f$u)
  w <- rbind(0, cbind(0, f$w))
  w[1, 1] <- 0.1
  w[1, 2] <- w[2, 1] <- 0.05
  block <- variance_block_lowrank(f$d, u, w, "test")
  dense <- diag(f$d) + u %*% w %*% t(u)
  expect_equal(
    tcrossprod(variance_block_factor(block, diag(6))),
    dense,
    tolerance = 1e-12
  )
})

test_that("an indefinite low-rank block is an error, and projected densely", {
  f <- lowrank_fixture()
  w <- -diag(3) * 5
  expect_error(
    variance_block_lowrank(f$d, f$u, w, "stage 1, pool 1"),
    class = "samplyr_error_variance_indefinite"
  )
  expect_warning(
    block <- variance_block_lowrank(f$d, f$u, w, "pool", psd = "projection"),
    class = "samplyr_warning_psd_projected"
  )
  expect_identical(block$kind, "dense")
})

test_that("a diagonal that is not positive takes the dense route", {
  f <- lowrank_fixture()
  d <- f$d
  d[2] <- 0
  w <- diag(c(0.3, 0.1, 0.2))
  block <- variance_block_lowrank(d, f$u, w, "test")
  expect_identical(block$kind, "dense")
  expect_equal(
    variance_block_dense(block),
    diag(d) + f$u %*% w %*% t(f$u),
    tolerance = 1e-12
  )
  expect_error(
    variance_block_lowrank(d, f$u, w, "test", max_dense = 3),
    class = "samplyr_error_variance_block_too_large"
  )
})
