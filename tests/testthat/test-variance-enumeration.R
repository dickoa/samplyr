## The enumeration harness against moments known in closed form

## The variance plan judges every new form by enumeration (rung 2). These
## tests check the harness itself on designs whose moments are known in
## closed form (rung 1), before any form relies on it.

test_that("SRSWOR enumeration has the textbook moments", {
  design <- enum_srswor(6, 3)
  expect_equal(sum(design$prob), 1)
  expect_equal(nrow(design$hits), choose(6, 3))
  expect_equal(enum_mean_hits(design), rep(0.5, 6))
  joint <- enum_joint_hits(design)
  expect_equal(joint[upper.tri(joint)], rep(3 * 2 / (6 * 5), 15))
})

test_that("Poisson enumeration has independent selections", {
  pik <- c(0.1, 0.5, 0.75, 0.25)
  design <- enum_poisson(pik)
  expect_equal(sum(design$prob), 1)
  expect_equal(enum_mean_hits(design), pik)
  joint <- enum_joint_hits(design)
  expected <- outer(pik, pik)
  diag(expected) <- pik
  expect_equal(unname(joint), expected)
})

test_that("Sampford enumeration reproduces its inclusion probabilities", {
  # Sampford's design is built so that its first-order probabilities are
  # exactly pik, which the enumeration does not impose.
  pik <- c(0.2, 0.3, 0.5, 0.6, 0.9, 0.5)
  design <- enum_sampford(pik)
  expect_equal(enum_mean_hits(design), pik, tolerance = 1e-12)
  expect_true(all(rowSums(design$hits) == 3))
})

test_that("CPS enumeration is SRSWOR when the weights are equal", {
  design <- enum_cps(rep(2, 5), 2)
  srs <- enum_srswor(5, 2)
  expect_equal(design$prob, srs$prob)
  expect_equal(enum_joint_hits(design), enum_joint_hits(srs))
})

test_that("systematic enumeration follows the starts", {
  # Equal probabilities with N = k n: k samples of equal probability.
  design <- enum_systematic(rep(1 / 3, 9))
  expect_equal(design$prob, rep(1 / 3, 3))
  expect_equal(unname(design$hits[1, ]), rep(c(1, 0, 0), 3))
  pik <- c(0.25, 0.5, 0.75, 0.5)
  design <- enum_systematic(pik)
  expect_equal(enum_mean_hits(design), pik)
  expect_true(all(rowSums(design$hits) == 2))
  # Units 1 and 2 cover (0, 0.75], within one interval of length one, so
  # they are never selected together.
  expect_equal(enum_joint_hits(design)[1, 2], 0)
  # Expected hits above one give repeated hits.
  design <- enum_systematic(c(1.5, 0.5, 1))
  expect_equal(enum_mean_hits(design), c(1.5, 0.5, 1))
  expect_true(any(design$hits[, 1] == 2))
})

test_that("with-replacement enumeration has multinomial moments", {
  p <- c(0.5, 0.25, 0.25)
  n <- 3
  design <- enum_ppswr(p, n)
  expect_equal(sum(design$prob), 1)
  expect_equal(enum_mean_hits(design), n * p)
  expected <- n * (n - 1) * outer(p, p)
  diag(expected) <- n * p * (1 - p) + (n * p)^2
  expect_equal(unname(enum_joint_hits(design)), expected)
})

test_that("the HT total is unbiased and SRSWOR has its textbook variance", {
  y <- c(3, 1, 4, 1, 5, 9)
  N <- 6
  n <- 2
  design <- enum_srswor(N, n)
  total <- enum_ht_total(y, rep(n / N, N))
  expect_equal(enum_expect(design, total), sum(y))
  expect_equal(
    enum_variance(design, total),
    N^2 * (1 - n / N) * stats::var(y) / n
  )
})

test_that("independent designs add their variances", {
  y1 <- c(2, 7, 1)
  y2 <- c(8, 2, 8, 1)
  a <- enum_srswor(3, 2)
  b <- enum_poisson(c(0.5, 0.25, 0.5, 0.75))
  both <- enum_independent(a, b)
  expect_equal(sum(both$prob), 1)
  mu <- c(enum_mean_hits(a), enum_mean_hits(b))
  total <- enum_ht_total(c(y1, y2), mu)
  expect_equal(
    enum_variance(both, total),
    enum_variance(a, enum_ht_total(y1, enum_mean_hits(a))) +
      enum_variance(b, enum_ht_total(y2, enum_mean_hits(b)))
  )
})

test_that("two-phase enumeration has its probabilities and an unbiased total", {
  y <- c(3, 1, 4, 1, 5, 9)
  first <- enum_srswor(6, 4)
  pi1 <- enum_mean_hits(first)
  records <- enum_two_phase(first, function(s1) enum_srswor(length(s1), 2))
  prob <- vapply(records, `[[`, 0, "prob")
  expect_equal(sum(prob), 1)
  expect_length(records, choose(6, 4) * choose(4, 2))
  expect_true(all(vapply(records, function(r) all(r$q == 0.5), TRUE)))
  moments <- enum_two_phase_moments(records, y, pi1, function(rec) 0)
  expect_equal(moments$mean_total, sum(y))
  # Two-phase SRS is SRS of 2 from 6, so its variance has the closed form.
  expect_equal(moments$truth, 6^2 * (1 - 2 / 6) * stats::var(y) / 2)
})

test_that("a Poisson second phase includes the empty phase-2 sample", {
  first <- enum_srswor(4, 3)
  records <- enum_two_phase(first, function(s1) {
    enum_poisson(rep(0.5, length(s1)))
  })
  expect_true(any(vapply(records, function(r) length(r$s2) == 0L, TRUE)))
  expect_equal(sum(vapply(records, `[[`, 0, "prob")), 1)
})
