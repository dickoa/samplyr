## Two-phase variance forms against enumeration of every sample (WS3)

## For each case, every phase-1 sample and every phase-2 sample of it are
## enumerated (rung 2). The estimator on each is the real assembly,
## variance_twophase_form(), on a phase-1 form built from the phase-1
## sample's own kernels.

## Phase-1 forms over the phase-1 rows, one row per unit of s1.
phase1_srs <- function(N) {
  function(s1, joint1) {
    n <- length(s1)
    variance_form(list(variance_term(seq_len(n),
      list(variance_kernel_srswor(n, n / N)), list(seq_len(n)))), n)
  }
}
phase1_syg <- function(pi1) {
  function(s1, joint1) {
    n <- length(s1)
    variance_form(list(variance_term(seq_len(n),
      list(variance_kernel_syg(pi1[s1], joint1[s1, s1], "phase 1")),
      list(seq_len(n)))), n)
  }
}

## The estimator on one record. `pool_of` gives each population unit's
## phase-2 stratum, and `kind` the phase-2 method.
twophase_estimate <- function(y, pi1, joint1, phase1_form, pool_of, kind,
                              psd = "refuse") {
  function(rec) {
    if (length(rec$s2) == 0L) {
      return(0)
    }
    form1 <- phase1_form(rec$s1, joint1)
    link <- match(rec$s2, rec$s1)
    pools <- pool_of[rec$s2]
    q_joint <- if (identical(kind, "joint")) {
      lapply(unique(pools), function(h) {
        rec$q_joint[pools == h, pools == h, drop = FALSE]
      })
    }
    form <- variance_twophase_form(form1, link, seq_along(rec$s2), pools,
      rec$q, kind, q_joint = q_joint, psd = psd)
    u <- y[rec$s2] / (pi1[rec$s2] * rec$q)
    variance_form_quad(form, u)[1, 1]
  }
}

## `psd = "none"` evaluates the exact form unchecked, for the cases where
## it is unbiased but indefinite on some samples.
check_twophase <- function(first, second, y, phase1_form, pool_of, kind,
                           psd = "refuse") {
  pi1 <- enum_mean_hits(first)
  joint1 <- enum_joint_hits(first)
  records <- enum_two_phase(first, second)
  enum_two_phase_moments(records, y, pi1,
    twophase_estimate(y, pi1, joint1, phase1_form, pool_of, kind, psd))
}

## The share of two-phase samples whose exact form is indefinite.
share_indefinite <- function(first, second, phase1_form, pool_of, kind) {
  pi1 <- enum_mean_hits(first)
  joint1 <- enum_joint_hits(first)
  records <- enum_two_phase(first, second)
  refused <- vapply(records, function(rec) {
    if (length(rec$s2) < 2L) return(FALSE)
    estimate <- twophase_estimate(seq_along(pi1), pi1, joint1, phase1_form,
      pool_of, kind)
    inherits(tryCatch(estimate(rec), error = function(e) e),
      "samplyr_error_variance_indefinite")
  }, logical(1))
  mean(refused)
}

y7 <- c(3, 1, 4, 1, 5, 9, 2)

test_that("SRSWOR then SRSWOR is unbiased and is the textbook estimator", {
  moments <- check_twophase(enum_srswor(6, 4),
    function(s1) enum_srswor(length(s1), 2), y7[1:6], phase1_srs(6),
    rep(1, 6), "srswor")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  # One sample by hand: N^2 [(1 - n1/N) s^2 / n1 + (1 - m/n1) s^2 / m]
  # with s^2 from the phase-2 sample.
  form1 <- phase1_srs(6)(1:4, NULL)
  form <- variance_twophase_form(form1, c(2, 4), 1:2, c(1, 1), c(0.5, 0.5),
    "srswor")
  s2 <- y7[c(2, 4)]
  u <- s2 / ((4 / 6) * 0.5)
  want <- 6^2 * ((1 - 4 / 6) * stats::var(s2) / 4 +
    (1 - 2 / 4) * stats::var(s2) / 2)
  expect_equal(variance_form_quad(form, u)[1, 1], want)
})

test_that("a stratified second phase with unequal fractions and census pools", {
  # Units 1 to 4 in stratum a, 5 to 7 in b. Phase 2 takes n_h - 1 of a
  # stratum of three or more units, and a smaller stratum whole, a census.
  pool_of <- c(1, 1, 1, 1, 2, 2, 2)
  second <- function(s1) {
    pools <- pool_of[s1]
    parts <- lapply(unique(pools), function(h) {
      n_h <- sum(pools == h)
      enum_srswor(n_h, if (n_h >= 3L) n_h - 1L else n_h)
    })
    # Units of each stratum are contiguous in s1, which is sorted.
    do.call(enum_independent, parts)
  }
  moments <- check_twophase(enum_srswor(7, 5), second, y7, phase1_srs(7),
    pool_of, "srswor")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("a Poisson second phase is unbiased, the empty sample included", {
  q <- c(0.5, 0.75, 0.5, 0.25, 0.75, 0.5)
  second <- function(s1) enum_poisson(q[s1])
  moments <- check_twophase(enum_srswor(6, 4), second, y7[1:6],
    phase1_srs(6), rep(1, 6), "poisson")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("a CPS or Sampford first phase is unbiased with either second phase", {
  # Exact, but indefinite on some samples, which the default refuses.
  y <- y7[1:6]
  firsts <- list(
    cps = enum_cps(c(1, 2, 0.5, 3, 1.5, 1), 3),
    sampford = enum_sampford(c(0.3, 0.6, 0.45, 0.75, 0.5, 0.4))
  )
  checked <- character(0)
  for (name in names(firsts)) {
    first <- firsts[[name]]
    pi1 <- enum_mean_hits(first)
    srs_second <- function(s1) enum_srswor(length(s1), 2)
    srs <- check_twophase(first, srs_second, y, phase1_syg(pi1), rep(1, 6),
      "srswor", psd = "none")
    expect_equal(srs$expectation, srs$truth, tolerance = 1e-10, info = name)
    expect_gt(share_indefinite(first, srs_second, phase1_syg(pi1),
      rep(1, 6), "srswor"), 0)
    poisson_second <- function(s1) enum_poisson(rep(0.6, length(s1)))
    poisson <- check_twophase(first, poisson_second, y, phase1_syg(pi1),
      rep(1, 6), "poisson", psd = "none")
    expect_equal(poisson$expectation, poisson$truth, tolerance = 1e-10,
      info = name)
    # Indefinite on a few CPS samples here, on no Sampford sample of this
    # frame.
    if (name == "cps") {
      expect_gt(share_indefinite(first, poisson_second, phase1_syg(pi1),
        rep(1, 6), "poisson"), 0)
    }
    checked <- c(checked, name)
  }
  expect_setequal(checked, c("cps", "sampford"))
})

test_that("a PPS second phase by CPS is unbiased through its joint matrix", {
  w <- c(1, 2, 0.5, 3, 1.5, 1)
  second <- function(s1) enum_cps(w[s1], 2)
  moments <- check_twophase(enum_srswor(6, 4), second, y7[1:6],
    phase1_srs(6), rep(1, 6), "joint", psd = "none")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  expect_gt(share_indefinite(enum_srswor(6, 4), second, phase1_srs(6),
    rep(1, 6), "joint"), 0)
})

test_that("a two-stage first phase with a second phase across its clusters", {
  # Three clusters of three elements, SRS of two clusters, SRS of two
  # elements in each, then an SRS of two of the four elements, which spans
  # the clusters, so several phase-2 units share a phase-1 cluster.
  cluster <- rep(1:3, each = 3)
  y <- c(4, 9, 1, 7, 3, 6, 2, 8, 5)
  first <- enum_two_stage(enum_srswor(3, 2), rep(list(enum_srswor(3, 2)), 3))
  pi1 <- enum_mean_hits(first)
  phase1 <- function(s1, joint1) {
    cl <- cluster[s1]
    units <- unique(cl)
    stage1 <- variance_term(match(cl, units),
      list(variance_kernel_srswor(2, 2 / 3)), list(1:2))
    stage2 <- variance_term(seq_along(s1),
      lapply(units, function(i) {
        variance_block_scale(variance_kernel_srswor(2, 2 / 3), 2 / 3)
      }),
      lapply(units, function(i) which(cl == i)))
    variance_form(list(stage1, stage2), length(s1))
  }
  second <- function(s1) enum_srswor(length(s1), 2)
  moments <- check_twophase(first, second, y, phase1, rep(1, 9), "srswor",
    psd = "none")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  # Two phase-2 units of one cluster make the exact form indefinite.
  expect_gt(share_indefinite(first, second, phase1, rep(1, 9), "srswor"), 0)
})

test_that("a two-stage first phase with a Poisson second phase is PSD", {
  # Nonresponse after a household sample. Every phase-1 diagonal is at most
  # one, so the form is structured and PSD on every sample.
  cluster <- rep(1:3, each = 3)
  y <- c(4, 9, 1, 7, 3, 6, 2, 8, 5)
  first <- enum_two_stage(enum_srswor(3, 2), rep(list(enum_srswor(3, 2)), 3))
  phase1 <- function(s1, joint1) {
    cl <- cluster[s1]
    units <- unique(cl)
    variance_form(list(
      variance_term(match(cl, units), list(variance_kernel_srswor(2, 2 / 3)),
        list(1:2)),
      variance_term(seq_along(s1), lapply(units, function(i) {
        variance_block_scale(variance_kernel_srswor(2, 2 / 3), 2 / 3)
      }), lapply(units, function(i) which(cl == i)))
    ), length(s1))
  }
  q <- c(0.5, 0.75, 0.6, 0.5, 0.8, 0.7, 0.6, 0.5, 0.9)
  second <- function(s1) enum_poisson(q[s1])
  moments <- check_twophase(first, second, y, phase1, rep(1, 9), "poisson")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  expect_identical(share_indefinite(first, second, phase1, rep(1, 9),
    "poisson"), 0)
})

test_that("a random second-phase singleton is refused, a certain one is not", {
  form1 <- phase1_srs(6)(1:4, NULL)
  expect_error(
    variance_twophase_form(form1, c(1, 3), 1:2, c(1, 2), c(0.5, 0.5),
      "srswor"),
    class = "samplyr_error_variance_singleton"
  )
  # A pool of one taken whole is a census, which adds no second-phase
  # variance of its own.
  # Phase-1 units 1 to 3 form pool 1, of which phase 2 takes 2, and unit 4
  # alone forms pool 2.
  expect_no_error(variance_twophase_form(form1, c(1, 2, 4), 1:3, c(1, 1, 2),
    c(2 / 3, 2 / 3, 1), "srswor"))
})

## From executed two-phase samples

test_that("an executed two-phase sample gets survey's two-phase estimator", {
  # Rung 4: survey::twophase() computes the same unbiased estimator, so the
  # form evaluated unchecked must equal it.
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:60, h = rep(c("a", "b", "c"), each = 20),
                      g = rep(c("x", "y"), 30), size = rep(1:4, 15),
                      y = (1:60) %% 7 + 1)
  phase1 <- sampling_design() |> stratify_by(h) |> draw(n = 8) |>
    execute(frame, seed = 1)
  samples <- list(
    stratified = sampling_design() |> stratify_by(g) |> draw(n = 5) |>
      execute(phase1, seed = 2)
  )
  for (name in names(samples)) {
    s <- samples[[name]]
    built <- build_twophase_variance_form(s, psd = "none")
    for (v in c("y", "size")) {
      u <- built$weight * built$rows[[v]]
      linearized <- as.numeric(stats::vcov(survey::svytotal(
        stats::as.formula(paste0("~", v)), as_svydesign(s))))
      expect_equal(variance_form_quad(built$form, u)[1, 1], linearized,
        info = paste(name, v))
    }
  }
  # The stratified one is indefinite on this sample, and refused.
  expect_error(build_twophase_variance_form(samples$stratified),
    class = "samplyr_error_variance_indefinite")
})

test_that("an executed Poisson second phase gets the formula by hand", {
  # The linearized export refuses a Poisson phase 2, so the check is the
  # formula (rung 1): the stratified phase-1 SRS form on the phase-2 units,
  # sum_h a_h [sum u_k^2 - (sum u_k)^2 / n_h], plus sum (1 - q_k) f_h u_k^2.
  frame <- data.frame(id = 1:60, h = rep(c("a", "b", "c"), each = 20),
                      size = rep(1:4, 15), y = (1:60) %% 7 + 1)
  phase1 <- sampling_design() |> stratify_by(h) |> draw(n = 8) |>
    execute(frame, seed = 1)
  s <- sampling_design() |> draw(n = 10, method = "pps_poisson", mos = size) |>
    execute(phase1, seed = 3)
  built <- build_twophase_variance_form(s)
  u <- built$weight * built$rows$y
  q <- 1 / s$.weight_1
  f <- 8 / 20
  a <- (1 - f) * 8 / 7
  first <- sum(vapply(c("a", "b", "c"), function(h) {
    uh <- u[s$h == h]
    a * (sum(uh^2) - sum(uh)^2 / 8)
  }, 0))
  want <- first + sum((1 - q) * f * u^2)
  expect_equal(variance_form_quad(built$form, u)[1, 1], want)
})

test_that("second-phase clusters of first-phase elements are refused", {
  # A phase-2 cluster holding several phase-1 units makes the estimator
  # depend on more than the phase-2 totals.
  form1 <- phase1_srs(7)(1:5, NULL)
  expect_error(
    variance_twophase_form(form1, c(1, 2, 4, 5), c(1, 1, 2, 2), c(1, 1),
      c(2 / 3, 2 / 3), "srswor"),
    class = "samplyr_error_genrep_unsupported"
  )
})
