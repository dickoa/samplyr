## Two-phase variance forms against enumeration of every sample (WS3)

## For each case, every phase-1 sample and every phase-2 sample of it are
## enumerated (rung 2). The estimator on each is the real assembly,
## variance_twophase_form(), on a phase-1 form built from the phase-1
## sample's own kernels.

## Phase-1 forms over the phase-1 rows, one row per unit of s1.
phase1_srs <- function(N) {
  function(s1, joint1) {
    n <- length(s1)
    variance_form(
      list(variance_term(
        seq_len(n),
        list(variance_kernel_srswor(n, n / N)),
        list(seq_len(n))
      )),
      n
    )
  }
}
phase1_syg <- function(pi1) {
  function(s1, joint1) {
    n <- length(s1)
    variance_form(
      list(variance_term(
        seq_len(n),
        list(variance_kernel_syg(pi1[s1], joint1[s1, s1], "phase 1")),
        list(seq_len(n))
      )),
      n
    )
  }
}

## The estimator on one record. `pool_of` gives each population unit's
## phase-2 stratum, and `kind` the phase-2 method.
twophase_estimate <- function(
  y,
  pi1,
  joint1,
  phase1_form,
  pool_of,
  kind,
  psd = "refuse",
  pairs = FALSE
) {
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
    # With `pairs`, phase 2 samples the phase-1 rows themselves.
    form <- variance_twophase_form(
      form1,
      link,
      seq_along(rec$s2),
      pools,
      rec$q,
      kind,
      q_joint = q_joint,
      psd = psd,
      unit1 = if (pairs) seq_along(rec$s1)
    )
    u <- y[rec$s2] / (pi1[rec$s2] * rec$q)
    variance_form_quad(form, u)[1, 1]
  }
}

## `psd = "none"` evaluates the exact form unchecked, for the cases where
## it is unbiased but indefinite on some samples.
check_twophase <- function(
  first,
  second,
  y,
  phase1_form,
  pool_of,
  kind,
  psd = "refuse",
  pairs = FALSE
) {
  pi1 <- enum_mean_hits(first)
  joint1 <- enum_joint_hits(first)
  records <- enum_two_phase(first, second)
  enum_two_phase_moments(
    records,
    y,
    pi1,
    twophase_estimate(y, pi1, joint1, phase1_form, pool_of, kind, psd, pairs)
  )
}

## The share of two-phase samples whose exact form is indefinite.
share_indefinite <- function(first, second, phase1_form, pool_of, kind) {
  pi1 <- enum_mean_hits(first)
  joint1 <- enum_joint_hits(first)
  records <- enum_two_phase(first, second)
  refused <- vapply(
    records,
    function(rec) {
      if (length(rec$s2) < 2L) {
        return(FALSE)
      }
      estimate <- twophase_estimate(
        seq_along(pi1),
        pi1,
        joint1,
        phase1_form,
        pool_of,
        kind
      )
      inherits(
        tryCatch(estimate(rec), error = function(e) e),
        "samplyr_error_variance_indefinite"
      )
    },
    logical(1)
  )
  mean(refused)
}

y7 <- c(3, 1, 4, 1, 5, 9, 2)

test_that("SRSWOR then SRSWOR is unbiased and is the textbook estimator", {
  moments <- check_twophase(
    enum_srswor(6, 4),
    function(s1) enum_srswor(length(s1), 2),
    y7[1:6],
    phase1_srs(6),
    rep(1, 6),
    "srswor"
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  # One sample by hand: N^2 [(1 - n1/N) s^2 / n1 + (1 - m/n1) s^2 / m]
  # with s^2 from the phase-2 sample.
  form1 <- phase1_srs(6)(1:4, NULL)
  form <- variance_twophase_form(
    form1,
    c(2, 4),
    1:2,
    c(1, 1),
    c(0.5, 0.5),
    "srswor"
  )
  s2 <- y7[c(2, 4)]
  u <- s2 / ((4 / 6) * 0.5)
  want <- 6^2 *
    ((1 - 4 / 6) * stats::var(s2) / 4 + (1 - 2 / 4) * stats::var(s2) / 2)
  expect_equal(variance_form_quad(form, u)[1, 1], want)
})

test_that("a stratified second phase with unequal fractions and census pools", {
  skip_if_slow()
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
  moments <- check_twophase(
    enum_srswor(7, 5),
    second,
    y7,
    phase1_srs(7),
    pool_of,
    "srswor"
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("a Poisson second phase is unbiased, the empty sample included", {
  q <- c(0.5, 0.75, 0.5, 0.25, 0.75, 0.5)
  second <- function(s1) enum_poisson(q[s1])
  moments <- check_twophase(
    enum_srswor(6, 4),
    second,
    y7[1:6],
    phase1_srs(6),
    rep(1, 6),
    "poisson"
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("a CPS or Sampford first phase is unbiased with either second phase", {
  skip_if_slow()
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
    srs <- check_twophase(
      first,
      srs_second,
      y,
      phase1_syg(pi1),
      rep(1, 6),
      "srswor",
      psd = "none"
    )
    expect_equal(srs$expectation, srs$truth, tolerance = 1e-10, info = name)
    expect_gt(
      share_indefinite(first, srs_second, phase1_syg(pi1), rep(1, 6), "srswor"),
      0
    )
    poisson_second <- function(s1) enum_poisson(rep(0.6, length(s1)))
    poisson <- check_twophase(
      first,
      poisson_second,
      y,
      phase1_syg(pi1),
      rep(1, 6),
      "poisson",
      psd = "none"
    )
    expect_equal(
      poisson$expectation,
      poisson$truth,
      tolerance = 1e-10,
      info = name
    )
    # Indefinite on a few CPS samples here, on no Sampford sample of this
    # frame.
    if (name == "cps") {
      expect_gt(
        share_indefinite(
          first,
          poisson_second,
          phase1_syg(pi1),
          rep(1, 6),
          "poisson"
        ),
        0
      )
    }
    checked <- c(checked, name)
  }
  expect_setequal(checked, c("cps", "sampford"))
})

test_that("a PPS second phase by CPS is unbiased through its joint matrix", {
  skip_if_slow()
  w <- c(1, 2, 0.5, 3, 1.5, 1)
  second <- function(s1) enum_cps(w[s1], 2)
  moments <- check_twophase(
    enum_srswor(6, 4),
    second,
    y7[1:6],
    phase1_srs(6),
    rep(1, 6),
    "joint",
    psd = "none"
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  expect_gt(
    share_indefinite(
      enum_srswor(6, 4),
      second,
      phase1_srs(6),
      rep(1, 6),
      "joint"
    ),
    0
  )
})

test_that("a two-stage first phase with a second phase across its clusters", {
  skip_if_slow()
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
    stage1 <- variance_term(
      match(cl, units),
      list(variance_kernel_srswor(2, 2 / 3)),
      list(1:2)
    )
    stage2 <- variance_term(
      seq_along(s1),
      lapply(units, function(i) {
        variance_block_scale(variance_kernel_srswor(2, 2 / 3), 2 / 3)
      }),
      lapply(units, function(i) which(cl == i))
    )
    variance_form(list(stage1, stage2), length(s1))
  }
  second <- function(s1) enum_srswor(length(s1), 2)
  moments <- check_twophase(
    first,
    second,
    y,
    phase1,
    rep(1, 9),
    "srswor",
    psd = "none"
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  # Two phase-2 units of one cluster make the exact form indefinite.
  expect_gt(share_indefinite(first, second, phase1, rep(1, 9), "srswor"), 0)
})

test_that("a two-stage first phase with a Poisson second phase is PSD", {
  skip_if_slow()
  # Nonresponse after a household sample. Every phase-1 diagonal is at most
  # one, so the form is structured and PSD on every sample.
  cluster <- rep(1:3, each = 3)
  y <- c(4, 9, 1, 7, 3, 6, 2, 8, 5)
  first <- enum_two_stage(enum_srswor(3, 2), rep(list(enum_srswor(3, 2)), 3))
  phase1 <- function(s1, joint1) {
    cl <- cluster[s1]
    units <- unique(cl)
    variance_form(
      list(
        variance_term(
          match(cl, units),
          list(variance_kernel_srswor(2, 2 / 3)),
          list(1:2)
        ),
        variance_term(
          seq_along(s1),
          lapply(units, function(i) {
            variance_block_scale(variance_kernel_srswor(2, 2 / 3), 2 / 3)
          }),
          lapply(units, function(i) which(cl == i))
        )
      ),
      length(s1)
    )
  }
  q <- c(0.5, 0.75, 0.6, 0.5, 0.8, 0.7, 0.6, 0.5, 0.9)
  second <- function(s1) enum_poisson(q[s1])
  moments <- check_twophase(first, second, y, phase1, rep(1, 9), "poisson")
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  expect_identical(
    share_indefinite(first, second, phase1, rep(1, 9), "poisson"),
    0
  )
})

test_that("a random second-phase singleton is refused, a certain one is not", {
  form1 <- phase1_srs(6)(1:4, NULL)
  expect_error(
    variance_twophase_form(form1, c(1, 3), 1:2, c(1, 2), c(0.5, 0.5), "srswor"),
    class = "samplyr_error_variance_singleton"
  )
  # A pool of one taken whole is a census, which adds no second-phase
  # variance of its own.
  # Phase-1 units 1 to 3 form pool 1, of which phase 2 takes 2, and unit 4
  # alone forms pool 2.
  expect_no_error(variance_twophase_form(
    form1,
    c(1, 2, 4),
    1:3,
    c(1, 1, 2),
    c(2 / 3, 2 / 3, 1),
    "srswor"
  ))
})

## From executed two-phase samples

test_that("an executed two-phase sample gets survey's two-phase estimator", {
  # Rung 4: survey::twophase() computes the same unbiased estimator, so the
  # form evaluated unchecked must equal it.
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:60,
    h = rep(c("a", "b", "c"), each = 20),
    g = rep(c("x", "y"), 30),
    size = rep(1:4, 15),
    y = (1:60) %% 7 + 1
  )
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 8) |>
    execute(frame, seed = 1)
  samples <- list(
    stratified = sampling_design() |>
      stratify_by(g) |>
      draw(n = 5) |>
      execute(phase1, seed = 2)
  )
  for (name in names(samples)) {
    s <- samples[[name]]
    built <- build_twophase_variance_form(s, psd = "none", twophase = "ht")
    for (v in c("y", "size")) {
      u <- built$weight * built$rows[[v]]
      linearized <- as.numeric(stats::vcov(survey::svytotal(
        stats::as.formula(paste0("~", v)),
        as_svydesign(s)
      )))
      expect_equal(
        variance_form_quad(built$form, u)[1, 1],
        linearized,
        info = paste(name, v)
      )
    }
  }
  # The stratified one is indefinite on this sample, and refused.
  expect_error(
    build_twophase_variance_form(samples$stratified, twophase = "ht"),
    class = "samplyr_error_variance_indefinite"
  )
  # The pair form is positive semidefinite on the same sample.
  expect_no_error(build_twophase_variance_form(samples$stratified))
})

test_that("an executed Poisson second phase gets the formula by hand", {
  # The linearized export refuses a Poisson phase 2, so the check is the
  # formula (rung 1): the stratified phase-1 SRS form on the phase-2 units,
  # sum_h a_h [sum u_k^2 - (sum u_k)^2 / n_h], plus sum (1 - q_k) f_h u_k^2.
  frame <- data.frame(
    id = 1:60,
    h = rep(c("a", "b", "c"), each = 20),
    size = rep(1:4, 15),
    y = (1:60) %% 7 + 1
  )
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 8) |>
    execute(frame, seed = 1)
  s <- sampling_design() |>
    draw(n = 10, method = "pps_poisson", mos = size) |>
    execute(phase1, seed = 3)
  built <- build_twophase_variance_form(s)
  u <- built$weight * built$rows$y
  q <- 1 / s$.weight_1
  f <- 8 / 20
  a <- (1 - f) * 8 / 7
  first <- sum(vapply(
    c("a", "b", "c"),
    function(h) {
      uh <- u[s$h == h]
      a * (sum(uh^2) - sum(uh)^2 / 8)
    },
    0
  ))
  want <- first + sum((1 - q) * f * u^2)
  expect_equal(variance_form_quad(built$form, u)[1, 1], want)
})

test_that("second-phase clusters of first-phase elements are refused", {
  # A phase-2 cluster holding several phase-1 units makes the estimator
  # depend on more than the phase-2 totals.
  form1 <- phase1_srs(7)(1:5, NULL)
  expect_error(
    variance_twophase_form(
      form1,
      c(1, 2, 4, 5),
      c(1, 1, 2, 2),
      c(1, 1),
      c(2 / 3, 2 / 3),
      "srswor"
    ),
    class = "samplyr_error_genrep_unsupported"
  )
})

test_that("second-phase clusters of a census first phase export and report alike", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- expand.grid(psu = 1:6, h = c("a", "b"), id = 1:4)
  frame$y <- seq_len(nrow(frame))^2
  design2 <- sampling_design() |> cluster_by(psu) |> draw(n = 3)
  calls <- sprintf(
    'as_svrepdesign(x, type = "%s")',
    c("gen_boot", "fay_gen_rep")
  )
  status <- function(report) report$status[match(calls, report$call)]
  for (design1 in list(
    sampling_design() |> draw(n = nrow(frame)),
    sampling_design() |> stratify_by(h) |> draw(frac = 1)
  )) {
    phase1 <- execute(design1, frame, seed = 13)
    s <- execute(design2, phase1, seed = 11)
    # Oracle: phase 1 adds nothing, so phase 2 is an SRSWOR of 3 of the 6
    # cluster totals.
    t <- tapply(s$y, s$psu, sum)
    target <- 6^2 * (1 - 3 / 6) * stats::var(t) / 3
    fay <- as_svrepdesign(s, type = "fay_gen_rep")
    expect_equal(
      unname(stats::vcov(survey::svytotal(~y, fay))[1, 1]),
      unname(target)
    )
    expect_s3_class(
      as_svrepdesign(s, type = "gen_boot"),
      "svyrep.design"
    )
    expect_identical(
      status(variance_estimators(s)),
      rep("supported", 2L)
    )
    expect_identical(
      status(variance_estimators(design2, phase1)),
      rep("supported", 2L)
    )
  }
  # A sampled first phase has a term the clusters cut across.
  phase1 <- execute(sampling_design() |> draw(n = 40), frame, seed = 13)
  s <- execute(design2, phase1, seed = 11)
  expect_error(
    as_svrepdesign(s, type = "fay_gen_rep"),
    class = "samplyr_error_genrep_unsupported"
  )
  for (report in list(
    variance_estimators(s),
    variance_estimators(design2, phase1)
  )) {
    expect_identical(status(report), rep("refused", 2L))
    expect_identical(
      report$class[match(calls, report$call)],
      rep("samplyr_error_genrep_unsupported", 2L)
    )
  }
})

## The pair form (Hidiroglou, Rao and Haziza 2009)

## Their estimator written pair by pair: the Sen-Yates-Grundy pairs of
## phase 1 over the pairs of the phase-2 sample, each divided by its
## phase-2 joint probability (eq. 12), plus Sen-Yates-Grundy for phase 2
## given phase 1 (eq. 11).
pairs_by_hand <- function(y, pi1, joint1, q, q_joint) {
  z <- y / pi1
  v <- 0
  for (k in seq_len(length(y) - 1L)) {
    for (l in (k + 1L):length(y)) {
      v <- v +
        (pi1[k] * pi1[l] - joint1[k, l]) /
          (joint1[k, l] * q_joint[k, l]) *
          (z[k] - z[l])^2 +
        (q[k] * q[l] - q_joint[k, l]) /
          q_joint[k, l] *
          (z[k] / q[k] - z[l] / q[l])^2
    }
  }
  v
}

test_that("the pair form is unbiased where the exact form is indefinite", {
  skip_if_slow()
  # Stratified SRSWOR at phase 1, phase 2 across its strata.
  strata1 <- rep(1:2, each = 4)
  g <- c(1, 2, 1, 2, 2, 1, 1, 2)
  y8 <- c(4, 9, 1, 7, 3, 6, 2, 8)
  first <- enum_independent(enum_srswor(4, 3), enum_srswor(4, 3))
  stratified <- function(s1, joint1) {
    by <- unname(split(seq_along(s1), strata1[s1]))
    variance_form(
      list(variance_term(
        seq_along(s1),
        lapply(by, function(i) variance_kernel_srswor(length(i), 3 / 4)),
        by
      )),
      length(s1)
    )
  }
  second <- function(s1) {
    groups <- g[s1]
    parts <- lapply(sort(unique(groups)), function(h) {
      n_h <- sum(groups == h)
      enum_srswor(n_h, if (n_h >= 3L) n_h - 1L else n_h)
    })
    d <- do.call(enum_independent, parts)
    d$hits <- d$hits[, order(order(groups)), drop = FALSE]
    d
  }
  expect_gt(share_indefinite(first, second, stratified, g, "srswor"), 0.5)
  moments <- check_twophase(
    first,
    second,
    y8,
    stratified,
    g,
    "srswor",
    pairs = TRUE
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  # A CPS first phase, with SRSWOR and with CPS at phase 2.
  cps <- enum_cps(c(1, 2, 0.5, 3, 1.5, 1), 3)
  pi1 <- enum_mean_hits(cps)
  y6 <- y7[1:6]
  moments <- check_twophase(
    cps,
    function(s1) enum_srswor(length(s1), 2),
    y6,
    phase1_syg(pi1),
    rep(1, 6),
    "srswor",
    pairs = TRUE
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
  w <- c(1, 2, 0.5, 3, 1.5, 1)
  moments <- check_twophase(
    enum_srswor(6, 4),
    function(s1) enum_cps(w[s1], 2),
    y6,
    phase1_srs(6),
    rep(1, 6),
    "joint",
    pairs = TRUE
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("the pair form is the estimator of Hidiroglou, Rao and Haziza on every sample", {
  skip_if_slow()
  cps <- enum_cps(c(1, 2, 0.5, 3, 1.5, 1), 4)
  pi1 <- enum_mean_hits(cps)
  joint1 <- enum_joint_hits(cps)
  y6 <- y7[1:6]
  w <- c(1, 2, 0.5, 3, 1.5, 1)
  cases <- list(
    srswor = list(function(s1) enum_srswor(length(s1), 3), "srswor"),
    joint = list(function(s1) enum_cps(w[s1], 2), "joint")
  )
  for (name in names(cases)) {
    estimate <- twophase_estimate(
      y6,
      pi1,
      joint1,
      phase1_syg(pi1),
      rep(1, 6),
      cases[[name]][[2]],
      pairs = TRUE
    )
    exact <- twophase_estimate(
      y6,
      pi1,
      joint1,
      phase1_syg(pi1),
      rep(1, 6),
      cases[[name]][[2]],
      psd = "none"
    )
    records <- enum_two_phase(cps, cases[[name]][[1]])
    got <- vapply(records, estimate, 0)
    want <- vapply(
      records,
      function(rec) {
        pairs_by_hand(
          y6[rec$s2],
          pi1[rec$s2],
          joint1[rec$s2, rec$s2],
          rec$q,
          rec$q_joint
        )
      },
      0
    )
    expect_equal(got, want, info = name)
    # It is not the exact form, which differs on the diagonal.
    expect_gt(max(abs(got - vapply(records, exact, 0))), 0.1)
  }
})

test_that("SRSWOR at both phases gives the same estimator either way", {
  pairs <- twophase_estimate(
    y7[1:6],
    rep(4 / 6, 6),
    NULL,
    phase1_srs(6),
    rep(1, 6),
    "srswor",
    pairs = TRUE
  )
  exact <- twophase_estimate(
    y7[1:6],
    rep(4 / 6, 6),
    NULL,
    phase1_srs(6),
    rep(1, 6),
    "srswor"
  )
  records <- enum_two_phase(enum_srswor(6, 4), function(s1) {
    enum_srswor(length(s1), 2)
  })
  expect_equal(vapply(records, pairs, 0), vapply(records, exact, 0))
})

test_that("a term takes pairs only on its own units and a kernel that vanishes on constants", {
  srs <- variance_term(1:6, list(variance_kernel_srswor(6, 0.5)), list(1:6))
  expect_true(variance_term_takes_pairs(srs, 1:6))
  expect_false(variance_term_takes_pairs(srs, NULL))
  # Two phase-1 rows in one phase-2 unit, and one row over two units.
  clusters <- variance_term(
    rep(1:3, each = 2),
    list(variance_kernel_srswor(3, 0.5)),
    list(1:3)
  )
  expect_true(variance_term_takes_pairs(clusters, rep(c(7, 8, 9), each = 2)))
  expect_false(variance_term_takes_pairs(clusters, 1:6))
  expect_false(variance_term_takes_pairs(srs, rep(1:3, each = 2)))
  # A Poisson kernel compares no units.
  poisson <- variance_term(
    1:6,
    list(variance_kernel_poisson(rep(0.5, 6))),
    list(1:6)
  )
  expect_false(variance_term_takes_pairs(poisson, 1:6))
  # Blocks of several kernels, one of which does not vanish.
  mixed <- variance_term(
    1:6,
    list(variance_kernel_srswor(3, 0.5), variance_kernel_poisson(rep(0.5, 3))),
    list(1:3, 4:6)
  )
  expect_false(variance_term_takes_pairs(mixed, 1:6))
})

test_that("an executed sample takes the pair form, by hand and by option", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:60,
    h = rep(c("a", "b", "c"), each = 20),
    g = rep(c("x", "y"), 30),
    size = rep(1:4, 15),
    y = (1:60) %% 7 + 1
  )
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 8) |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 5) |>
    execute(phase1, seed = 2)
  phase2 <- phase2[rev(seq_len(nrow(phase2))), ]
  rows1 <- as.data.frame(phase1)[phase2$.phase1_row, ]
  same <- outer(rows1$h, rows1$h, "==")
  joint1 <- ifelse(same, 8 * 7 / (20 * 19), (8 / 20)^2)
  n1g <- table(phase1$g)
  q <- as.numeric(5 / n1g[phase2$g])
  q_joint <- tcrossprod(q)
  for (level in names(n1g)) {
    i <- which(phase2$g == level)
    q_joint[i, i] <- 5 * 4 / (n1g[[level]] * (n1g[[level]] - 1))
  }
  want <- pairs_by_hand(phase2$y, rep(8 / 20, nrow(phase2)), joint1, q, q_joint)
  export <- function(...) {
    suppressWarnings(
      as_svrepdesign(
        phase2,
        type = "fay_gen_rep",
        variance_options = list(...)
      ),
      classes = "samplyr_warning_psd_projected"
    )
  }
  variance <- function(d) as.numeric(stats::vcov(survey::svytotal(~y, d)))
  pairs <- expect_no_warning(as_svrepdesign(phase2, type = "fay_gen_rep"))
  expect_equal(variance(pairs), want)
  expect_identical(attr(pairs, "samplyr_replication")$twophase, "syg")
  ht <- export(twophase = "ht")
  expect_identical(attr(ht, "samplyr_replication")$twophase, "ht")
  expect_false(isTRUE(all.equal(variance(ht), want)))
  # A Bernoulli first phase compares no units.
  bernoulli <- sampling_design() |>
    draw(frac = 0.5, method = "bernoulli") |>
    execute(frame, seed = 3)
  second <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 5) |>
    execute(bernoulli, seed = 2)
  d <- as_svrepdesign(second, type = "fay_gen_rep")
  expect_identical(attr(d, "samplyr_replication")$twophase, "ht")
  expect_error(
    export(twophase = "pairs"),
    class = "samplyr_error_variance_options"
  )
})

test_that("elements inside first-phase clusters take the generalized pair form", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:120,
    cluster = rep(1:24, each = 5),
    y = (1:120 * 7) %% 13
  )
  phase1 <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 1)
  # Eight elements of twenty-four, so some clusters keep one element and
  # the phase-2 sample alone does not show that a cluster holds several.
  phase2 <- sampling_design() |> draw(n = 8) |> execute(phase1, seed = 4)
  expect_true(any(table(phase2$cluster) == 1))
  d <- as_svrepdesign(phase2, type = "fay_gen_rep")
  expect_identical(attr(d, "samplyr_replication")$twophase, "syg")
  ht <- suppressWarnings(
    as_svrepdesign(
      phase2,
      type = "fay_gen_rep",
      variance_options = list(twophase = "ht")
    ),
    classes = "samplyr_warning_psd_projected"
  )
  expect_identical(attr(ht, "samplyr_replication")$twophase, "ht")
  # A second phase of whole clusters takes pairs on the stage-1 term, and
  # the term inside the clusters is scaled, not paired.
  whole <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    execute(phase1, seed = 4)
  d <- as_svrepdesign(whole, type = "fay_gen_rep")
  expect_identical(attr(d, "samplyr_replication")$twophase, "syg")
})

test_that("the generalized pair form is unbiased", {
  skip_if_slow()
  # Phase 1 takes two of three clusters and two of three elements in each.
  # Phase 2 takes two of the four elements. The stage-1 term is over
  # clusters of two phase-2 units and takes the generalized pair form, and
  # the term inside the clusters takes pairs; without the phase-2 units of
  # phase 1's rows, both keep the Horvitz-Thompson type diagonal.
  cluster <- rep(1:3, each = 3)
  y9 <- c(4, 9, 1, 7, 3, 6, 2, 8, 5)
  first <- enum_two_stage(enum_srswor(3, 2), rep(list(enum_srswor(3, 2)), 3))
  two_stage <- function(s1, joint1) {
    taken <- match(cluster[s1], unique(cluster[s1]))
    inside <- unname(split(seq_along(s1), taken))
    variance_form(
      list(
        variance_term(
          taken,
          list(variance_kernel_srswor(2, 2 / 3)),
          list(1:2),
          n_units = 2
        ),
        variance_term(
          seq_along(s1),
          lapply(inside, function(i) {
            variance_block_scale(variance_kernel_srswor(2, 2 / 3), 2 / 3)
          }),
          inside
        )
      ),
      length(s1)
    )
  }
  second <- function(s1) enum_srswor(length(s1), 2)
  form1 <- two_stage(c(1, 2, 4, 6), NULL)
  form <- variance_twophase_form(
    form1,
    c(1, 3),
    1:2,
    c(1, 1),
    c(0.5, 0.5),
    "srswor",
    psd = "none",
    unit1 = 1:4
  )
  expect_identical(attr(form, "twophase_terms"), c(syg = 2L, ht = 0L))
  for (pairs in c(FALSE, TRUE)) {
    moments <- check_twophase(
      first,
      second,
      y9,
      two_stage,
      rep(1, 9),
      "srswor",
      psd = "none",
      pairs = pairs
    )
    expect_equal(
      moments$expectation,
      moments$truth,
      tolerance = 1e-10,
      info = pairs
    )
  }
})

## The phase-1 rows behind a phase-2 stratum

test_that("a stratum is read on the phase-1 rows only when they hold its units", {
  # Phase 1: SRS of 10 from 40. Phase 2 takes 2 of the 6 units of stratum
  # "a" and 2 of the 4 of stratum "b".
  form1 <- variance_form(
    list(variance_term(
      1:10,
      list(variance_kernel_srswor(10, 10 / 40)),
      list(1:10),
      n_units = 10
    )),
    10
  )
  pool1 <- rep(c("a", "b"), c(6, 4))
  pools <- list(a = 1:2, b = 3:4)
  q <- c(2 / 6, 2 / 6, 2 / 4, 2 / 4)
  rows <- variance_twophase_pool_rows(form1, pools, pool1, 1:10, q, 2000)
  # Neither stratum is a phase-1 stratum, so both counts vary.
  expect_identical(rows, list(1:6, 7:10))
  # A stratum that is the whole first phase has a fixed count.
  whole <- variance_twophase_pool_rows(
    form1,
    list(a = 1:5),
    rep("a", 10),
    1:10,
    rep(5 / 10, 5),
    2000
  )
  expect_identical(whole, list(NULL))
  # Rows that do not hold the units the fractions imply decide nothing.
  expect_null(variance_twophase_pool_rows(
    form1,
    pools,
    rep(c("a", "b"), c(5, 5)),
    1:10,
    q,
    2000
  ))
  expect_null(variance_twophase_pool_rows(form1, pools, NULL, 1:10, q, 2000))
  expect_null(variance_twophase_pool_rows(form1, pools, pool1, NULL, q, 2000))
  # Several rows of one phase-2 sampling unit count once, by their first.
  expect_identical(
    variance_twophase_pool_rows(
      form1,
      list(a = 1:2),
      rep("a", 10),
      rep(1:5, each = 2),
      rep(2 / 5, 2),
      2000
    ),
    list(c(1L, 3L, 5L, 7L, 9L))
  )
})

## A second phase drawn in several stages

## The two-phase estimator of a second phase of SRSWOR areas then SRSWOR
## rows, written by hand: the Hidiroglou-Rao phase-1 term on pairs of
## second-phase rows, with the SRS pair weight of an SRSWOR first phase and
## each pair's probability in closed form, plus the two-stage SRS estimator
## of the second phase on z = y / pi_1. With `ht = TRUE` the phase-1 term is
## the Horvitz-Thompson type sum_{k,l} Sigma_1,kl z_k z_l / q_kl instead,
## where Sigma_1 = c (I - J / n_1) and the pair weight w1 is c / n_1.
twophase_two_stage_by_hand <- function(
  z,
  area,
  big_m,
  n_a,
  big_n_a,
  w1,
  ht = FALSE,
  n1 = NULL
) {
  m_i <- as.numeric(table(area)[as.character(area)])
  q_a <- n_a / big_n_a
  q_b <- m_i / big_m
  phase1 <- 0
  rows <- seq_along(z)
  for (a in rows[-length(rows)]) {
    for (b in rows[rows > a]) {
      q_ab <- if (area[a] == area[b]) {
        q_a * q_b[a] * (m_i[a] - 1) / (big_m[a] - 1)
      } else {
        q_a * (n_a - 1) / (big_n_a - 1) * q_b[a] * q_b[b]
      }
      phase1 <- phase1 +
        if (ht) {
          -2 * w1 * z[a] * z[b] / q_ab
        } else {
          w1 * (z[a] - z[b])^2 / q_ab
        }
    }
  }
  if (ht) {
    # The diagonal Sigma_1,kk / q_k, with Sigma_1,kk = w1 (n_1 - 1).
    phase1 <- phase1 + sum(w1 * (n1 - 1) * z^2 / (q_a * q_b))
  }
  totals <- tapply(z / q_b, area, sum)
  stage_a <- big_n_a^2 * (1 - q_a) * stats::var(totals) / n_a
  stage_b <- sum(vapply(
    split(rows, area),
    function(i) {
      if (length(i) < 2L) {
        return(0)
      }
      big_m[i[1]]^2 * (1 - q_b[i[1]]) * stats::var(z[i]) / length(i)
    },
    0
  ))
  phase1 + stage_a + big_n_a / n_a * stage_b
}

test_that("the two-stage second phase estimator by hand is unbiased", {
  skip_if_slow()
  # Oracle: enumeration (rung 2) of every phase-1 sample of 9 of 12 rows in
  # four areas of three, and every second phase of 2 areas then 2 rows.
  y <- c(3, 8, 1, 12, 7, 9, 2, 2, 15, 6, 4, 11)
  area <- rep(1:4, each = 3)
  n1 <- 9
  w1 <- (1 - n1 / 12) / (n1 - 1)
  prob <- totals <- values <- values_ht <- numeric(0)
  for (s1 in utils::combn(12, n1, simplify = FALSE)) {
    present <- unique(area[s1])
    p1 <- 1 / choose(12, n1)
    for (picked in utils::combn(length(present), 2L, simplify = FALSE)) {
      areas <- present[picked]
      pa <- 1 / choose(length(present), 2L)
      within <- lapply(areas, function(a) {
        rows <- s1[area[s1] == a]
        take <- min(2L, length(rows))
        lapply(utils::combn(length(rows), take, simplify = FALSE), function(j) {
          list(rows = rows[j], prob = 1 / choose(length(rows), take))
        })
      })
      for (left in within[[1]]) {
        for (right in within[[2]]) {
          s2 <- c(left$rows, right$rows)
          big_m <- as.numeric(table(area[s1])[as.character(area[s2])])
          z <- y[s2] * 12 / n1
          q <- 2 /
            length(present) *
            (c(
              rep(length(left$rows), length(left$rows)),
              rep(length(right$rows), length(right$rows))
            ) /
              big_m)
          prob <- c(prob, p1 * pa * left$prob * right$prob)
          totals <- c(totals, sum(z / q))
          values <- c(
            values,
            twophase_two_stage_by_hand(
              z,
              area[s2],
              big_m,
              2,
              length(present),
              w1
            )
          )
          values_ht <- c(
            values_ht,
            twophase_two_stage_by_hand(
              z,
              area[s2],
              big_m,
              2,
              length(present),
              w1,
              ht = TRUE,
              n1 = n1
            )
          )
        }
      }
    }
  }
  expect_equal(sum(prob), 1)
  truth <- sum(prob * (totals - sum(prob * totals))^2)
  expect_equal(sum(prob * totals), sum(y))
  expect_equal(sum(prob * values), truth)
  expect_equal(sum(prob * values_ht), truth)
})

test_that("a second phase of SRSWOR areas then rows exports the estimator by hand", {
  skip_if_slow()
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressWarnings(expr, classes = "samplyr_warning_size_capped")
  }
  frame <- data.frame(
    id = 1:240,
    area = rep(1:48, each = 5),
    y = 10 * sin(rep(1:48, each = 5)) + (1:240) %% 7
  )
  design2 <- sampling_design() |>
    cluster_by(area) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 2)
  for (seed in 1:3) {
    s1 <- quiet(execute(sampling_design() |> draw(n = 120), frame, seed = seed))
    s2 <- quiet(execute(design2, s1, seed = seed + 10))
    # Oracle: the estimator by hand (rung 1), whose unbiasedness the
    # enumeration above shows. Some areas hold a single phase-1 row and
    # give it whole.
    big_m <- as.numeric(table(s1$area)[as.character(s2$area)])
    expected <- twophase_two_stage_by_hand(
      s2$y * 2,
      s2$area,
      big_m,
      8,
      length(unique(s1$area)),
      (1 - 120 / 240) / (120 - 1)
    )
    exported <- quiet(as_svrepdesign(
      s2,
      type = "gen_boot",
      variance_options = list(exact_vcov = TRUE)
    ))
    expect_equal(
      unname(stats::vcov(survey::svytotal(~y, exported))[1, 1]),
      expected
    )
    expect_identical(
      attr(exported, "samplyr_replication")$twophase,
      "syg"
    )
  }
})

test_that("a second phase of several stages is taken or refused alike by report and export", {
  skip_if_slow()
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(
      suppressWarnings(
        expr,
        classes = c(
          "samplyr_warning_psd_projected",
          "samplyr_warning_size_capped",
          "samplyr_warning_systematic_variance"
        )
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  frame <- data.frame(
    id = 1:240,
    area = rep(1:48, each = 5),
    psu = rep(1:24, each = 10),
    h = rep(1:2, 120),
    y = (1:240) %% 13
  )
  srs1 <- sampling_design() |> draw(n = 120)
  areas <- function(...) {
    sampling_design() |> cluster_by(area) |> draw(...)
  }
  cases <- list(
    srs = list(srs1, areas(n = 8) |> add_stage() |> draw(n = 2), "supported"),
    stratified = list(
      srs1,
      sampling_design() |>
        stratify_by(h) |>
        cluster_by(area) |>
        draw(n = 4) |>
        add_stage() |>
        draw(n = 2),
      "supported"
    ),
    systematic = list(
      srs1,
      areas(n = 8, method = "systematic") |> add_stage() |> draw(n = 2),
      "refused"
    ),
    stratified_below = list(
      srs1,
      areas(n = 8) |> add_stage() |> stratify_by(h) |> draw(n = 1),
      "refused"
    ),
    clusters_last = list(
      srs1,
      sampling_design() |>
        cluster_by(psu) |>
        draw(n = 6) |>
        add_stage() |>
        cluster_by(area) |>
        draw(n = 1),
      "refused"
    ),
    # Its stage-1 term takes the generalized pair form, and is projected.
    clustered_phase1 = list(
      sampling_design() |>
        cluster_by(psu) |>
        draw(n = 12) |>
        add_stage() |>
        draw(n = 6),
      areas(n = 6) |> add_stage() |> draw(n = 2),
      "approximate"
    )
  )
  call <- 'as_svrepdesign(x, type = "fay_gen_rep")'
  for (case in names(cases)) {
    s1 <- quiet(execute(cases[[case]][[1]], frame, seed = 1))
    s2 <- quiet(execute(cases[[case]][[2]], s1, seed = 2))
    status <- cases[[case]][[3]]
    for (report in list(
      quiet(variance_estimators(s2)),
      quiet(variance_estimators(cases[[case]][[2]], s1))
    )) {
      expect_identical(
        report$status[report$call == call],
        status,
        info = case
      )
    }
    if (status != "refused") {
      expect_s3_class(
        quiet(as_svrepdesign(s2, type = "fay_gen_rep")),
        "svyrep.design"
      )
    } else {
      expect_error(
        quiet(as_svrepdesign(s2, type = "fay_gen_rep")),
        class = "samplyr_error_genrep_unsupported",
        info = case
      )
    }
  }
})

## The linearization export handed survey the areas alone, so survey read a
## second phase of whole areas and overstated by about 12 percent. It now
## passes both stages and gives the Horvitz-Thompson type estimator.
test_that("linearization of a second phase in two stages gives the estimator by hand", {
  skip_if_slow()
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressWarnings(expr, classes = "samplyr_warning_size_capped")
  }
  frame <- data.frame(
    id = 1:240,
    area = rep(1:48, each = 5),
    y = 10 * sin(rep(1:48, each = 5)) + (1:240) %% 7
  )
  design2 <- sampling_design() |>
    cluster_by(area) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 2)
  for (seed in 1:3) {
    s1 <- quiet(execute(sampling_design() |> draw(n = 120), frame, seed = seed))
    s2 <- quiet(execute(design2, s1, seed = seed + 10))
    # Oracle: the Horvitz-Thompson type estimator by hand (rung 1), whose
    # unbiasedness the enumeration above shows.
    big_m <- as.numeric(table(s1$area)[as.character(s2$area)])
    expected <- twophase_two_stage_by_hand(
      s2$y * 2,
      s2$area,
      big_m,
      8,
      length(unique(s1$area)),
      (1 - 120 / 240) / (120 - 1),
      ht = TRUE,
      n1 = 120
    )
    lin <- quiet(as_svydesign(s2))
    expect_equal(
      unname(stats::vcov(survey::svytotal(~y, lin))[1, 1]),
      expected,
      info = paste("seed", seed)
    )
  }
})

test_that("the generalized pair form is unbiased over clusters of unequal size", {
  skip_if_slow()
  # Oracle: enumeration (rung 2). Phase 1 takes two of three clusters of
  # two, three and four rows whole; phase 2 takes three of its rows. The
  # stage-1 term's row sums are not zero, since the clusters differ in size.
  cluster <- rep(1:3, c(2, 3, 4))
  y9 <- c(4, 9, 1, 7, 3, 6, 2, 8, 5)
  first <- enum_two_stage(
    enum_srswor(3, 2),
    lapply(c(2, 3, 4), function(m) enum_srswor(m, m))
  )
  whole <- function(s1, joint1) {
    taken <- match(cluster[s1], unique(cluster[s1]))
    variance_form(
      list(variance_term(
        taken,
        list(variance_kernel_srswor(2, 2 / 3)),
        list(1:2),
        n_units = 2
      )),
      length(s1)
    )
  }
  second <- function(s1) enum_srswor(length(s1), 3)
  form1 <- whole(1:5, NULL)
  expect_true(any(
    variance_term_row_sums(
      form1$terms[[1]],
      variance_term_units_held(form1$terms[[1]], 1:5)
    ) !=
      0
  ))
  moments <- check_twophase(
    first,
    second,
    y9,
    whole,
    rep(1, 9),
    "srswor",
    psd = "none",
    pairs = TRUE
  )
  expect_equal(moments$expectation, moments$truth, tolerance = 1e-10)
})

test_that("a phase-1 parent left empty holds no phase-2 unit in the pair form", {
  skip_if_slow()
  # Oracle: closed forms (rung 1) for both parts given phase 1, with every
  # phase-2 sample enumerated. Phase 1 takes 4 of 8 PSUs, then Bernoulli
  # rows; seed 19 leaves one PSU empty, kept as a zero-weight row.
  N <- 8
  n <- 4
  p <- .5
  frame <- data.frame(psu = rep(1:N, each = 3), hh = 1:24)
  frame$y <- c(5, 9, 2, 14, 3, 8, 1, 7, 12, 6, 4, 10) |> rep(2)
  s1 <- sampling_design() |>
    add_stage(label = "psu") |>
    cluster_by(psu) |>
    draw(n = n) |>
    add_stage(label = "hh") |>
    draw(frac = p, method = "bernoulli", on_empty = "silent") |>
    execute(frame, seed = 19)
  drawn <- execute(
    sampling_design() |> cluster_by(psu) |> draw(n = n),
    frame,
    seed = 19
  )
  expect_length(setdiff(drawn$psu, s1$psu), 1L)
  t_psu <- vapply(unique(drawn$psu), function(i) sum(s1$y[s1$psu == i]) / p, 0)
  v1 <- N^2 *
    (1 - n / N) *
    stats::var(t_psu) /
    n +
    (N / n) * sum((1 - p) * s1$y^2 / p^2)
  z <- s1$.weight * s1$y
  # Mean of the estimator over every phase-2 sample, which SRSWOR draws
  # with equal chances.
  enumerate <- function(design2, count, twophase) {
    seen <- list()
    terms <- NULL
    for (seed in 101:1100) {
      s2 <- execute(design2, s1, seed = seed)
      key <- paste(sort(s2$hh), collapse = ",")
      if (!is.null(seen[[key]])) {
        next
      }
      built <- build_twophase_variance_form(
        s2,
        psd = "none",
        twophase = twophase
      )
      terms <- attr(built$form, "twophase_terms")
      u <- built$weight * built$rows$y
      seen[[key]] <- variance_form_quad(built$form, u)[1, 1]
      if (length(seen) == count) break
    }
    expect_length(seen, count)
    list(mean = mean(unlist(seen)), terms = terms)
  }
  n1 <- nrow(s1)
  totals <- tapply(z, s1$psu, sum)
  m1 <- length(totals)
  cases <- list(
    rows = list(
      design = sampling_design() |> draw(n = 3),
      count = choose(n1, 3),
      truth = v1 + n1^2 * (1 - 3 / n1) * stats::var(z) / 3
    ),
    psus = list(
      design = sampling_design() |> cluster_by(psu) |> draw(n = 2),
      count = choose(m1, 2),
      truth = v1 + m1^2 * (1 - 2 / m1) * stats::var(totals) / 2
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    for (twophase in c("syg", "ht")) {
      got <- enumerate(case$design, case$count, twophase)
      expect_equal(got$mean, case$truth, info = paste(name, twophase))
    }
    # The stage-1 term takes the generalized pair form.
    expect_identical(
      enumerate(case$design, case$count, "syg")$terms[["syg"]],
      1L,
      info = name
    )
  }
})
