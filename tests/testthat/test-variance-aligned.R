## Seeded generalized replicates and two-phase factors that continue phase 1

aligned_frame <- function() {
  withr::with_seed(1, {
    frame <- data.frame(id = 1:300, g = rep(c("a", "b", "c"), each = 100),
      size = stats::rgamma(300, 3), x = stats::rnorm(300, 10))
    frame$y <- 2 * frame$x + stats::rnorm(300)
    frame
  })
}

aligned_export <- function(s, replicates = 400, ...) {
  suppressWarnings(as_svrepdesign(s, type = "gen_boot",
    replicates = replicates,
    variance_options = list(exact_vcov = TRUE, ...)))
}

## The replicate covariance of a phase-1 total of x and a phase-2 total of y.
replicate_cross <- function(rep1, x1, rep2, y2) {
  t1 <- colSums(stats::weights(rep1, "analysis") * x1)
  t2 <- colSums(stats::weights(rep2, "analysis") * y2)
  full1 <- sum(stats::weights(rep1, "sampling") * x1)
  full2 <- sum(stats::weights(rep2, "sampling") * y2)
  sqrt(rep1$scale * rep2$scale) * sum((t1 - full1) * (t2 - full2))
}

srs_design <- function(n) sampling_design() |> draw(n = n)

## T1. The seed

test_that("a seed gives the same columns again and leaves the session's stream", {
  skip_if_not_installed("survey")
  s <- execute(srs_design(40), aligned_frame(), seed = 1)
  export <- function(seed) {
    stats::weights(as_svrepdesign(s, type = "gen_boot", replicates = 20,
      variance_options = list(seed = seed)), "analysis")
  }
  withr::with_seed(5, {
    first <- export(3)
    after_first <- stats::runif(1)
  })
  withr::with_seed(5, after_none <- stats::runif(1))
  expect_identical(after_first, after_none)
  expect_identical(export(3), first)
  expect_false(isTRUE(all.equal(export(4), first)))
  expect_error(
    as_svrepdesign(s, type = "gen_boot", variance_options = list(seed = 1.5)),
    class = "samplyr_error_variance_options"
  )
  expect_error(
    as_svrepdesign(s, type = "fay_gen_rep", variance_options = list(seed = 1)),
    class = "samplyr_error_variance_options"
  )
  expect_null(attr(as_svrepdesign(s, type = "gen_boot", replicates = 20),
    "samplyr_replication")$phase1_aligned)
})

## T2. The two exports share their columns

test_that("seeded exports of the two phases have the covariance of the centered phase-1 form", {
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  cases <- list(
    srs_srs = list(srs_design(60), srs_design(20), pool = NULL,
      center = TRUE),
    srs_stratified = list(srs_design(60),
      sampling_design() |> stratify_by(g) |> draw(n = 5), pool = "g",
      center = TRUE),
    srs_bernoulli = list(srs_design(60),
      sampling_design() |> draw(frac = 0.4, method = "bernoulli"),
      pool = NULL, center = FALSE)
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    s1 <- execute(case[[1]], frame, seed = 1)
    s2 <- suppressWarnings(execute(case[[2]], s1, seed = 2))
    rep1 <- aligned_export(s1, seed = 11)
    rep2 <- aligned_export(s2, seed = 11)
    expect_true(attr(rep2, "samplyr_replication")$phase1_aligned,
      info = name)
    d1 <- as.data.frame(s1)
    d2 <- as.data.frame(s2)
    u1 <- d1$.weight * d1$x
    u2 <- d2$.weight * d2$y
    # SRS of 60 from 300: (1 - f) n / (n - 1) (I - J / n) on u1, met with
    # the phase-2 values centered within their phase-2 stratum.
    if (case$center) {
      pool <- if (is_null(case$pool)) rep(1L, nrow(d2)) else d2[[case$pool]]
      u2 <- u2 - stats::ave(u2, pool)
    }
    hand <- (1 - 60 / 300) * 60 / 59 *
      sum((u1 - mean(u1))[d2$.phase1_row] * u2)
    expect_equal(replicate_cross(rep1, d1$x, rep2, d2$y), hand, info = name)
    # Another seed for one of them breaks the link.
    other <- aligned_export(s2, seed = 12)
    expect_false(isTRUE(all.equal(
      replicate_cross(rep1, d1$x, other, d2$y), hand, tolerance = 1e-3
    )), info = name)
  }
})

test_that("a seed does not change the variance of a two-phase total", {
  skip_if_not_installed("survey")
  frame <- withr::with_seed(1, {
    f <- data.frame(id = 1:600, ea = rep(1:60, each = 10),
      g = rep(c("a", "b", "c"), each = 200), x = stats::rnorm(600, 10))
    f$y <- 2 * f$x + stats::rnorm(600) + f$ea / 10
    f
  })
  cases <- list(
    srs = list(srs_design(120), srs_design(40)),
    stratified = list(sampling_design() |> stratify_by(g) |> draw(n = 40),
      sampling_design() |> stratify_by(g) |> draw(n = 10)),
    within_clusters = list(
      sampling_design() |> add_stage() |> cluster_by(ea) |> draw(n = 12) |>
        add_stage() |> draw(n = 6),
      sampling_design() |> stratify_by(ea) |> draw(n = 3))
  )
  variance <- function(s, ...) {
    as.numeric(stats::vcov(survey::svytotal(~y,
      aligned_export(s, replicates = 900, ...))))
  }
  for (name in names(cases)) {
    s1 <- execute(cases[[name]][[1]], frame, seed = 1)
    s2 <- suppressWarnings(execute(cases[[name]][[2]], s1, seed = 2))
    expect_equal(variance(s2, seed = 1), variance(s2), info = name)
    expect_true(attr(aligned_export(s2, replicates = 900, seed = 1),
      "samplyr_replication")$phase1_aligned, info = name)
  }
})

test_that("a second phase without the construction is flagged, not aligned", {
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  flag <- function(p1, p2, type = "gen_boot", ...) {
    s1 <- execute(p1, frame, seed = 1, frame_digest = "full")
    s2 <- suppressWarnings(execute(p2, s1, seed = 2, frame_digest = "full"))
    rep <- suppressWarnings(as_svrepdesign(s2, type = type,
      variance_options = list(...)))
    attr(rep, "samplyr_replication")$phase1_aligned
  }
  sampford <- sampling_design() |>
    draw(n = 60, method = "pps_sampford", mos = size)
  brewer <- sampling_design() |>
    draw(n = 20, method = "pps_brewer", mos = size)
  expect_false(flag(sampford, srs_design(20), seed = 1))
  expect_false(flag(srs_design(60), brewer, seed = 1))
  expect_true(flag(sampford,
    sampling_design() |> draw(n = 20, method = "pps_poisson", mos = size),
    seed = 1))
  # A second phase across the first phase's strata whose exact form is
  # indefinite on this sample is projected, so it has no such construction.
  across <- function(seed) {
    s1 <- execute(sampling_design() |> stratify_by(g) |> draw(n = 40),
      frame, seed = 1)
    s2 <- execute(srs_design(30), s1, seed = 2)
    expect_error(
      as_svrepdesign(s2, type = "gen_boot",
        variance_options = list(psd = "refuse")),
      class = "samplyr_error_variance_indefinite"
    )
    attr(suppressWarnings(as_svrepdesign(s2, type = "gen_boot",
      variance_options = list(seed = seed))),
      "samplyr_replication")$phase1_aligned
  }
  expect_false(across(1))
  # Fay's replication is deterministic for one form and never continues.
  expect_false(flag(sampling_design() |> stratify_by(g) |> draw(n = 20),
    srs_design(24), type = "fay_gen_rep"))
  # Exact replicates below the nested rank keep the variance, unaligned.
  s1 <- execute(sampling_design() |> stratify_by(g) |> draw(n = 20), frame,
    seed = 1)
  s2 <- execute(srs_design(24), s1, seed = 2)
  few <- aligned_export(s2, replicates = 40, seed = 1)
  many <- aligned_export(s2, replicates = 400, seed = 1)
  expect_false(attr(few, "samplyr_replication")$phase1_aligned)
  expect_true(attr(many, "samplyr_replication")$phase1_aligned)
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, few))),
    as.numeric(stats::vcov(survey::svytotal(~y, many))))
})

## T3. Calibration on the first phase

test_that("svrep calibrates the second phase on the first with matched columns", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  n_pop <- 1000
  frame <- withr::with_seed(5, {
    f <- data.frame(id = seq_len(n_pop), x = stats::rgamma(n_pop, 4))
    f$y <- 3 * f$x + stats::rnorm(n_pop, 0, 3)
    f
  })
  s1 <- execute(srs_design(300), frame, seed = 1)
  s2 <- execute(srs_design(75), s1, seed = 2)
  rep1 <- aligned_export(s1, replicates = 500, seed = 3)
  rep2 <- aligned_export(s2, replicates = 500, seed = 3)
  calibrated <- svrep::calibrate_to_sample(rep2, rep1, ~x,
    control_col_matches = seq_len(500))
  d1 <- as.data.frame(s1)
  d2 <- as.data.frame(s2)
  fit <- stats::lm(y ~ x, d2)
  # The regression estimator's variance: the slope's part from the whole
  # first phase, and the residuals as an SRS of 75 from the population.
  hand <- n_pop^2 * (1 - 300 / n_pop) * stats::coef(fit)[["x"]]^2 *
    stats::var(d1$x) / 300 +
    n_pop^2 * (1 / 75 - 1 / n_pop) * stats::var(stats::residuals(fit))
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, calibrated))),
    hand, tolerance = 0.01)
  expect_equal(sum(stats::weights(calibrated, "sampling") * d2$x),
    sum(d1$.weight * d1$x))
  # The plain total keeps the double-expansion variance, far above it.
  expect_gt(as.numeric(stats::vcov(survey::svytotal(~y, rep2))), 3 * hand)
})

test_that("svrep rebuilds the replicate design of every type", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- withr::with_seed(1, {
    f <- data.frame(id = 1:400, g = rep(c("a", "b"), each = 200),
      ea = rep(1:40, each = 10), x = stats::rnorm(400, 10))
    f$y <- f$x + stats::rnorm(400)
    f
  })
  samples <- list(
    stratified = sampling_design() |> stratify_by(g) |> draw(n = 20) |>
      execute(frame, seed = 1),
    # Every unit taken, so the replicates have no variance.
    census = sampling_design() |> draw(n = 400) |> execute(frame, seed = 1),
    two_stage = sampling_design() |> add_stage() |> cluster_by(ea) |>
      draw(n = 10) |> add_stage() |> draw(n = 4) |> execute(frame, seed = 1)
  )
  types <- c("auto", "JK1", "JKn", "BRR", "Fay", "bootstrap", "subbootstrap",
    "mrbbootstrap", "rwyb", "gen_boot", "fay_gen_rep")
  calibrated <- character(0)
  for (name in names(samples)) {
    for (type in types) {
      design <- tryCatch(
        suppressWarnings(suppressMessages(
          as_svrepdesign(samples[[name]], type = type)
        )),
        samplyr_error = function(e) NULL
      )
      if (is_null(design)) {
        next
      }
      columns <- ncol(stats::weights(design, "analysis"))
      control <- suppressWarnings(as_svrepdesign(samples$stratified,
        type = "bootstrap", replicates = columns))
      result <- suppressWarnings(suppressMessages(
        svrep::calibrate_to_sample(design, control, ~x,
          control_col_matches = seq_len(columns))
      ))
      expect_s3_class(result, "svyrep.design")
      calibrated <- c(calibrated, paste(name, type))
    }
  }
  # Each type is met on at least one sample, the generalized ones on all.
  expect_setequal(unique(sub(".* ", "", calibrated)), types)
  expect_true(all(c(outer(names(samples), c("gen_boot", "fay_gen_rep"),
    paste)) %in% calibrated))
})
