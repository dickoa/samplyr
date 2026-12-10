## The generalized replicate exports, gen_boot and fay_gen_rep

skip_if_not_installed("survey")

genrep_total_vcov <- function(design, formula = ~y) {
  v <- stats::vcov(survey::svytotal(formula, design, na.rm = TRUE))
  matrix(as.numeric(v), nrow(v))
}

form_vcov <- function(s, vars = "y") {
  input <- build_variance_input(s)
  u <- as.matrix(input$rows[vars]) * input$weight
  u[input$weight == 0, ] <- 0
  unname(variance_form_quad(build_variance_form(input), u))
}

two_stage_frame <- function() {
  data.frame(
    psu = rep(1:6, each = 4),
    h = rep(c("a", "b"), each = 12),
    y = c(
      2,
      9,
      4,
      4,
      7,
      1,
      0,
      3,
      8,
      8,
      2,
      5,
      6,
      1,
      9,
      3,
      3,
      7,
      2,
      2,
      5,
      0,
      4,
      6
    ),
    x = rep(c(1, 3, 2, 5), 6)
  )
}

two_stage_sample <- function(seed = 1) {
  sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2) |>
    execute(two_stage_frame(), seed = seed)
}

## Exactness (rung 1), and today's linearized variance (rung 4)

test_that("Fay and exact replicates reproduce the form for every total", {
  s <- two_stage_sample()
  target <- form_vcov(s, c("y", "x"))
  fay <- as_svrepdesign(s, type = "fay_gen_rep")
  exact <- withr::with_seed(
    2,
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 40,
      variance_options = list(exact_vcov = TRUE)
    )
  )
  exact_mean <- withr::with_seed(
    2,
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 40,
      mse = FALSE,
      variance_options = list(exact_vcov = TRUE)
    )
  )
  for (design in list(fay, exact, exact_mean)) {
    expect_equal(genrep_total_vcov(design, ~ y + x), target, tolerance = 1e-10)
  }
  # survey's linearized two-stage estimator is the same form (route check).
  expect_equal(
    genrep_total_vcov(fay, ~ y + x),
    genrep_total_vcov(as_svydesign(s), ~ y + x),
    tolerance = 1e-10
  )
})

test_that("exact replicates cover stratified, Poisson and with-replacement samples", {
  frame <- data.frame(
    h = rep(c("a", "b"), c(10, 14)),
    size = rep(1:4, 6),
    y = sqrt(1:24) * 3
  )
  samples <- list(
    stratified = sampling_design() |> stratify_by(h) |> draw(n = 4),
    poisson = sampling_design() |>
      draw(n = 8, method = "pps_poisson", mos = size),
    srswr = sampling_design() |>
      stratify_by(h) |>
      draw(n = 4, method = "srswr"),
    multinomial = sampling_design() |>
      draw(n = 6, method = "pps_multinomial", mos = size)
  )
  checked <- character(0)
  for (name in names(samples)) {
    s <- execute(samples[[name]], frame, seed = 3)
    fay <- as_svrepdesign(s, type = "fay_gen_rep")
    expect_equal(
      genrep_total_vcov(fay),
      form_vcov(s),
      tolerance = 1e-10,
      info = name
    )
    checked <- c(checked, name)
  }
  expect_setequal(checked, names(samples))
})

test_that("a two-stage Sampford sample is exported with its exact first stage", {
  # The linearized joint route reads one stage only, so this export is the
  # route for the whole design. The form is checked by enumeration in
  # test-variance-multistage.R.
  sizes <- c(3, 6, 4.5, 7.5, 5, 4, 2, 2, 5, 3, 4, 4)
  frame <- data.frame(
    psu = rep(rep(1:6, each = 3), 2),
    h = rep(c("a", "b"), each = 18),
    size = rep(sizes, each = 3),
    y = (1:36) %% 7
  )
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_sampford", mos = size) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 2, frame_digest = "full")
  fay <- as_svrepdesign(s, type = "fay_gen_rep")
  expect_equal(genrep_total_vcov(fay), form_vcov(s), tolerance = 1e-10)
  expect_true(attr(fay, "samplyr_replication")$exact)
})

test_that("an emptied cluster keeps its zero total in the export", {
  # The fixture of the RWYB test, with its closed form.
  psu <- data.frame(psu = 1:6)
  hh <- data.frame(
    psu = rep(1:6, each = 3),
    id = 1:18,
    y = c(2, 3, 4, 10, 12, 14, 1, 1, 2, 30, 35, 40, 5, 6, 7, 8, 8, 9)
  )
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage() |>
    draw(frac = 0.3, method = "bernoulli", on_empty = "silent")
  s <- execute(design, psu, hh, seed = 1)
  first <- execute(design, psu, seed = 1, stages = 1)
  expect_gt(length(setdiff(first$psu, s$psu)), 0L)
  t <- vapply(first$psu, function(i) sum(s$y[s$psu == i]) / 0.3, 0)
  want <- 6^2 *
    (1 - 4 / 6) *
    stats::var(t) /
    4 +
    (6 / 4) * sum((1 - 0.3) * s$y^2 / 0.3^2)
  fay <- as_svrepdesign(s, type = "fay_gen_rep")
  expect_equal(genrep_total_vcov(fay)[1, 1], want, tolerance = 1e-10)
})

test_that("a second phase within phase 1's pool is exported as one phase", {
  # SRS of 10 from an SRS of 40 of 120 is an SRS of 10 from 120.
  frame <- data.frame(id = 1:120, y = (1:120) %% 7)
  phase1 <- sampling_design() |> draw(n = 40) |> execute(frame, seed = 1)
  phase2 <- sampling_design() |> draw(n = 10) |> execute(phase1, seed = 2)
  fay <- as_svrepdesign(phase2, type = "fay_gen_rep")
  expect_equal(
    genrep_total_vcov(fay)[1, 1],
    120^2 * (1 - 10 / 120) * stats::var(phase2$y) / 10
  )
})

test_that("a census is exported with zero variance", {
  frame <- data.frame(id = 1:5, y = c(1, 4, 2, 8, 5))
  s <- sampling_design() |> draw(n = 5) |> execute(frame, seed = 1)
  for (type in c("gen_boot", "fay_gen_rep")) {
    d <- as_svrepdesign(s, type = type)
    expect_equal(genrep_total_vcov(d)[1, 1], 0, info = type)
    expect_equal(attr(d, "samplyr_replication")$rank, 0L)
  }
})

test_that("a census has the number of replicates it was asked for", {
  skip_if_slow()
  skip_if_not_installed("svrep")
  frame <- data.frame(
    id = 1:12,
    g = rep(c("a", "b"), 6),
    x = c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8),
    y = c(2, 7, 1, 8, 2, 8, 1, 8, 2, 8, 4, 5)
  )
  censuses <- list(
    plain = sampling_design() |> draw(n = 12),
    stratified = sampling_design() |> stratify_by(g) |> draw(n = 6),
    certainty = sampling_design() |>
      draw(n = 12, method = "pps_brewer", mos = x, certainty_size = 1)
  )
  takes_count <- c(
    "gen_boot",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb"
  )
  checked <- character(0)
  for (name in names(censuses)) {
    s <- execute(censuses[[name]], frame, seed = 1)
    expect_identical(nrow(s), 12L)
    for (type in takes_count) {
      for (compress in c(TRUE, FALSE)) {
        d <- suppressWarnings(
          as_svrepdesign(
            s,
            type = type,
            replicates = 17,
            compress = compress
          ),
          classes = "samplyr_warning_rwyb_pps_approximation"
        )
        columns <- as.matrix(stats::weights(d, "analysis"))
        expect_identical(
          dim(columns),
          c(12L, 17L),
          label = paste(name, type, compress)
        )
        # Every column is the full-sample weights, so nothing varies.
        expect_equal(columns, matrix(s$.weight, 12L, 17L), ignore_attr = TRUE)
        expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, d))), 0)
      }
      checked <- c(checked, paste(name, type))
    }
    # Fay's replication is asked for no number and keeps two columns.
    fay <- as_svrepdesign(s, type = "fay_gen_rep")
    expect_identical(ncol(stats::weights(fay, "analysis")), 2L)
  }
  expect_setequal(
    checked,
    as.vector(outer(names(censuses), takes_count, paste))
  )
})

test_that("a census first phase has columns to match with its second phase", {
  skip_if_not_installed("svrep")
  frame <- data.frame(id = 1:40, x = (1:40) %% 9 + 1)
  frame$y <- 3 * frame$x + (1:40) %% 4
  phase1 <- sampling_design() |> draw(n = 40) |> execute(frame, seed = 1)
  phase2 <- sampling_design() |> draw(n = 12) |> execute(phase1, seed = 2)
  export <- function(s) {
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 60,
      variance_options = list(seed = 5)
    )
  }
  rep1 <- export(phase1)
  rep2 <- export(phase2)
  expect_identical(
    ncol(stats::weights(rep1, "analysis")),
    ncol(stats::weights(rep2, "analysis"))
  )
  calibrated <- svrep::calibrate_to_sample(
    rep2,
    rep1,
    ~x,
    control_col_matches = seq_len(60)
  )
  # The first phase is the population, so the total of x is known exactly.
  expect_equal(
    sum(stats::weights(calibrated, "sampling") * phase2$x),
    sum(frame$x)
  )
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~x, calibrated))), 0)
})

## The stochastic bootstrap (rung 3)

test_that("gen_boot is unbiased for the form within a band fixed in advance", {
  # One export of R = 2000 has relative standard error about
  # sqrt(2 / R) = 0.032. Over five seeds the mean error is held to four of
  # its standard errors, and each seed to five of its own.
  s <- two_stage_sample()
  target <- form_vcov(s)[1, 1]
  errors <- vapply(
    1:5,
    function(seed) {
      d <- withr::with_seed(
        seed,
        as_svrepdesign(s, type = "gen_boot", replicates = 2000)
      )
      genrep_total_vcov(d)[1, 1] / target - 1
    },
    numeric(1)
  )
  expect_lt(abs(mean(errors)), 4 * sqrt(2 / 2000) / sqrt(5))
  expect_true(all(abs(errors) < 5 * sqrt(2 / 2000)))
})

## Options and refusals

test_that("exact replicates refuse a rank above max_rank", {
  s <- two_stage_sample()
  expect_error(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      variance_options = list(max_rank = 5)
    ),
    class = "samplyr_error_variance_rank_limit"
  )
  expect_error(
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 40,
      variance_options = list(exact_vcov = TRUE, max_rank = 5)
    ),
    class = "samplyr_error_variance_rank_limit"
  )
  expect_no_error(as_svrepdesign(
    s,
    type = "fay_gen_rep",
    variance_options = list(max_rank = 6)
  ))
  # The stochastic bootstrap has no rank limit.
  expect_no_error(as_svrepdesign(
    s,
    type = "gen_boot",
    replicates = 20,
    variance_options = list(max_rank = 5)
  ))
})

test_that("variance_options are checked for each type", {
  s <- two_stage_sample()
  bad <- list(
    list(type = "gen_boot", options = list(unknown = 1)),
    list(type = "fay_gen_rep", options = list(exact_vcov = TRUE)),
    list(type = "gen_boot", options = list(psd = "nearest")),
    list(type = "gen_boot", options = list(tau = -1)),
    list(type = "gen_boot", options = list(max_rank = 0)),
    list(type = "gen_boot", options = list(exact_vcov = NA)),
    list(type = "gen_boot", options = list(1))
  )
  for (case in bad) {
    expect_error(
      as_svrepdesign(s, type = case$type, variance_options = case$options),
      class = "samplyr_error_variance_options"
    )
  }
  expect_error(
    as_svrepdesign(s, type = "bootstrap", variance_options = list()),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svrepdesign(s, type = "gen_boot", replicates = 1),
    class = "samplyr_error_survey_argument"
  )
})

test_that("samples the form does not describe yet are refused by class", {
  s <- two_stage_sample()
  expect_error(
    as_svrepdesign(s, type = "gen_boot", stages = 1),
    class = "samplyr_error_genrep_unsupported"
  )
  # A second phase of two stages that draws one row per cluster leaves the
  # variance within each cluster unestimated.
  clusters <- data.frame(cluster = rep(1:10, each = 3), id = 1:30, y = 1:30)
  phase1 <- sampling_design() |> draw(n = 20) |> execute(clusters, seed = 1)
  two_stage <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 3) |>
      add_stage() |>
      draw(n = n)
  }
  expect_error(
    as_svrepdesign(
      execute(two_stage(1), phase1, seed = 2),
      type = "fay_gen_rep"
    ),
    class = "samplyr_error_variance_singleton"
  )
  # With two rows per cluster it has its form, and a systematic stage has
  # none.
  expect_s3_class(
    as_svrepdesign(
      execute(two_stage(2), phase1, seed = 2),
      type = "fay_gen_rep"
    ),
    "svyrep.design"
  )
  systematic <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 3, method = "systematic") |>
    add_stage() |>
    draw(n = 2)
  expect_error(
    suppressWarnings(
      as_svrepdesign(
        execute(systematic, phase1, seed = 2),
        type = "fay_gen_rep"
      ),
      classes = c(
        "samplyr_warning_census",
        "samplyr_warning_systematic_variance"
      )
    ),
    class = "samplyr_error_genrep_unsupported"
  )
})

test_that("a systematic stage carries the systematic policy", {
  frame <- data.frame(id = 1:30, y = (1:30) %% 7)
  s <- sampling_design() |>
    draw(n = 6, method = "systematic") |>
    execute(frame, seed = 2)
  expect_warning(
    d <- as_svrepdesign(s, type = "fay_gen_rep"),
    class = "samplyr_warning_systematic_variance"
  )
  expect_identical(
    attr(d, "samplyr_systematic_variance")$approximation,
    "srswor"
  )
  expect_error(
    as_svrepdesign(s, type = "fay_gen_rep", systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )
  expect_no_warning(as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate"
  ))
})

test_that("the export records its replication and call", {
  s <- two_stage_sample()
  d <- withr::with_seed(
    1,
    as_svrepdesign(s, type = "gen_boot", replicates = 30)
  )
  rec <- attr(d, "samplyr_replication")
  expect_identical(rec$method, "gen_boot")
  expect_identical(rec$rank, 6L)
  expect_false(rec$exact)
  # survey's own type, so svrep and survey can rebuild the design.
  expect_identical(d$type, "other")
  expect_identical(
    deparse(d$call),
    "as_svrepdesign(x = x, type = \"gen_boot\", replicates = 30, mse = TRUE)"
  )
  expect_equal(ncol(stats::weights(d, "analysis")), 30L)
  # The scale follows the centering: tau^2 / R about the full-sample
  # estimate, tau^2 / (R - 1) about the replicate mean.
  tau <- rec$tau
  expect_equal(d$scale, tau^2 / 30)
  d_mean <- withr::with_seed(
    1,
    as_svrepdesign(s, type = "gen_boot", replicates = 30, mse = FALSE)
  )
  rec_mean <- attr(d_mean, "samplyr_replication")
  expect_equal(d_mean$scale, rec_mean$tau^2 / 29)
  expect_false(d_mean$mse)
})

## Two phases

twophase_frame <- function() {
  data.frame(
    id = 1:60,
    h = rep(c("a", "b", "c"), each = 20),
    g = rep(c("x", "y"), 30),
    size = rep(1:4, 15),
    y = (1:60) %% 7 + 1
  )
}

test_that("a two-phase sample with a PSD form is exported exactly", {
  # Unstratified SRS phase 1, phase 2 stratified by g: PSD, and survey's
  # two-phase estimator is the same form (route check).
  phase1 <- sampling_design() |>
    draw(n = 24) |>
    execute(twophase_frame(), seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 5) |>
    execute(phase1, seed = 2)
  fay <- expect_no_warning(as_svrepdesign(phase2, type = "fay_gen_rep"))
  expect_equal(
    genrep_total_vcov(fay, ~ y + size),
    genrep_total_vcov(as_svydesign(phase2), ~ y + size),
    tolerance = 1e-10
  )
})

test_that("an indefinite Horvitz-Thompson type two-phase form is projected", {
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 8) |>
    execute(twophase_frame(), seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 5) |>
    execute(phase1, seed = 2)
  expect_warning(
    d <- as_svrepdesign(
      phase2,
      type = "fay_gen_rep",
      variance_options = list(twophase = "ht")
    ),
    class = "samplyr_warning_psd_projected"
  )
  # Projection only raises a variance.
  expect_gt(
    genrep_total_vcov(d)[1, 1],
    genrep_total_vcov(as_svydesign(phase2))[1, 1]
  )
  expect_error(
    as_svrepdesign(
      phase2,
      type = "fay_gen_rep",
      variance_options = list(twophase = "ht", psd = "refuse")
    ),
    class = "samplyr_error_variance_indefinite"
  )
  # The pair form, the default, needs no projection on this sample.
  expect_no_warning(as_svrepdesign(
    phase2,
    type = "fay_gen_rep",
    variance_options = list(psd = "refuse")
  ))
})

test_that("a Poisson second phase is exported, which linearization refuses", {
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 8) |>
    execute(twophase_frame(), seed = 1)
  phase2 <- sampling_design() |>
    draw(n = 10, method = "pps_poisson", mos = size) |>
    execute(phase1, seed = 3)
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_poisson")
  fay <- as_svrepdesign(phase2, type = "fay_gen_rep")
  u <- phase2$.weight * phase2$y
  q <- 1 / phase2$.weight_1
  f <- 8 / 20
  first <- sum(vapply(
    c("a", "b", "c"),
    function(h) {
      uh <- u[phase2$h == h]
      (1 - f) * 8 / 7 * (sum(uh^2) - sum(uh)^2 / 8)
    },
    0
  ))
  expect_equal(genrep_total_vcov(fay)[1, 1], first + sum((1 - q) * f * u^2))
})

test_that("a sample of three phases is refused", {
  phase1 <- sampling_design() |>
    draw(n = 30) |>
    execute(twophase_frame(), seed = 1)
  phase2 <- sampling_design() |> draw(n = 15) |> execute(phase1, seed = 2)
  phase3 <- sampling_design() |> draw(n = 6) |> execute(phase2, seed = 3)
  expect_error(
    as_svrepdesign(phase3, type = "gen_boot"),
    class = "samplyr_error_survey_multiphase_unsupported"
  )
})
