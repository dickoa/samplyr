## Seeded generalized replicates and two-phase factors that continue phase 1

aligned_frame <- function() {
  withr::with_seed(1, {
    frame <- data.frame(
      id = 1:300,
      g = rep(c("a", "b", "c"), each = 100),
      size = stats::rgamma(300, 3),
      x = stats::rnorm(300, 10)
    )
    frame$y <- 2 * frame$x + stats::rnorm(300)
    frame
  })
}

aligned_export <- function(s, replicates = 400, ...) {
  suppressWarnings(
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = replicates,
      variance_options = list(exact_vcov = TRUE, ...)
    ),
    classes = "samplyr_warning_psd_projected"
  )
}

## The deviations of the replicate totals of z from the full-sample total,
## on the scale of the variance: their squares sum to the variance. The two
## exports can take different `tau`, so columns match on this scale.
replicate_deviations <- function(rep, z) {
  totals <- colSums(stats::weights(rep, "analysis") * z)
  sqrt(rep$scale) * (totals - sum(stats::weights(rep, "sampling") * z))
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
    stats::weights(
      as_svrepdesign(
        s,
        type = "gen_boot",
        replicates = 20,
        variance_options = list(seed = seed)
      ),
      "analysis"
    )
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
  expect_null(
    attr(
      as_svrepdesign(s, type = "gen_boot", replicates = 20),
      "samplyr_replication"
    )$phase1_aligned
  )
})

## T2. The two exports share their columns

test_that("seeded exports of the two phases have the covariance of the mapped phase-1 form", {
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  cases <- list(
    srs_srs = list(srs_design(60), srs_design(20), pool = NULL, center = TRUE),
    srs_stratified = list(
      srs_design(60),
      sampling_design() |> stratify_by(g) |> draw(n = 5),
      pool = "g",
      center = TRUE
    ),
    srs_bernoulli = list(
      srs_design(60),
      sampling_design() |> draw(frac = 0.4, method = "bernoulli"),
      pool = NULL,
      center = FALSE
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    s1 <- execute(case[[1]], frame, seed = 1)
    s2 <- execute(case[[2]], s1, seed = 2)
    rep1 <- aligned_export(s1, seed = 11)
    rep2 <- aligned_export(s2, seed = 11)
    expect_true(attr(rep2, "samplyr_replication")$phase1_aligned, info = name)
    d1 <- as.data.frame(s1)
    d2 <- as.data.frame(s2)
    u1 <- d1$.weight * d1$x
    u2 <- d2$.weight * d2$y
    # SRS of 60 from 300: (1 - f) n / (n - 1) (I - J / n) on u1. A phase-2
    # stratum of fixed size meets it with its values centered, plus its
    # mean on every phase-1 unit of the stratum, in the phase-2 fraction.
    # The second part is zero when the stratum is the whole first phase.
    centered1 <- u1 - mean(u1)
    hand <- if (case$center) {
      pool1 <- if (is_null(case$pool)) rep(1L, nrow(d1)) else d1[[case$pool]]
      pool2 <- pool1[d2$.phase1_row]
      mean2 <- tapply(u2, pool2, mean)
      share <- table(pool2) / table(pool1)[names(table(pool2))]
      spread <- (mean2 * share)[as.character(pool1)]
      sum(centered1[d2$.phase1_row] * (u2 - stats::ave(u2, pool2))) +
        sum(centered1 * spread)
    } else {
      sum(centered1[d2$.phase1_row] * u2)
    }
    hand <- (1 - 60 / 300) * 60 / 59 * hand
    expect_equal(replicate_cross(rep1, d1$x, rep2, d2$y), hand, info = name)
    # Another seed for one of them breaks the link.
    other <- aligned_export(s2, seed = 12)
    expect_false(
      isTRUE(all.equal(
        replicate_cross(rep1, d1$x, other, d2$y),
        hand,
        tolerance = 1e-3
      )),
      info = name
    )
  }
})

## The two-phase form, the phase-1 form and the map from phase-1 factors to
## phase-2 rows, dense. The map is written here from its definition: the
## phase-1 row of each phase-2 row, less the mean over the phase-2 rows of
## its stratum, plus the mean over the phase-1 rows of that stratum.
aligned_dense <- function(s1, s2, pool) {
  built <- build_twophase_variance_form(s2, psd = "refuse")
  input1 <- build_variance_input(s1)
  sigma1 <- variance_form_dense(build_variance_form(input1))
  row1 <- as.data.frame(s2)$.phase1_row
  pool1 <- as.character(input1$rows[[pool]])
  pool2 <- pool1[row1]
  map <- matrix(0, length(row1), nrow(sigma1))
  for (k in seq_along(row1)) {
    same2 <- row1[pool2 == pool2[k]]
    same1 <- which(pool1 == pool2[k])
    map[k, row1[k]] <- 1
    map[k, same2] <- map[k, same2] - 1 / length(same2)
    map[k, same1] <- map[k, same1] + 1 / length(same1)
  }
  two_phase <- variance_form_dense(built$form)
  conditional <- two_phase - map %*% sigma1 %*% t(map)
  values <- eigen(conditional, symmetric = TRUE)
  list(
    sigma1 = sigma1,
    map = map,
    two_phase = two_phase,
    weight1 = input1$weight,
    weight2 = built$weight,
    pool1 = pool1,
    pool2 = pool2,
    conditional_min = min(values$values),
    # The nearest semidefinite matrix: negative eigenvalues set to zero.
    projected = values$vectors %*%
      (pmax(values$values, 0) * t(values$vectors))
  )
}

replication_record <- function(rep) attr(rep, "samplyr_replication")

## Oracle, rung 1: a second phase that takes a fixed number of units in a
## stratum estimates the stratum's count as the first phase does, on every
## sample, when the first-phase weights are equal within it. The two
## replicate estimates must then deviate equally, column by column.
test_that("matched columns reproduce the first phase's stratum counts", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:240, g = rep(c("a", "b", "c"), c(60, 80, 100)))
  frame$g <- frame$g[withr::with_seed(2, sample(240))]
  designs <- list(
    two_strata = list(60, c(a = 8, b = 8, c = 8)),
    unequal_takes = list(90, c(a = 4, b = 9, c = 15))
  )
  checked <- character(0)
  for (name in names(designs)) {
    s1 <- execute(srs_design(designs[[name]][[1]]), frame, seed = 4)
    s2 <- execute(
      sampling_design() |> stratify_by(g) |> draw(n = designs[[name]][[2]]),
      s1,
      seed = 6
    )
    # The strata's first-phase counts vary, which is what is tested.
    expect_gt(length(unique(table(s1$g))), 1L)
    rep1 <- aligned_export(s1, replicates = 200, seed = 7)
    rep2 <- aligned_export(s2, replicates = 200, seed = 7)
    expect_true(attr(rep2, "samplyr_replication")$phase1_aligned)
    for (level in c("a", "b", "c")) {
      count1 <- replicate_deviations(rep1, s1$g == level)
      count2 <- replicate_deviations(rep2, s2$g == level)
      expect_equal(count2, count1, info = paste(name, level))
      expect_gt(sum(count1^2), 1)
      checked <- c(checked, paste(name, level))
    }
  }
  expect_setequal(
    checked,
    as.vector(outer(names(designs), c("a", "b", "c"), paste))
  )
})

## Oracle, rung 2: the cross-covariance from the dense forms and the map
## written in aligned_dense(). The first-phase weights are unequal, so a
## weighted mean in the map would give another value.
test_that("an unequal-probability first phase keeps the mapped covariance", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  first <- sampling_design() |>
    draw(n = 60, method = "pps_brewer", mos = size)
  second <- sampling_design() |> stratify_by(g) |> draw(n = 6)
  met <- c(aligned = 0L, flagged = 0L)
  for (seed in 1:6) {
    s1 <- execute(first, frame, seed = seed, frame_digest = "full")
    s2 <- execute(second, s1, seed = 100 + seed)
    dense <- aligned_dense(s1, s2, "g")
    semidefinite <- dense$conditional_min > -1e-10
    # Refused, the construction exists on the samples where the difference
    # is semidefinite, and on no other.
    refused <- replication_record(aligned_export(s2, seed = 11, psd = "refuse"))
    expect_identical(
      refused$phase1_aligned,
      semidefinite,
      label = paste("seed", seed)
    )
    # Projected, as by default, it exists on every sample, and the record
    # says where the projection changed something.
    rep2 <- aligned_export(s2, seed = 11)
    expect_true(replication_record(rep2)$phase1_aligned)
    expect_identical(
      replication_record(rep2)$phase1_projected,
      !semidefinite,
      label = paste("seed", seed)
    )
    kind <- if (semidefinite) "aligned" else "flagged"
    met[[kind]] <- met[[kind]] + 1L
    # The covariance with the first phase is the map's either way.
    rep1 <- aligned_export(s1, seed = 11)
    d1 <- as.data.frame(s1)
    d2 <- as.data.frame(s2)
    expect_gt(stats::sd(dense$weight1), 0)
    hand <- drop(
      t(dense$weight2 * d2$y) %*%
        dense$map %*%
        dense$sigma1 %*%
        (dense$weight1 * d1$x)
    )
    expect_equal(replicate_cross(rep1, d1$x, rep2, d2$y), hand)
    # A mean weighted by the first-phase weights gives another value.
    weighted <- dense$map
    for (k in seq_len(nrow(weighted))) {
      same1 <- which(dense$pool1 == dense$pool2[k])
      weighted[k, same1] <- weighted[k, same1] -
        1 / length(same1) +
        dense$weight1[same1] / sum(dense$weight1[same1])
    }
    other <- drop(
      t(dense$weight2 * d2$y) %*%
        weighted %*%
        dense$sigma1 %*%
        (dense$weight1 * d1$x)
    )
    expect_gt(abs(hand - other), 1e-3 * abs(hand))
  }
  # Both kinds of sample were met.
  expect_true(all(met > 0L))
})

## The two-phase form less the mapped phase-1 form can be indefinite. The
## independent part then follows `psd`: refused, the design is not aligned,
## and projected, it is, with a variance at or above the form's. The
## fixtures are checked to be such samples. Oracle, rung 2: the dense forms
## and the projection written in aligned_dense().
test_that("an indefinite part is projected or refused as psd says", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  frame$h <- rep(c("u", "v"), 150)
  second <- sampling_design() |> stratify_by(h) |> draw(n = 10)
  firsts <- list(
    stratified_across = sampling_design() |> stratify_by(g) |> draw(n = 20),
    poisson = sampling_design() |>
      draw(n = 60, method = "pps_poisson", mos = size)
  )
  variance <- function(rep) {
    as.numeric(stats::vcov(survey::svytotal(~y, rep)))
  }
  for (name in names(firsts)) {
    s1 <- execute(firsts[[name]], frame, seed = 1)
    s2 <- execute(second, s1, seed = 2)
    dense <- aligned_dense(s1, s2, "h")
    expect_lt(dense$conditional_min, -1e-6, label = name)
    d1 <- as.data.frame(s1)
    d2 <- as.data.frame(s2)
    u2 <- dense$weight2 * d2$y
    form <- drop(t(u2) %*% dense$two_phase %*% u2)
    unseeded <- as_svrepdesign(
      s2,
      type = "gen_boot",
      replicates = 300,
      variance_options = list(exact_vcov = TRUE)
    )
    # Without a seed nothing is matched and nothing is projected.
    expect_equal(variance(unseeded), form, info = name)
    expect_no_warning(as_svrepdesign(
      s2,
      type = "gen_boot",
      replicates = 300,
      variance_options = list(exact_vcov = TRUE)
    ))

    refused <- aligned_export(s2, replicates = 300, seed = 3, psd = "refuse")
    expect_false(replication_record(refused)$phase1_aligned, info = name)
    expect_null(replication_record(refused)$phase1_projected)
    expect_equal(variance(refused), form, info = name)

    expect_warning(
      as_svrepdesign(
        s2,
        type = "gen_boot",
        replicates = 300,
        variance_options = list(exact_vcov = TRUE, seed = 3)
      ),
      class = "samplyr_warning_psd_projected"
    )
    projected <- aligned_export(s2, replicates = 300, seed = 3)
    expect_true(replication_record(projected)$phase1_aligned, info = name)
    expect_true(replication_record(projected)$phase1_projected, info = name)
    mapped <- dense$map %*% dense$sigma1 %*% t(dense$map)
    by_hand <- drop(t(u2) %*% (mapped + dense$projected) %*% u2)
    expect_equal(variance(projected), by_hand, info = name)
    expect_gt(by_hand, form)
    # The covariance with the first phase is the map's, projected or not.
    rep1 <- aligned_export(s1, replicates = 300, seed = 3)
    expect_equal(
      replicate_cross(rep1, d1$x, projected, d2$y),
      drop(t(u2) %*% dense$map %*% dense$sigma1 %*% (dense$weight1 * d1$x)),
      info = name
    )
  }
})

test_that("a seed does not change the variance of a two-phase total", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- withr::with_seed(1, {
    f <- data.frame(
      id = 1:600,
      ea = rep(1:60, each = 10),
      g = rep(c("a", "b", "c"), each = 200),
      x = stats::rnorm(600, 10)
    )
    f$y <- 2 * f$x + stats::rnorm(600) + f$ea / 10
    f
  })
  cases <- list(
    srs = list(srs_design(120), srs_design(40)),
    stratified = list(
      sampling_design() |> stratify_by(g) |> draw(n = 40),
      sampling_design() |> stratify_by(g) |> draw(n = 10)
    ),
    random_counts = list(
      srs_design(120),
      sampling_design() |> stratify_by(g) |> draw(n = 10)
    ),
    within_clusters = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 12) |>
        add_stage() |>
        draw(n = 6),
      sampling_design() |> stratify_by(ea) |> draw(n = 3)
    )
  )
  variance <- function(s, ...) {
    as.numeric(stats::vcov(survey::svytotal(
      ~y,
      aligned_export(s, replicates = 900, ...)
    )))
  }
  for (name in names(cases)) {
    s1 <- execute(cases[[name]][[1]], frame, seed = 1)
    s2 <- execute(cases[[name]][[2]], s1, seed = 2)
    expect_equal(variance(s2, seed = 1), variance(s2), info = name)
    expect_true(
      attr(
        aligned_export(s2, replicates = 900, seed = 1),
        "samplyr_replication"
      )$phase1_aligned,
      info = name
    )
  }
})

test_that("a second phase without the construction is flagged, not aligned", {
  skip_if_slow()
  # `phase1_aligned`, and `phase1_projected` beside it.
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  flag <- function(p1, p2, type = "gen_boot", ...) {
    s1 <- execute(p1, frame, seed = 1, frame_digest = "full")
    s2 <- execute(p2, s1, seed = 2, frame_digest = "full")
    rep <- suppressWarnings(
      as_svrepdesign(
        s2,
        type = type,
        variance_options = list(...)
      ),
      classes = "samplyr_warning_psd_projected"
    )
    record <- attr(rep, "samplyr_replication")
    c(record$phase1_aligned, isTRUE(record$phase1_projected))
  }
  sampford <- sampling_design() |>
    draw(n = 60, method = "pps_sampford", mos = size)
  brewer <- sampling_design() |>
    draw(n = 20, method = "pps_brewer", mos = size)
  # The Horvitz-Thompson type form is indefinite on this sample, so the
  # form and the part added to the first phase's factors are projected.
  # The pair form is not, and needs no projection.
  expect_identical(
    flag(sampford, srs_design(20), seed = 1, twophase = "ht"),
    c(TRUE, TRUE)
  )
  expect_identical(flag(sampford, srs_design(20), seed = 1), c(TRUE, FALSE))
  # A second phase with unequal probabilities of fixed size has none.
  expect_identical(flag(srs_design(60), brewer, seed = 1), c(FALSE, FALSE))
  expect_identical(
    flag(
      sampford,
      sampling_design() |> draw(n = 20, method = "pps_poisson", mos = size),
      seed = 1
    ),
    c(TRUE, FALSE)
  )
  # A second phase across the first phase's strata whose Horvitz-Thompson
  # type form is indefinite on this sample is projected, and so is the
  # part added. The pair form needs neither.
  across <- function(seed, ...) {
    s1 <- execute(
      sampling_design() |> stratify_by(g) |> draw(n = 40),
      frame,
      seed = 1
    )
    s2 <- execute(srs_design(30), s1, seed = 2)
    expect_error(
      as_svrepdesign(
        s2,
        type = "gen_boot",
        variance_options = list(psd = "refuse", twophase = "ht")
      ),
      class = "samplyr_error_variance_indefinite"
    )
    record <- attr(
      suppressWarnings(
        as_svrepdesign(
          s2,
          type = "gen_boot",
          variance_options = list(seed = seed, ...)
        ),
        classes = "samplyr_warning_psd_projected"
      ),
      "samplyr_replication"
    )
    c(record$phase1_aligned, isTRUE(record$phase1_projected))
  }
  expect_identical(across(1, twophase = "ht"), c(TRUE, TRUE))
  expect_identical(across(1), c(TRUE, FALSE))
  # Fay's replication is deterministic for one form and never continues.
  expect_identical(
    flag(
      sampling_design() |> stratify_by(g) |> draw(n = 20),
      srs_design(24),
      type = "fay_gen_rep"
    ),
    c(FALSE, FALSE)
  )
  # Exact replicates below the nested rank keep the variance, unaligned.
  s1 <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 20),
    frame,
    seed = 1
  )
  s2 <- execute(srs_design(24), s1, seed = 2)
  few <- aligned_export(s2, replicates = 40, seed = 1)
  many <- aligned_export(s2, replicates = 400, seed = 1)
  expect_false(attr(few, "samplyr_replication")$phase1_aligned)
  expect_true(attr(many, "samplyr_replication")$phase1_aligned)
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, few))),
    as.numeric(stats::vcov(survey::svytotal(~y, many)))
  )
})

## T3. Calibration on the first phase

test_that("svrep calibrates the second phase on the first with matched columns", {
  skip_if_slow()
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
  calibrated <- svrep::calibrate_to_sample(
    rep2,
    rep1,
    ~x,
    control_col_matches = seq_len(500)
  )
  d1 <- as.data.frame(s1)
  d2 <- as.data.frame(s2)
  fit <- stats::lm(y ~ x, d2)
  # The regression estimator's variance: the slope's part from the whole
  # first phase, and the residuals as an SRS of 75 from the population.
  hand <- n_pop^2 *
    (1 - 300 / n_pop) *
    stats::coef(fit)[["x"]]^2 *
    stats::var(d1$x) /
    300 +
    n_pop^2 * (1 / 75 - 1 / n_pop) * stats::var(stats::residuals(fit))
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, calibrated))),
    hand,
    tolerance = 0.01
  )
  expect_equal(
    sum(stats::weights(calibrated, "sampling") * d2$x),
    sum(d1$.weight * d1$x)
  )
  # The plain total keeps the double-expansion variance, far above it.
  expect_gt(as.numeric(stats::vcov(survey::svytotal(~y, rep2))), 3 * hand)
})

## Oracle, rung 1: the second phase already reproduces the first phase's
## stratum counts, so calibrating it on them changes no weight in any
## replicate, and the variance stays the two-phase form's.
test_that("calibrating on the stratum counts of the first phase changes nothing", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- aligned_frame()
  s1 <- execute(srs_design(90), frame, seed = 1)
  s2 <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 8),
    s1,
    seed = 2
  )
  rep1 <- aligned_export(s1, replicates = 300, seed = 3)
  rep2 <- aligned_export(s2, replicates = 300, seed = 3)
  calibrated <- svrep::calibrate_to_sample(
    rep2,
    rep1,
    ~ 0 + g,
    control_col_matches = seq_len(300)
  )
  expect_equal(
    as.matrix(stats::weights(calibrated, "analysis")),
    as.matrix(stats::weights(rep2, "analysis")),
    ignore_attr = TRUE
  )
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, calibrated))),
    as.numeric(stats::vcov(survey::svytotal(~y, rep2)))
  )
})

test_that("svrep rebuilds the replicate design of every type", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- withr::with_seed(1, {
    f <- data.frame(
      id = 1:400,
      g = rep(c("a", "b"), each = 200),
      ea = rep(1:40, each = 10),
      x = stats::rnorm(400, 10)
    )
    f$y <- f$x + stats::rnorm(400)
    f
  })
  samples <- list(
    stratified = sampling_design() |>
      stratify_by(g) |>
      draw(n = 20) |>
      execute(frame, seed = 1),
    # Every unit taken, so the replicates have no variance.
    census = sampling_design() |> draw(n = 400) |> execute(frame, seed = 1),
    two_stage = sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 10) |>
      add_stage() |>
      draw(n = 4) |>
      execute(frame, seed = 1)
  )
  types <- c(
    "auto",
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "gen_boot",
    "fay_gen_rep"
  )
  calibrated <- character(0)
  for (name in names(samples)) {
    for (type in types) {
      design <- tryCatch(
        suppressWarnings(
          as_svrepdesign(samples[[name]], type = type),
          classes = c(
            "samplyr_warning_replicate_first_stage_fpc",
            "samplyr_warning_replicate_wr_first_stage",
            "simpleWarning"
          )
        ),
        samplyr_error = function(e) NULL
      )
      if (is_null(design)) {
        next
      }
      columns <- ncol(stats::weights(design, "analysis"))
      control <- as_svrepdesign(
        samples$stratified,
        type = "bootstrap",
        replicates = columns
      )
      result <- suppressWarnings(
        svrep::calibrate_to_sample(
          design,
          control,
          ~x,
          control_col_matches = seq_len(columns)
        ),
        classes = "simpleWarning"
      )
      expect_s3_class(result, "svyrep.design")
      calibrated <- c(calibrated, paste(name, type))
    }
  }
  # Each type is met on at least one sample, the generalized ones on all.
  expect_setequal(unique(sub(".* ", "", calibrated)), types)
  expect_true(all(
    c(outer(names(samples), c("gen_boot", "fay_gen_rep"), paste)) %in%
      calibrated
  ))
})

## T4. The order of the rows

## A reordering does not change a sample (`dplyr_row_slice()` keeps it
## unmodified), so it must change no column. The factors were assigned to
## units in row order, so a first phase sorted before its own export lost
## its match with the second: the variance of a difference that is zero on
## every sample went from 1e-28 to 92.

test_that("reordering either phase leaves the columns matched", {
  skip_if_not_installed("survey")
  # Phase 2 is stratified by group and y marks group B, so the phase-2 total
  # of y is the phase-1 estimate of B's count: the two totals are equal on
  # every sample, and so are the deviations of matched columns.
  frame <- data.frame(
    id = 1:120,
    group = rep(c("A", "B"), each = 60),
    y = rep(c(0, 1), each = 60)
  )
  s1 <- execute(srs_design(48), frame, seed = 4)
  design2 <- sampling_design() |> stratify_by(group) |> draw(n = 10)
  s2 <- execute(design2, s1, seed = 6)
  reversed <- function(s) s[rev(seq_len(nrow(s))), ]
  deviations <- function(s) {
    rep <- aligned_export(s, replicates = 100, seed = 7)
    expect_identical(rep$variables$.sample_id, sort(s$.sample_id))
    list(
      d = replicate_deviations(rep, rep$variables$y),
      aligned = replication_record(rep)$phase1_aligned
    )
  }
  cases <- list(
    as_drawn = list(s1, s2),
    phase1_reversed = list(reversed(s1), s2),
    phase1_sorted = list(dplyr::arrange(s1, dplyr::desc(id)), s2),
    phase2_reversed = list(s1, reversed(s2)),
    drawn_from_reversed = list(s1, execute(design2, reversed(s1), seed = 6))
  )
  checked <- character(0)
  for (label in names(cases)) {
    d1 <- deviations(cases[[label]][[1]])$d
    second <- deviations(cases[[label]][[2]])
    expect_true(second$aligned, info = label)
    expect_gt(sum(d1^2), 1)
    expect_lt(sum((d1 - second$d)^2), 1e-12 * sum(d1^2))
    checked <- c(checked, label)
  }
  expect_setequal(checked, names(cases))
})

test_that("a reordered sample has the same generalized replicates", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- aligned_frame()
  frame$cluster <- rep(1:60, each = 5)
  designs <- list(
    srs = srs_design(40),
    two_stage = sampling_design() |>
      add_stage() |>
      stratify_by(g) |>
      cluster_by(cluster) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 2),
    brewer = sampling_design() |>
      draw(n = 30, method = "pps_brewer", mos = size),
    cube = sampling_design() |>
      draw(n = 30, method = "cube", mos = size, aux = x),
    cube_wr = sampling_design() |>
      draw(n = 30, method = "cube_wr", mos = size, aux = x),
    chromy = sampling_design() |>
      draw(n = 30, method = "pps_chromy", mos = size)
  )
  samples <- lapply(designs, function(d) {
    execute(d, frame, seed = 3, frame_digest = "full")
  })
  samples$twophase <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 10),
    samples$srs,
    seed = 5
  )
  exports <- function(s) {
    list(
      boot = aligned_export(s, replicates = 50, seed = 9),
      fay = as_svrepdesign(s, type = "fay_gen_rep")
    )
  }
  checked <- character(0)
  for (label in names(samples)) {
    s <- samples[[label]]
    shuffled <- withr::with_seed(2, s[sample(nrow(s)), ])
    expect_true(is.unsorted(shuffled$.sample_id))
    a <- exports(s)
    b <- exports(shuffled)
    for (type in names(a)) {
      expect_identical(
        b[[type]]$variables,
        a[[type]]$variables,
        info = paste(label, type)
      )
      expect_identical(
        stats::weights(b[[type]], "analysis"),
        stats::weights(a[[type]], "analysis"),
        info = paste(label, type)
      )
    }
    checked <- c(checked, label)
  }
  expect_setequal(checked, c(names(designs), "twophase"))
})
