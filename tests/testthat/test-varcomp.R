# varcomp.tbl_sample: design-based variance components from an
# executed sample.

varcomp_frame <- function(
  n_clusters = 24,
  per = 5,
  seed = 99,
  sd_cluster = 0.4
) {
  withr::with_seed(seed, {
    sizes <- rep(c(80, 120, 160, 200), length.out = n_clusters)
    data.frame(
      cl = rep(sprintf("c%02d", seq_len(n_clusters)), each = per),
      size = rep(sizes, each = per),
      y = rnorm(n_clusters * per) +
        rep(rnorm(n_clusters, sd = sd_cluster), each = per)
    )
  })
}

two_stage_pps <- function(frame, seed = 11, n = 8, take = 3) {
  sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = n, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = take) |>
    execute(frame, seed = seed)
}

test_that("varcomp matches the manual svyplan recipe on 2-stage PPS", {
  frame <- varcomp_frame()
  s <- two_stage_pps(frame)
  vc <- varcomp(s, ~y)
  expect_s3_class(vc, "svyplan_varcomp")
  expect_identical(
    names(as.data.frame(vc)),
    c(
      "stages",
      "between_relvar",
      "within_relvar",
      "icc",
      "var_ratio",
      "unit_relvar"
    )
  )

  pi1 <- 1 / s$.weight_1
  first <- !duplicated(s$cl)
  share <- pi1[first] / sum(pi1[first])
  manual <- svyplan::varcomp(
    s$y,
    stage_id = list(s$cl),
    prob = share[match(s$cl, s$cl[first])],
    weights = s$.weight_2
  )
  expect_equal(vc$between_relvar, manual$between_relvar, tolerance = 1e-12)
  expect_equal(vc$within_relvar, manual$within_relvar, tolerance = 1e-12)
  expect_equal(vc$icc, manual$icc, tolerance = 1e-12)
  expect_equal(vc$k, manual$k, tolerance = 1e-12)
})

test_that("a self-weighting sample that selects every element recovers the frame components", {
  frame <- varcomp_frame()
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(frac = 1) |>
    execute(frame, seed = 5)
  expect_true(all(s$.weight == 1))
  vc <- varcomp(s, ~y)
  vc_frame <- svyplan::varcomp(frame$y, stage_id = list(frame$cl))
  expect_equal(vc$between_relvar, vc_frame$between_relvar, tolerance = 1e-12)
  expect_equal(vc$icc, vc_frame$icc, tolerance = 1e-12)
})

test_that("mean icc over replicates tracks the population icc", {
  skip_if_slow()
  # 20 clusters of 5 from 60 of 10: every replicate identifies the between
  # component, so no estimate is floored at zero and svyplan is silent.
  frame <- varcomp_frame(n_clusters = 60, per = 10, sd_cluster = 0.7)
  truth <- svyplan::varcomp(frame$y, stage_id = list(frame$cl))$icc
  expect_no_warning(
    icc <- vapply(
      seq_len(200),
      function(r) {
        s <- two_stage_pps(frame, seed = 1000 + r, n = 20, take = 5)
        varcomp(s, ~y)$icc
      },
      numeric(1)
    )
  )
  mc_se <- stats::sd(icc) / sqrt(length(icc))
  expect_lt(abs(mean(icc) - truth), 3 * mc_se)
})

test_that("an SRS first stage uses the prob = NULL route", {
  frame <- varcomp_frame()
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 21)
  vc <- varcomp(s, ~y)
  manual <- svyplan::varcomp(
    s$y,
    stage_id = list(s$cl),
    weights = s$.weight_2
  )
  expect_equal(vc$between_relvar, manual$between_relvar, tolerance = 1e-12)
  expect_equal(vc$icc, manual$icc, tolerance = 1e-12)
})

test_that("the estimator is passed to svyplan and changes the components", {
  # Clusters of 4 to 14 rows drawn with equal probabilities, where the expansion
  # and ratio components differ.
  sizes <- rep(c(4, 6, 9, 14), 6)
  frame <- withr::with_seed(
    5,
    data.frame(
      cl = rep(sprintf("c%02d", seq_along(sizes)), sizes),
      y = rnorm(sum(sizes)) + rep(rnorm(length(sizes), sd = 0.5), sizes)
    )
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 10) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 2)
  expect_gt(length(unique(s$.weight_2)), 1L)
  manual <- function(estimator) {
    quiet_unidentified(svyplan::varcomp(
      s$y,
      stage_id = list(s$cl),
      weights = s$.weight_2,
      estimator = estimator
    ))
  }
  expansion <- quiet_unidentified(varcomp(s, ~y, estimator = "expansion"))
  expect_equal(
    expansion$between_relvar,
    manual("expansion")$between_relvar,
    tolerance = 1e-12
  )
  # The default describes a mean or a proportion.
  ratio <- quiet_unidentified(varcomp(s, ~y))
  named <- quiet_unidentified(varcomp(s, ~y, estimator = "ratio"))
  expect_equal(named$between_relvar, ratio$between_relvar)
  expect_equal(
    ratio$between_relvar,
    manual("ratio")$between_relvar,
    tolerance = 1e-12
  )
  expect_equal(ratio$icc, manual("ratio")$icc, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(
    ratio$between_relvar,
    expansion$between_relvar
  )))

  expect_error(
    varcomp(s, ~y, estimator = "anova"),
    class = "samplyr_error_varcomp_argument"
  )
  err <- expect_error(
    varcomp(s, ~y, estimat = "ratio"),
    class = "samplyr_error_unknown_argument"
  )
  expect_match(conditionMessage(err), "estimator", fixed = TRUE)
})

test_that("3-stage decomposition uses both cluster keys and stage 2-3 weights", {
  frame <- withr::with_seed(31, {
    data.frame(
      dist = rep(sprintf("d%d", 1:6), each = 20),
      vil = rep(sprintf("v%02d", 1:24), each = 5),
      dsize = rep(c(300, 500, 700, 400, 600, 800), each = 20),
      y = rnorm(120)
    )
  })
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(dist) |>
    draw(n = 4, method = "pps_brewer", mos = dsize) |>
    add_stage() |>
    cluster_by(vil) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 41)
  vc <- quiet_unidentified(varcomp(s, ~y))
  expect_identical(vc$stages, 3L)

  pi1 <- 1 / s$.weight_1
  first <- !duplicated(s$dist)
  share <- pi1[first] / sum(pi1[first])
  vil_key <- paste(s$dist, s$vil, sep = "/")
  # svyplan's contract for three stages: the stage-2 and stage-3 weights as
  # a list of two vectors, which its element-stage correction uses separately.
  manual <- quiet_unidentified(svyplan::varcomp(
    s$y,
    stage_id = list(s$dist, vil_key),
    prob = share[match(s$dist, s$dist[first])],
    weights = list(s$.weight_2, s$.weight_3)
  ))
  expect_equal(vc$between_relvar, manual$between_relvar, tolerance = 1e-12)
  expect_equal(vc$within_relvar, manual$within_relvar, tolerance = 1e-12)
  expect_equal(vc$icc, manual$icc, tolerance = 1e-12)

  # Take-all villages below them: the element stage has weight one.
  whole <- sampling_design() |>
    add_stage() |>
    cluster_by(dist) |>
    draw(n = 4, method = "pps_brewer", mos = dsize) |>
    add_stage() |>
    cluster_by(vil) |>
    draw(n = 2) |>
    execute(frame, seed = 41)
  vil_key <- paste(whole$dist, whole$vil, sep = "/")
  pi1 <- 1 / whole$.weight_1
  first <- !duplicated(whole$dist)
  share <- pi1[first] / sum(pi1[first])
  manual <- svyplan::varcomp(
    whole$y,
    stage_id = list(whole$dist, vil_key),
    prob = share[match(whole$dist, whole$dist[first])],
    weights = list(whole$.weight_2, rep(1, nrow(whole)))
  )
  expect_equal(
    varcomp(whole, ~y)$within_relvar,
    manual$within_relvar,
    tolerance = 1e-12
  )
})

test_that("stage-1 design strata give per-stratum components with per-stratum shares", {
  frame <- withr::with_seed(51, {
    data.frame(
      region = rep(c("N", "S"), each = 60),
      cl = rep(sprintf("c%02d", 1:24), each = 5),
      size = rep(rep(c(90, 140, 190), 8), each = 5),
      y = rnorm(120)
    )
  })
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(cl) |>
    draw(n = 4, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 61)
  vc <- quiet_unidentified(varcomp(s, ~y))
  expect_s3_class(vc, "svyplan_varcomp")
  tab <- as.data.frame(vc)
  expect_identical(nrow(tab), 2L)

  for (r in c("N", "S")) {
    rows <- s$region == r
    pi1 <- 1 / s$.weight_1[rows]
    first <- !duplicated(s$cl[rows])
    share <- pi1[first] / sum(pi1[first])
    manual <- quiet_unidentified(svyplan::varcomp(
      s$y[rows],
      stage_id = list(s$cl[rows]),
      prob = share[match(s$cl[rows], s$cl[rows][first])],
      weights = s$.weight_2[rows]
    ))
    expect_equal(
      tab$icc_1[tab$stratum == r],
      manual$icc,
      tolerance = 1e-12
    )
  }
})

test_that("user strata split the components when the design has none", {
  frame <- varcomp_frame()
  frame$zone <- rep(c("a", "b"), each = 60)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 12) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 71)
  vc <- quiet_unidentified(varcomp(s, ~y, strata = ~zone))
  expect_identical(nrow(as.data.frame(vc)), 2L)
})

test_that("design strata with a strata argument are rejected", {
  frame <- withr::with_seed(81, {
    data.frame(
      region = rep(c("N", "S"), each = 60),
      cl = rep(sprintf("c%02d", 1:24), each = 5),
      zone = rep(c("a", "b"), 60),
      y = rnorm(120)
    )
  })
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(cl) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 82)
  expect_error(
    varcomp(s, ~y, strata = ~zone),
    class = "samplyr_error_varcomp_strata"
  )
})

test_that("strata across first-stage clusters are an error", {
  frame <- varcomp_frame()
  frame$zone <- rep(c("a", "b"), length.out = nrow(frame))
  first <- list(
    srs = function(d) draw(d, n = 12),
    pps = function(d) draw(d, n = 12, method = "pps_brewer", mos = size)
  )
  for (draw_first in first) {
    s <- sampling_design() |>
      add_stage() |>
      cluster_by(cl) |>
      draw_first() |>
      add_stage() |>
      draw(n = 4) |>
      execute(frame, seed = 3)
    expect_error(
      varcomp(s, ~y, strata = ~zone),
      "constant within each first-stage cluster",
      class = "samplyr_error_varcomp_strata"
    )
    # Strata of whole clusters are accepted.
    s$half <- s$cl %in% sort(unique(s$cl))[1:6]
    expect_no_warning(
      expect_s3_class(varcomp(s, ~y, strata = ~half), "svyplan_varcomp")
    )
  }
})

test_that("certainty PSUs are rejected with a precise message", {
  frame <- varcomp_frame()
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8, method = "pps_brewer", mos = size, certainty_size = 195) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 91)
  expect_true(any(s$.certainty_1))
  expect_error(varcomp(s, ~y), class = "samplyr_error_varcomp_certainty")
})

test_that("capped PPS certainty is rejected like explicit certainty", {
  frame <- varcomp_frame(n_clusters = 12)
  frame$size <- rep(c(1000, rep(1, 11)), each = 5)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 4, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 92)

  # c01 is capped at probability one by the PPS calculation, with no threshold.
  dominant <- s$cl == "c01"
  expect_true(any(dominant))
  expect_true(all(s$.certainty_1[dominant]))
  expect_identical(unique(s$.weight_1[dominant]), 1)
  expect_error(
    varcomp(s, ~y),
    class = "samplyr_error_varcomp_certainty"
  )
})

test_that("a probability just below one is not certainty", {
  # pi = 1 - 7.45e-9 is a probability PSU, since certainty is an exactness test.
  tol <- sqrt(.Machine$double.eps)
  target_pi <- 1 - tol / 2
  n_clusters <- 24L
  n_target <- 8L
  dominant_mos <- target_pi * (n_clusters - 1) / (n_target - target_pi)
  frame <- varcomp_frame(n_clusters = n_clusters)
  frame$size <- rep(c(dominant_mos, rep(1, n_clusters - 1)), each = 5)
  frame$u <- rep(
    c(0.5, seq(0.01, 0.99, length.out = n_clusters - 1)),
    each = 5
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = n_target, method = "pps_poisson", mos = size, prn = u) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 93, frame_digest = "none")

  dominant_weight <- unique(s$.weight_1[s$cl == "c01"])
  expect_length(dominant_weight, 1L)
  expect_lte(abs(dominant_weight - 1), tol)
  expect_gt(abs(dominant_weight - 1), 0)

  expect_false(any(s$.certainty_1))
  components <- varcomp(s, ~y)
  expect_true(all(is.finite(unlist(components[c(
    "between_relvar",
    "within_relvar",
    "icc"
  )]))))
  expect_gt(components$between_relvar, 0)
})

test_that("modified, two-phase and unclustered samples are rejected", {
  frame <- varcomp_frame()
  s <- two_stage_pps(frame)

  filtered <- s[s$cl != s$cl[1], ]
  expect_error(
    varcomp(filtered, ~y),
    "varcomp",
    class = "samplyr_error_modified_sample"
  )

  phase1 <- sampling_design() |> draw(n = 60) |> execute(frame, seed = 3)
  phase2 <- sampling_design() |> draw(n = 20) |> execute(phase1, seed = 4)
  expect_error(
    varcomp(phase2, ~y),
    class = "samplyr_error_varcomp_twophase"
  )

  flat <- sampling_design() |> draw(n = 30) |> execute(frame, seed = 6)
  expect_error(
    varcomp(flat, ~y),
    class = "samplyr_error_varcomp_unclustered"
  )

  expect_error(
    varcomp(s, "y"),
    "one-sided formula",
    class = "samplyr_error_varcomp_formula"
  )
  expect_error(varcomp(s, ~nope), class = "samplyr_error_varcomp_formula")
})

test_that("a third clustered stage is rejected, and a second is accepted", {
  frame <- withr::with_seed(77, {
    data.frame(
      prov = rep(sprintf("p%d", 1:6), each = 40),
      dist = rep(sprintf("d%02d", 1:12), each = 20),
      vil = rep(sprintf("v%02d", 1:24), each = 10),
      y = rnorm(240)
    )
  })

  # The limit counts clustered stages, not stages.
  accepted <- sampling_design() |>
    add_stage() |>
    cluster_by(prov) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(dist) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 4) |>
    execute(frame, seed = 7)
  expect_identical(quiet_unidentified(varcomp(accepted, ~y))$stages, 3L)

  refused <- sampling_design() |>
    add_stage() |>
    cluster_by(prov) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(dist) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(vil) |>
    draw(n = 2) |>
    execute(frame, seed = 7)

  refusal <- expect_error(
    varcomp(refused, ~y),
    class = "samplyr_error_varcomp_stages"
  )
  expect_match(
    conditionMessage(refusal),
    "The sample has 3 such stages",
    fixed = TRUE
  )
})

test_that("a WR first stage keys PSUs by draw, not by cluster", {
  frame <- varcomp_frame()
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8, method = "pps_multinomial", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 101)
  expect_lt(length(unique(s$cl)), 8L)

  vc <- varcomp(s, ~y)

  pi1 <- 1 / s$.weight_1
  first <- !duplicated(s$.draw_1)
  share <- pi1[first] / sum(pi1[first])
  manual <- svyplan::varcomp(
    s$y,
    stage_id = list(s$.draw_1),
    prob = share[match(s$.draw_1, s$.draw_1[first])],
    weights = s$.weight_2
  )
  expect_equal(vc$between_relvar, manual$between_relvar, tolerance = 1e-12)
  expect_equal(vc$icc, manual$icc, tolerance = 1e-12)

  merged <- svyplan::varcomp(
    s$y,
    stage_id = list(s$cl),
    prob = tapply(pi1, s$cl, unique) / sum(tapply(pi1, s$cl, unique)),
    weights = s$.weight_2
  )
  expect_false(isTRUE(all.equal(vc$icc, merged$icc)))
})

test_that("a stratified WR first stage qualifies draw keys by stratum", {
  # .draw_1 restarts in each stratum pool.
  frame <- withr::with_seed(3, {
    data.frame(
      region = rep(c("N", "S"), each = 60),
      cl = rep(sprintf("c%02d", 1:24), each = 5),
      size = rep(rep(c(90, 140, 190), 8), each = 5),
      y = rnorm(120)
    )
  })
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(cl) |>
    draw(n = 4, method = "pps_multinomial", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 8)
  expect_true(any(table(s$region, s$.draw_1) > 0))

  vc <- quiet_unidentified(varcomp(s, ~y))
  tab <- as.data.frame(vc)
  expect_identical(nrow(tab), 2L)

  for (r in c("N", "S")) {
    rows <- s$region == r
    pi1 <- 1 / s$.weight_1[rows]
    first <- !duplicated(s$.draw_1[rows])
    share <- pi1[first] / sum(pi1[first])
    manual <- quiet_unidentified(svyplan::varcomp(
      s$y[rows],
      stage_id = list(s$.draw_1[rows]),
      prob = share[match(s$.draw_1[rows], s$.draw_1[rows][first])],
      weights = s$.weight_2[rows]
    ))
    expect_equal(
      tab$icc_1[tab$stratum == r],
      manual$icc,
      tolerance = 1e-12
    )
  }
})

## Formulas are evaluated on the sample

test_that("an outcome expression is the outcome analyzed", {
  frame <- varcomp_frame()
  frame$y <- exp(frame$y)
  s <- two_stage_pps(frame)
  s$log_y <- log(s$y)
  expect_equal(
    as.data.frame(varcomp(s, ~ log(y))),
    as.data.frame(varcomp(s, ~log_y))
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(varcomp(s, ~ log(y))),
    as.data.frame(varcomp(s, ~y))
  )))
  s$y2 <- s$y * 100
  expect_equal(
    as.data.frame(varcomp(s, ~ I(y * 100))),
    as.data.frame(varcomp(s, ~y2))
  )
})

test_that("a strata expression is the grouping used", {
  frame <- varcomp_frame()
  frame$zone <- rep(c("a", "b"), each = 60)
  frame$part <- rep(c("x", "y"), times = 60)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 12) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 71)
  s$zone_up <- toupper(s$zone)
  expect_equal(
    as.data.frame(quiet_unidentified(varcomp(s, ~y, strata = ~ toupper(zone)))),
    as.data.frame(quiet_unidentified(varcomp(s, ~y, strata = ~zone_up)))
  )
})

test_that("a formula over variables that are not columns of the sample is rejected", {
  s <- two_stage_pps(varcomp_frame())
  # A variable of the calling environment is not read in place of a column.
  absent <- rep(1, nrow(s))
  expect_error(varcomp(s, ~absent), class = "samplyr_error_varcomp_formula")
  expect_error(varcomp(s, ~1), class = "samplyr_error_varcomp_formula")
  expect_error(varcomp(s, ~ mean(y)), class = "samplyr_error_varcomp_formula")
  expect_error(varcomp(s, ~ log("y")), class = "samplyr_error_varcomp_formula")
  s$label <- "a"
  expect_error(varcomp(s, ~label), class = "samplyr_error_varcomp_formula")
  expect_error(
    varcomp(s, ~y, strata = y ~ cl),
    class = "samplyr_error_varcomp_formula"
  )
})

test_that("svyplan's identification diagnostics and warning reach the caller", {
  frame <- function(sd_cl, n_cl, per, seed) {
    withr::with_seed(
      seed,
      data.frame(
        cl = rep(sprintf("c%02d", seq_len(n_cl)), each = per),
        y = rnorm(n_cl * per) + rep(rnorm(n_cl, sd = sd_cl), each = per)
      )
    )
  }
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame(0, 24, 5, 3), seed = 21)
  warnings <- list()
  vc <- withCallingHandlers(
    varcomp(s, ~y),
    svyplan_warning_component_unidentified = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  manual <- quiet_unidentified(
    svyplan::varcomp(s$y, stage_id = list(s$cl), weights = s$.weight_2)
  )
  expect_identical(vc$diagnostics, manual$diagnostics)
  expect_false(vc$diagnostics$identified)

  clustered <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 20) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame(2, 60, 10, 4), seed = 22)
  expect_no_warning(vc <- varcomp(clustered, ~y))
  expect_true(vc$diagnostics$identified)
})

## Clusters svyplan needs, an error in advance with the stratum named

test_that("varcomp() rejects a stratum of one first-stage cluster", {
  frame <- data.frame(
    id = 1:40,
    ea = rep(1:10, each = 4),
    h = rep(c("a", "b", "c"), c(4, 16, 20)),
    y = rep(c(1, 4, 2, 7, 5), 8)
  )
  two_stage <- function(n, strata = TRUE) {
    design <- sampling_design() |> add_stage()
    if (strata) {
      design <- design |> stratify_by(h)
    }
    design |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 2)
  }
  # Design strata: stratum a has its single EA.
  s <- execute(two_stage(c(a = 1, b = 2, c = 2)), frame, seed = 1)
  err <- expect_error(
    varcomp(s, ~y),
    class = "samplyr_error_varcomp_single_psu"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), 'Stratum "a" has one')
  expect_identical(err$call[[1]], quote(varcomp))
  # Two EAs in every stratum pass the check.
  wider <- rbind(frame, transform(frame[1:4, ], id = 41:44, ea = 11L))
  s <- execute(two_stage(c(a = 2, b = 2, c = 2)), wider, seed = 1)
  expect_s3_class(suppressWarnings(varcomp(s, ~y)), "svyplan_varcomp")
  # One EA in the complete sample.
  err <- expect_error(
    varcomp(execute(two_stage(1, strata = FALSE), frame, seed = 1), ~y),
    class = "samplyr_error_varcomp_single_psu"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), "The sample has one")
  # A strata argument: the advice names the argument.
  s <- execute(two_stage(4, strata = FALSE), frame, seed = 3)
  counts <- tapply(s$ea, s$h, function(e) length(unique(e)))
  single <- names(counts)[counts == 1L]
  expect_gt(length(single), 0L)
  err <- expect_error(
    varcomp(s, ~y, strata = ~h),
    class = "samplyr_error_varcomp_single_psu"
  )
  text <- cli::ansi_strip(conditionMessage(err))
  expect_match(text, paste0('"', single[1], '"'), fixed = TRUE)
  expect_match(text, "with a neighboring stratum", fixed = TRUE)
})

## Selected clusters without rows

# EAs whose number is a multiple of 5 have no household, and segment 2 of
# every EA has none. All of them are in the registers.
empty_eas <- data.frame(ea = 1:40, size = rep(c(6, 8, 10, 12), 10))
empty_segments <- expand.grid(seg = 1:4, ea = 1:40)
empty_listing <- function(segments) {
  withr::with_seed(4, {
    out <- expand.grid(hh = 1:4, seg = 1:4, ea = 1:40)
    out$y <- rnorm(nrow(out), 20, 5)
    out[out$ea %% 5 != 0 & !(segments & out$seg == 2), ]
  })
}
empty_design <- function(on_empty = "warn", segments = FALSE, ...) {
  design <- sampling_design() |>
    add_stage("EAs") |>
    cluster_by(ea) |>
    draw(...) |>
    add_stage("Next")
  if (segments) {
    design <- design |>
      cluster_by(seg) |>
      draw(n = 2) |>
      add_stage("Households")
  }
  design |> draw(n = 2, on_empty = on_empty)
}

test_that("varcomp() of a total is an error when a selected cluster has no rows", {
  drawn <- function(seed, ...) {
    suppressWarnings(execute(
      empty_design(...),
      empty_eas,
      empty_listing(FALSE),
      seed = seed
    ))
  }
  cases <- list(
    srs = list(n = 20),
    pps = list(n = 12, method = "pps_brewer", mos = quote(size)),
    srswr = list(n = 30, method = "srswr")
  )
  for (case in names(cases)) {
    for (on_empty in c("warn", "silent")) {
      s <- rlang::inject(drawn(3, on_empty = on_empty, !!!cases[[case]]))
      # The units drawn at stage 1, less those with rows, counted by hit.
      by_hit <- intersect(c("ea", ".draw_1"), names(s))
      n_empty <- cases[[case]]$n - nrow(unique(as.data.frame(s)[by_hit]))
      expect_gt(n_empty, 1L)
      err <- expect_error(
        varcomp(s, ~y, estimator = "expansion"),
        class = "samplyr_error_varcomp_empty_units"
      )
      text <- cli::ansi_strip(conditionMessage(err))
      expect_match(
        gsub("\\s+", " ", text),
        paste0(
          'In stage 1 "EAs", ',
          n_empty,
          " selected clusters have no rows"
        ),
        fixed = TRUE,
        info = paste(case, on_empty)
      )
      expect_match(text, 'estimator = "ratio"', fixed = TRUE)
      expect_identical(err$call[[1]], quote(varcomp))
    }
  }
})

test_that("varcomp() of a ratio warns and describes the clusters with rows", {
  design <- function(on_empty) empty_design(on_empty, n = 20)
  s <- suppressWarnings(execute(
    design("warn"),
    empty_eas,
    empty_listing(FALSE),
    seed = 3
  ))
  classes <- character()
  withCallingHandlers(
    vc <- varcomp(s, ~y),
    warning = function(w) {
      classes <<- c(classes, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  expect_true("samplyr_warning_varcomp_empty_units" %in% classes)
  by_hand <- suppressWarnings(svyplan::varcomp(
    s$y,
    stage_id = list(s$ea),
    weights = s$.weight_2,
    estimator = "ratio"
  ))
  parts <- c("between_relvar", "within_relvar", "icc", "unit_relvar")
  expect_equal(vc[parts], by_hand[parts])

  quiet <- execute(
    design("silent"),
    empty_eas,
    empty_listing(FALSE),
    seed = 3
  )
  classes <- character()
  withCallingHandlers(
    varcomp(quiet, ~y, estimator = "ratio"),
    warning = function(w) {
      classes <<- c(classes, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  expect_false("samplyr_warning_varcomp_empty_units" %in% classes)
})

test_that("varcomp() counts the empty clusters of a second clustered stage", {
  # Every EA has households, so only segment 2 can be empty.
  listing <- empty_listing(TRUE)
  eas <- empty_eas[empty_eas$ea %% 5 != 0, ]
  s <- suppressWarnings(execute(
    empty_design(segments = TRUE, n = 16),
    eas,
    empty_segments[empty_segments$ea %in% eas$ea, ],
    listing,
    seed = 5
  ))
  n_empty <- 16L * 2L - nrow(unique(as.data.frame(s)[c("ea", "seg")]))
  expect_gt(n_empty, 1L)
  err <- expect_error(
    varcomp(s, ~y, estimator = "expansion"),
    class = "samplyr_error_varcomp_empty_units"
  )
  text <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    text,
    paste0('In stage 2 "Next", ', n_empty, " selected clusters have no rows"),
    fixed = TRUE
  )
  expect_no_match(text, "stage 1", fixed = TRUE)

  # An EA absent from the register of segments is an empty cluster of stage 1.
  s <- suppressWarnings(execute(
    sampling_design() |>
      add_stage("EAs") |>
      cluster_by(ea) |>
      draw(n = 20) |>
      add_stage("Segments") |>
      cluster_by(seg) |>
      draw(n = 2, on_empty = "warn") |>
      add_stage() |>
      draw(n = 2),
    empty_eas,
    empty_segments[empty_segments$ea %% 5 != 0, ],
    empty_listing(FALSE),
    seed = 5
  ))
  err <- expect_error(
    varcomp(s, ~y, estimator = "expansion"),
    class = "samplyr_error_varcomp_empty_units"
  )
  expect_match(
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
    paste0('In stage 1 "EAs", ', 20L - length(unique(s$ea)), " selected"),
    fixed = TRUE
  )
})

test_that("an empty certainty cluster is an error of varcomp() for a total", {
  eas <- empty_eas
  eas$size[5] <- 1e5
  s <- suppressMessages(suppressWarnings(execute(
    empty_design(n = 12, method = "pps_brewer", mos = size),
    eas,
    empty_listing(FALSE),
    seed = 3
  )))
  # EA 5 is selected with certainty and has no row, so no row is flagged.
  expect_false(any(s$.certainty_1))
  expect_error(
    varcomp(s, ~y, estimator = "expansion"),
    class = "samplyr_error_varcomp_empty_units"
  )
})

test_that("a random-size draw leaves an empty cluster only without any row", {
  listing <- empty_listing(FALSE)
  listing <- listing[listing$ea %in% 1:4, ]
  listing$part <- ifelse(listing$seg <= 2, "a", "b")
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    stratify_by(part) |>
    draw(frac = 0.15, method = "bernoulli", on_empty = "silent")
  seen <- c(partial = 0L, empty = 0L)
  for (seed in 1:40) {
    s <- execute(design, data.frame(ea = 1:4), listing, seed = seed)
    rows <- table(factor(s$ea, 1:4), factor(s$part, c("a", "b")))
    if (sum(rowSums(rows) > 0) < 2L || !any(rowSums(rows) > 1)) {
      next
    }
    if (any(rowSums(rows) == 0)) {
      seen[["empty"]] <- seen[["empty"]] + 1L
      err <- expect_error(
        varcomp(s, ~y, estimator = "expansion"),
        class = "samplyr_error_varcomp_empty_units"
      )
      # Both parts of the EA are empty, and it is counted once.
      expect_match(
        gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
        paste0("In stage 1, ", sum(rowSums(rows) == 0), " selected cluster"),
        fixed = TRUE
      )
    } else if (any(rows == 0)) {
      seen[["partial"]] <- seen[["partial"]] + 1L
      expect_s3_class(
        suppressWarnings(varcomp(s, ~y, estimator = "expansion")),
        "svyplan_varcomp"
      )
    }
  }
  expect_true(all(seen > 0L))
})

test_that("a segment empty in one hit of its EA is an empty cluster", {
  segments <- expand.grid(seg = 1:3, ea = 1:3)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4, method = "srswr") |>
    add_stage() |>
    cluster_by(seg) |>
    draw(n = 2) |>
    add_stage() |>
    draw(frac = 0.4, method = "bernoulli", on_empty = "silent")
  listing <- merge(segments, data.frame(hh = 1:4))
  listing$y <- withr::with_seed(6, rnorm(nrow(listing), 20, 5))
  found <- 0L
  for (seed in 1:60) {
    s <- execute(design, data.frame(ea = 1:3), segments, listing, seed = seed)
    rows <- as.data.frame(s)
    by_hit <- nrow(unique(rows[c("ea", ".draw_1", "seg")]))
    drawn <- attr(s, "metadata")$empty_pools
    drawn <- do.call(rbind, lapply(drawn, function(r) r$rows[c("ea", "seg")]))
    # Every empty segment has rows through another hit of the EA.
    if (by_hit == 8L || !all(vctrs::vec_in(drawn, rows[c("ea", "seg")]))) {
      next
    }
    found <- found + 1L
    err <- expect_error(
      varcomp(s, ~y, estimator = "expansion"),
      class = "samplyr_error_varcomp_empty_units"
    )
    expect_match(
      gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
      paste0("In stage 2, ", 8L - by_hit, " selected cluster"),
      fixed = TRUE
    )
  }
  expect_gt(found, 0L)
})

test_that("varcomp() reads the empty clusters of its own replicate only", {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5) |>
    add_stage() |>
    draw(frac = 0.15, method = "bernoulli", on_empty = "silent")
  listing <- empty_listing(FALSE)
  listing <- listing[listing$ea %% 5 != 0, ]
  eas <- data.frame(ea = unique(listing$ea))
  s <- execute(design, eas, listing, seed = 8, reps = 12)
  n_ea <- vapply(
    1:12,
    function(r) length(unique(s$ea[s$.replicate == r])),
    integer(1)
  )
  # Some replicates have an empty EA and others have none.
  expect_true(any(n_ea == 5L) && any(n_ea < 5L))
  for (r in 1:12) {
    one <- dplyr::filter(s, .replicate == r)
    if (n_ea[r] == 5L) {
      expect_s3_class(
        suppressWarnings(varcomp(one, ~y, estimator = "expansion")),
        "svyplan_varcomp"
      )
    } else {
      expect_error(
        varcomp(one, ~y, estimator = "expansion"),
        class = "samplyr_error_varcomp_empty_units"
      )
    }
  }
})
