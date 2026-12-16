## Occasions under the generalized replicates

occasion_variance_frame <- function() {
  frame <- data.frame(
    id = 1:400,
    region = rep(c("North", "South"), each = 200),
    score = rep((1:200 * 7L) %% 97L, 2)
  )
  frame$size <- frame$score + 1
  frame$y <- withr::with_seed(3, stats::rnorm(400, 10 + frame$score / 20))
  frame
}

occasion_rotation <- function() {
  data.frame(
    panel = rep(1:4, times = 4),
    period = rep(1:4, each = 4),
    active = c(
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      TRUE
    )
  )
}

occasion_masters <- function() {
  frame <- occasion_variance_frame()
  shapes <- list(
    stratified = sampling_design() |> stratify_by(region) |> draw(n = 60),
    srs = sampling_design() |> draw(n = 80),
    # Panels of primary units, each with its second stage.
    clusters = sampling_design() |>
      add_stage() |>
      stratify_by(region) |>
      cluster_by(score) |>
      draw(n = 12) |>
      add_stage() |>
      draw(n = 2)
  )
  lapply(shapes, function(design) {
    execute(
      design,
      frame,
      seed = 11,
      panels = occasion_rotation()
    )
  })
}

occasion_gen <- function(x, type = "gen_boot", ...) {
  as_svrepdesign(x, type = type, variance_options = list(...))
}

total_variance <- function(design) {
  as.numeric(stats::vcov(survey::svytotal(~y, design)))
}

## T1. The form itself

# Phase 1: 6 clusters by SRS of 20, then 2 of 5 elements in each. Phase 2
# takes 3 of the 6 clusters. Element by element, Sarndal, Swensson and
# Wretman (1992, sec. 9.3) give Sigma_1 (.) C + Sigma_2 with
# C_kl = q_k q_l / q_kl, where two elements of one cluster are selected
# together.
test_that("first-phase blocks held inside second-phase units enter scaled by q", {
  cluster <- rep(1:6, each = 2)
  stage1 <- variance_term(
    cluster,
    list(variance_kernel_srswor(6, 6 / 20)),
    list(1:6),
    n_units = 6
  )
  taken <- c(1, 4, 5)
  link <- which(cluster %in% taken)
  unit2 <- match(cluster[link], taken)
  same <- outer(unit2, unit2, "==")
  q <- 3 / 6
  q_pair <- 3 * 2 / (6 * 5)
  c_matrix <- ifelse(same, q, q^2 / q_pair)
  # SRSWOR of 3 clusters from 6 on the clusters' totals.
  totals <- outer(1:3, unit2, "==") + 0
  sigma2 <- t(totals) %*%
    ((1 - q) * 3 / 2 * (diag(3) - 1 / 3)) %*%
    totals
  # A second stage by SRSWOR, whose blocks are centered, and by Poisson,
  # whose blocks are not.
  second_stages <- list(
    srswor = function() variance_kernel_srswor(2, 2 / 5),
    poisson = function() variance_kernel_poisson(c(0.3, 0.6))
  )
  for (name in names(second_stages)) {
    stage2 <- variance_term(
      seq_len(12),
      lapply(1:6, function(i) {
        variance_block_scale(second_stages[[name]](), 6 / 20)
      }),
      unname(split(seq_len(12), cluster)),
      n_units = 12
    )
    form1 <- variance_form(list(stage1, stage2), 12)
    form <- variance_twophase_form(
      form1,
      link,
      unit2,
      pool2 = rep(1, 3),
      q = rep(q, 3),
      kind = "srswor"
    )
    sigma1 <- variance_form_dense(form1)[link, link]
    expect_equal(
      variance_form_dense(form),
      sigma1 * c_matrix + sigma2,
      info = name
    )
    expect_null(attr(form, "nested"))
  }
})

test_that("a second-phase unit cutting across first-phase blocks is refused", {
  # Phase-2 units pair elements of different strata of phase 1.
  form1 <- variance_form(
    list(variance_term(
      1:4,
      list(variance_kernel_srswor(2, 0.5), variance_kernel_srswor(2, 0.5)),
      list(1:2, 3:4),
      n_units = 4
    )),
    4
  )
  expect_error(
    variance_twophase_form(
      form1,
      1:4,
      c(1, 2, 1, 2),
      pool2 = c(1, 1),
      q = c(0.5, 0.5),
      kind = "srswor"
    ),
    class = "samplyr_error_genrep_unsupported"
  )
})

## T2. An occasion

test_that("an occasion's replicates give survey's two-phase variance", {
  skip_if_slow()
  skip_if_not_installed("survey")
  masters <- occasion_masters()
  for (name in names(masters)) {
    occasion <- execute(masters[[name]], period = 2)
    boot <- occasion_gen(occasion, exact_vcov = TRUE)
    reference <- as_svydesign(occasion, method = "full")
    expect_equal(
      as.numeric(stats::coef(survey::svytotal(~y, boot))),
      sum(occasion$.weight * occasion$y),
      info = name
    )
    expect_equal(total_variance(boot), total_variance(reference), info = name)
    expect_equal(
      total_variance(occasion_gen(occasion, "fay_gen_rep")),
      total_variance(reference),
      info = name
    )
    # The occasion adds the variance of its activation to the master's.
    expect_gt(
      total_variance(boot),
      total_variance(occasion_gen(masters[[name]], exact_vcov = TRUE))
    )
  }
})

test_that("an occasion of every panel has its master's variance", {
  skip_if_not_installed("survey")
  schedule <- data.frame(
    panel = rep(1:2, times = 2),
    period = rep(1:2, each = 2),
    active = TRUE
  )
  frame <- occasion_variance_frame()
  for (design in list(
    sampling_design() |> stratify_by(region) |> draw(n = 30),
    sampling_design() |>
      add_stage() |>
      cluster_by(score) |>
      draw(n = 10) |>
      add_stage() |>
      draw(n = 2)
  )) {
    master <- execute(
      design,
      frame,
      seed = 4,
      panels = schedule
    )
    occasion <- execute(master, period = 1)
    expect_equal(
      total_variance(occasion_gen(occasion, exact_vcov = TRUE)),
      total_variance(occasion_gen(master, exact_vcov = TRUE))
    )
  }
})

test_that("an occasion keeps its own columns and its rows' order does not matter", {
  skip_if_not_installed("survey")
  master <- occasion_masters()$clusters
  occasion <- execute(master, period = 3)
  occasion$visited <- seq_len(nrow(occasion)) %% 2
  boot <- occasion_gen(occasion, exact_vcov = TRUE)
  expect_equal(sum(boot$variables$visited), sum(occasion$visited))
  shuffled <- withr::with_seed(1, occasion[sample(nrow(occasion)), ])
  expect_equal(
    total_variance(occasion_gen(shuffled, exact_vcov = TRUE)),
    total_variance(boot)
  )
  expect_false(any(grepl("^\\.activation", names(boot$variables))))
})

test_that("a window of occasions stays refused", {
  skip_if_not_installed("survey")
  master <- occasion_masters()$stratified
  expect_error(
    as_svrepdesign(execute(master, period = 1:2), type = "gen_boot"),
    class = "samplyr_error_genrep_unsupported"
  )
})

test_that("an occasion of primary-unit panels uses the pair form on its stage-1 term", {
  skip_if_not_installed("survey")
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(score) |>
    draw(n = 24, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 2)
  master <- execute(
    design,
    occasion_variance_frame(),
    seed = 5,
    panels = occasion_rotation()
  )
  occasion <- execute(master, period = 2)
  pairs <- expect_no_warning(as_svrepdesign(
    occasion,
    type = "fay_gen_rep",
    systematic_variance = "approximate"
  ))
  expect_identical(attr(pairs, "samplyr_replication")$twophase, "syg")
  ht <- as_svrepdesign(
    occasion,
    type = "fay_gen_rep",
    variance_options = list(twophase = "ht")
  )
  expect_identical(attr(ht, "samplyr_replication")$twophase, "ht")
  expect_false(isTRUE(all.equal(total_variance(pairs), total_variance(ht))))
})

## T3. An ordinary second phase of whole first-phase units

test_that("a second phase of whole first-phase units gives survey's two-phase variance, and the report agrees", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- withr::with_seed(1, {
    data.frame(
      id = 1:240,
      g = rep(1:24, each = 10),
      h = rep(1:6, each = 40),
      y = stats::rnorm(240)
    )
  })
  by_g <- sampling_design() |> cluster_by(g) |> draw(n = 8)
  cases <- list(
    strata_as_clusters = list(
      sampling_design() |> stratify_by(g) |> draw(n = 4),
      by_g,
      TRUE
    ),
    # The clusters contain complete strata under another column.
    strata_in_clusters = list(
      sampling_design() |> stratify_by(g) |> draw(n = 4),
      sampling_design() |> cluster_by(h) |> draw(n = 3),
      TRUE
    ),
    primary_units = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(g) |>
        draw(n = 12) |>
        add_stage() |>
        draw(n = 4),
      sampling_design() |> cluster_by(g) |> draw(n = 5),
      TRUE
    ),
    # Clusters of elements drawn from one pool cut across it.
    across_a_pool = list(sampling_design() |> draw(n = 120), by_g, FALSE)
  )
  for (name in names(cases)) {
    s1 <- execute(cases[[name]][[1]], frame, seed = 1)
    s2 <- execute(cases[[name]][[2]], s1, seed = 2)
    report <- variance_estimators(s2)
    status <- unique(report$status[grepl("gen_boot", report$call)])
    if (cases[[name]][[3]]) {
      boot <- occasion_gen(s2, exact_vcov = TRUE)
      reference <- as_svydesign(s2, method = "full")
      expect_equal(total_variance(boot), total_variance(reference), info = name)
      expect_false("unsupported" %in% status, info = name)
    } else {
      expect_error(
        as_svrepdesign(s2, type = "gen_boot"),
        class = "samplyr_error_genrep_unsupported"
      )
      expect_identical(status, "unsupported", info = name)
    }
  }
})

## T6. Columns matched with the master's

## Oracle, rung 1: an occasion activates a fixed number of the units of each
## block, with equal weights within a block here, so its estimate of a
## block's count is the master's on every activation. The two exports'
## replicate estimates of that count must deviate equally.
test_that("an occasion's seeded columns reproduce the master's block counts", {
  skip_if_not_installed("survey")
  master <- occasion_masters()$srs
  occasion <- execute(master, period = 2)
  export <- function(s) {
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 300,
      variance_options = list(seed = 5, exact_vcov = TRUE)
    )
  }
  rep1 <- export(master)
  rep2 <- export(occasion)
  expect_true(attr(rep2, "samplyr_replication")$phase1_aligned)
  rows1 <- build_variance_input(master)$rows
  phase2 <- activation_phase2_columns(
    rows1,
    occasion,
    attr(occasion, "metadata")
  )
  block <- phase2$df[[phase2$cols$block]]
  deviations <- function(rep, z) {
    totals <- colSums(stats::weights(rep, "analysis") * z)
    sqrt(rep$scale) * (totals - sum(stats::weights(rep, "sampling") * z))
  }
  blocks <- unique(block)
  expect_gt(length(blocks), 5L)
  for (h in blocks) {
    in_block <- as.numeric(block == h)
    active <- in_block[match(rep2$variables$.sample_id, rows1$.sample_id)]
    # The block is partly activated, and its count varies in the master.
    expect_lt(sum(active), sum(in_block))
    expect_gt(sum(active), 0)
    expect_gt(sum(deviations(rep1, in_block)^2), 1)
    expect_equal(deviations(rep2, active), deviations(rep1, in_block), info = h)
  }
})

test_that("an occasion's seeded columns do not depend on the master's row order", {
  skip_if_not_installed("survey")
  master <- occasion_masters()$srs
  shuffled <- withr::with_seed(4, master[sample(nrow(master)), ])
  expect_true(is.unsorted(shuffled$.sample_id))
  export <- function(s) {
    as_svrepdesign(
      s,
      type = "gen_boot",
      replicates = 300,
      variance_options = list(seed = 5, exact_vcov = TRUE)
    )
  }
  rep1 <- export(master)
  expect_identical(
    stats::weights(export(shuffled), "analysis"),
    stats::weights(rep1, "analysis")
  )
  occasion <- execute(master, period = 2)
  from_shuffled <- execute(shuffled, period = 2)
  expect_identical(
    stats::weights(export(from_shuffled), "analysis"),
    stats::weights(export(occasion), "analysis")
  )
})

test_that("an occasion of a scheduled census master draws within quota blocks", {
  skip_if_not_installed("survey")
  # Each stratum of four units fills a quota block and the occasion activates
  # two of four panels, 2 of 4 without replacement per stratum (closed form).
  frame <- data.frame(id = 1:8, g = rep(1:2, each = 4), y = (1:8)^2)
  master <- sampling_design() |>
    stratify_by(g) |>
    draw(frac = 1) |>
    execute(frame, seed = 3, panels = occasion_rotation())
  occasion <- execute(master, period = 1)
  y <- split(occasion$y, occasion$g)
  n <- lengths(y)
  expect_identical(unname(n), c(2L, 2L))
  expected <- sum(4^2 * (1 - n / 4) * vapply(y, stats::var, numeric(1)) / n)
  expect_equal(
    as.numeric(vcov(survey::svytotal(~y, as_svydesign(occasion)))),
    expected,
    tolerance = 1e-12
  )
  rep <- as_svrepdesign(occasion, type = "JKn")
  expect_equal(
    as.numeric(vcov(survey::svytotal(~y, rep))),
    expected,
    tolerance = 1e-12
  )
})
