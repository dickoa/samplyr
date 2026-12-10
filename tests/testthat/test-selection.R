## Weights of the equal-probability methods

test_that("equal-probability methods weigh N_h / n_h in every stratum", {
  frame <- data.frame(
    stratum = rep(c("A", "B"), c(100, 200)),
    id = 1:300
  )
  for (method in c("srswor", "systematic")) {
    flat <- sampling_design() |>
      draw(n = 10, method = method) |>
      execute(frame, seed = 42)
    expect_identical(nrow(flat), 10L, label = method)
    expect_equal(flat$.weight, rep(30, 10), label = method)
    expect_equal(flat$.fpc_1, rep(300, 10), label = method)

    strat <- sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 10, method = method) |>
      execute(frame, seed = 42)
    expect_equal(
      strat$.weight,
      ifelse(strat$stratum == "A", 10, 20),
      label = method
    )
    expect_equal(
      strat$.fpc_1,
      ifelse(strat$stratum == "A", 100, 200),
      label = method
    )
  }
  by_frac <- sampling_design() |>
    draw(frac = 0.25) |>
    execute(frame[1:200, ], seed = 42)
  expect_identical(nrow(by_frac), 50L)
  expect_equal(by_frac$.weight, rep(4, 50))
})

test_that("systematic selection takes every k-th unit after a random start", {
  frame <- data.frame(id = 1:100)
  for (seed in 1:5) {
    result <- sampling_design() |>
      draw(n = 10, method = "systematic") |>
      execute(frame, seed = seed)
    expect_identical(diff(sort(result$id)), rep(10L, 9), label = seed)
  }
})

## Random-size methods, with permanent random numbers for exact counts

test_that("Bernoulli and PPS Poisson weigh the inverse of their rate", {
  frame <- data.frame(
    id = 1:20,
    size = 1,
    u4 = c(rep(0.1, 4), rep(0.9, 16)),
    u6 = c(rep(0.1, 6), rep(0.9, 14))
  )
  draw_with <- function(prn) {
    sampling_design() |>
      draw(frac = 0.25, method = "bernoulli", prn = {{ prn }}) |>
      execute(frame)
  }
  four <- draw_with(u4)
  expect_identical(nrow(four), 4L)
  expect_identical(nrow(draw_with(u6)), 6L)
  expect_equal(four$.weight, rep(4, 4))

  by_n <- sampling_design() |>
    draw(n = 4, method = "pps_poisson", mos = size, prn = u4) |>
    execute(frame)
  expect_identical(nrow(by_n), 4L)
  expect_equal(by_n$.weight, rep(5, 4))

  bern_n <- sampling_design() |>
    draw(n = 4, method = "bernoulli", prn = u6) |>
    execute(frame)
  expect_identical(nrow(bern_n), 6L)
  expect_equal(bern_n$.weight, rep(5, 6))
})

test_that("stratified Bernoulli reads a scalar n per stratum and a named n or frac by stratum", {
  frame <- data.frame(
    stratum = rep(c("A", "B"), c(200, 800)),
    id = 1:1000,
    u = c(rep(0.05, 20), rep(0.5, 180), rep(0.01, 80), rep(0.5, 720))
  )
  named_n <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(A = 20, B = 80), method = "bernoulli", prn = u) |>
    execute(frame)
  expect_identical(as.integer(table(named_n$stratum)), c(20L, 80L))
  expect_equal(named_n$.weight, rep(10, 100))

  scalar_n <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 20, method = "bernoulli", prn = u) |>
    execute(frame)
  expect_equal(
    scalar_n$.weight,
    ifelse(scalar_n$stratum == "A", 10, 40)
  )

  named_frac <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = c(A = 0.2, B = 0.25), method = "bernoulli", prn = u) |>
    execute(frame)
  expect_identical(as.integer(table(named_frac$stratum)), c(20L, 80L))
  expect_equal(named_frac$.weight, ifelse(named_frac$stratum == "A", 5, 4))
  table_frac <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      frac = data.frame(stratum = c("A", "B"), frac = c(0.2, 0.25)),
      method = "bernoulli",
      prn = u
    ) |>
    execute(frame)
  expect_identical(table_frac$id, named_frac$id)
  expect_identical(table_frac$.weight, named_frac$.weight)
})

## Cardinality and output columns across the method families

test_that("fixed-size methods return n rows with the core columns", {
  frame <- data.frame(id = 1:200, pop = rep(c(10, 50, 120, 400), 50))
  required <- c(".weight", ".weight_1", ".fpc_1", ".sample_id", ".stage")
  wor <- c(
    "srswor",
    "systematic",
    "pps_brewer",
    "pps_systematic",
    "pps_cps",
    "pps_sampford",
    "pps_sps",
    "pps_pareto"
  )
  wr <- c("srswr", "pps_multinomial", "pps_chromy", "pps_systematic_mr")
  checked <- character()
  for (method in c(wor, wr)) {
    design <- if (method %in% c("srswor", "systematic", "srswr")) {
      draw(sampling_design(), n = 25, method = method)
    } else {
      draw(sampling_design(), n = 25, method = method, mos = pop)
    }
    result <- execute(design, frame, seed = 20)
    expect_identical(nrow(result), 25L, label = method)
    expect_true(all(required %in% names(result)), label = method)
    if (method %in% wor) {
      expect_identical(anyDuplicated(result$id), 0L, label = method)
    } else {
      expect_identical(result$.draw_1, 1:25, label = method)
    }
    checked <- c(checked, method)
  }
  expect_setequal(checked, c(wor, wr))
})

## With-replacement selection

test_that("srswr keeps one row per draw, weighs N / n, and has no FPC", {
  frame <- data.frame(stratum = rep(c("A", "B"), each = 10), id = 1:20)
  flat <- sampling_design() |>
    draw(n = 30, method = "srswr") |>
    execute(frame, seed = 42)
  expect_identical(flat$.draw_1, 1:30)
  expect_lt(length(unique(flat$id)), 30L)
  expect_equal(flat$.weight, rep(20 / 30, 30))
  expect_equal(sum(flat$.weight), 20)
  expect_true(all(is.infinite(flat$.fpc_1)))

  strat <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 15, method = "srswr") |>
    execute(frame, seed = 42)
  expect_identical(as.integer(table(strat$stratum)), c(15L, 15L))
  expect_true(all(is.infinite(strat$.fpc_1)))
})

test_that("PPS with-replacement methods have no FPC and repeat a cluster's rows per draw", {
  frame <- data.frame(
    cluster = rep(1:5, each = 4),
    id = 1:20,
    size = rep(c(10, 20, 30, 40, 50), each = 4)
  )
  for (method in c("pps_multinomial", "pps_chromy")) {
    units <- sampling_design() |>
      draw(n = 10, method = method, mos = id) |>
      execute(frame, seed = 1)
    expect_true(all(is.infinite(units$.fpc_1)), label = method)
  }
  clusters <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 8, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 42)
  expect_identical(nrow(clusters), 32L)
  expect_identical(as.vector(table(clusters$.draw_1)), rep(4L, 8))
})

test_that("a with-replacement first stage weighs by expected hits", {
  frame <- data.frame(psu = rep(1:4, each = 5), unit = rep(1:5, 4))
  result <- sampling_design() |>
    add_stage("PSUs") |>
    cluster_by(psu) |>
    draw(n = 6, method = "srswr") |>
    add_stage("Units") |>
    draw(n = 2, method = "srswor") |>
    execute(frame, seed = 321)
  expect_equal(result$.weight_1, rep(4 / 6, nrow(result)))
  expect_equal(result$.weight_2, rep(5 / 2, nrow(result)))
  expect_equal(result$.weight, rep(5 / 3, nrow(result)))
  expect_equal(sum(result$.weight), nrow(frame))
})

## FPC columns

test_that("execute() produces .fpc_k columns for unstratified SRS", {
  expect_true(".fpc_1" %in% names(fix_srs))
  expect_equal(unique(fix_srs$.fpc_1), nrow(test_frame))
})

test_that("execute() produces .fpc_k columns for stratified design", {
  expect_true(".fpc_1" %in% names(fix_strat_prop))
  fpc_by_stratum <- tapply(
    fix_strat_prop$.fpc_1,
    fix_strat_prop$stratum,
    unique
  )
  pop_by_stratum <- table(test_frame$stratum)
  for (s in names(fpc_by_stratum)) {
    expect_equal(
      as.integer(fpc_by_stratum[[s]]),
      as.integer(pop_by_stratum[[s]])
    )
  }
})

test_that("execute() produces .fpc_k columns for clustered design", {
  sample <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 8) |>
    execute(test_frame, seed = 5)

  expect_true(".fpc_1" %in% names(sample))
  n_clusters <- length(unique(test_frame$cluster))
  expect_equal(unique(sample$.fpc_1), n_clusters)
})

test_that("execute() produces .fpc_k for each stage in multi-stage design", {
  expect_true(".fpc_1" %in% names(fix_multistage))
  expect_true(".fpc_2" %in% names(fix_multistage))
})

test_that(".fpc_k columns carry forward in partial execution", {
  design <- sampling_design() |>
    add_stage(label = "Clusters") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage(label = "Units") |>
    draw(n = 3)

  stage1 <- execute(design, test_frame, stages = 1, seed = 42)
  expect_true(".fpc_1" %in% names(stage1))

  stage2 <- execute(stage1, test_frame, seed = 43)
  expect_true(".fpc_1" %in% names(stage2))
  expect_true(".fpc_2" %in% names(stage2))
})

test_that(".fpc_k is preserved through dplyr operations", {
  filtered <- dplyr::filter(fix_strat_prop, stratum == levels(stratum)[1])
  expect_true(".fpc_1" %in% names(filtered))

  mutated <- dplyr::mutate(fix_strat_prop, new_col = 1)
  expect_true(".fpc_1" %in% names(mutated))
})
