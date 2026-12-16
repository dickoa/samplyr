# Digest capture in execute(): the assembled manifest must describe
# the executed selection exactly, and collecting it must not change
# the sample.

digest_of <- function(x) samplyr::get_frame_digest(x)

# Compares data only, dropping execution-time metadata and the digest itself.
strip_to_data <- function(x) {
  df <- as.data.frame(x)
  attributes(df) <- attributes(df)[c("names", "class", "row.names")]
  df
}

test_that("digest collection is observational", {
  designs <- list(
    srs = sampling_design() |> draw(n = 20),
    strat = sampling_design() |>
      stratify_by(stratum, alloc = "proportional") |>
      draw(n = 40),
    pps = sampling_design() |> draw(n = 10, method = "pps_brewer", mos = mos),
    twostage = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_brewer", mos = mos) |>
      add_stage() |>
      draw(n = 3),
    bernoulli = sampling_design() |>
      draw(frac = 0.2, method = "bernoulli", on_empty = "silent")
  )
  for (nm in names(designs)) {
    none <- execute(designs[[nm]], test_frame, seed = 7, frame_digest = "none")
    summ <- execute(
      designs[[nm]],
      test_frame,
      seed = 7,
      frame_digest = "summary"
    )
    full <- execute(designs[[nm]], test_frame, seed = 7, frame_digest = "full")
    expect_identical(strip_to_data(none), strip_to_data(summ))
    expect_identical(strip_to_data(none), strip_to_data(full))
    # Same rows, weights, and RNG consumption in every mode.
    expect_identical(attr(none, "seed"), attr(summ, "seed"))
    expect_null(digest_of(none))
    expect_false(is.null(digest_of(summ)))
  }
})

test_that("every built digest passes the validator", {
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 11)
  expect_no_error(samplyr:::validate_frame_digest(digest_of(s)))
  s2 <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos) |>
    execute(test_frame, seed = 11, frame_digest = "full")
  expect_no_error(samplyr:::validate_frame_digest(digest_of(s2)))
})

## Fixture 1: srswor single stage (constant storage)

test_that("srswor records one constant pool and the frame fingerprint", {
  s <- sampling_design() |> draw(n = 20) |> execute(test_frame, seed = 1)
  d <- digest_of(s)
  expect_identical(d$status, "complete")
  expect_identical(d$privacy$mode, "summary")
  expect_length(d$frames, 1)
  expect_identical(
    d$frames[[1]]$fingerprint_exact,
    samplyr:::frame_content_hash(test_frame)
  )
  expect_identical(d$frames[[1]]$n_rows, 120L)
  expect_identical(d$frames[[1]]$scope, "universe")

  st <- d$stages[[1]]
  expect_identical(st$storage, "constant")
  expect_identical(st$unit_level, "element")
  expect_identical(st$chance_kind, "inclusion_probability")
  p <- st$pools
  expect_identical(nrow(p), 1L)
  expect_identical(p$N, 120L)
  expect_equal(p$n_target, 20)
  expect_equal(p$n_expected, 20)
  expect_identical(p$n_realized, 20L)
  expect_equal(p$chance, 20 / 120)
  expect_identical(nrow(st$selected), 20L)
  expect_identical(st$selected$occurrence, rep(1L, 20))
})

## Fixture 2: stratified srswor + allocation (quadruple per pool)

test_that("stratified allocation records the quadruple per stratum pool", {
  s <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 40) |>
    execute(test_frame, seed = 2)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$strata, "stratum")
  p <- st$pools
  expect_identical(nrow(p), 4L)
  expect_s3_class(p$stratum, "factor")
  expect_setequal(as.character(p$stratum), c("A", "B", "C", "D"))
  expect_identical(p$N, rep(30L, 4))
  expect_equal(p$n_target, rep(10, 4))
  expect_equal(p$n_expected, rep(10, 4))
  expect_identical(p$n_realized, rep(10L, 4))
  roles <- d$frames[[1]]$roles
  expect_true("stratum" %in% roles$column)
  expect_identical(roles$role[roles$column == "stratum"], "strata")
})

## Fixture 3: unclustered PPS (quantiles, mean-faithful, certainty)

test_that("row-level PPS compresses to a mean-faithful distribution", {
  s <- sampling_design() |>
    draw(n = 100, method = "pps_brewer", mos = households) |>
    execute(bfa_eas, seed = 3)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$storage, "quantiles")
  expect_identical(st$pools$chance_status, "summarized")
  dist <- st$chance_distribution
  expect_identical(nrow(dist), 101L)
  expect_identical(sum(dist$n_units), st$pools$N)
  expect_equal(
    sum(dist$chance * dist$n_units),
    st$pools$n_expected,
    tolerance = 1e-10
  )
  expect_equal(st$pools$n_expected, 100, tolerance = 1e-8)
  # Selected unit ids are executed-order positions within the pool.
  expect_identical(nrow(st$selected), 100L)
  expect_true(all(
    st$selected$unit_id >= 1 &
      st$selected$unit_id <= st$pools$N
  ))
})

test_that("certainty selections surface in the compressed distribution", {
  s <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = mos, certainty_size = 180) |>
    execute(test_frame, seed = 4)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$storage, "quantiles")
  dist <- st$chance_distribution
  # test_frame has 5 rows with mos >= 180.
  expect_identical(sum(dist$n_units[dist$chance >= 1 - 1e-9]), 5L)
  expect_identical(st$pools$n_realized, 12L)
})

test_that("mixed compact and varying PPS pools retain the summary digest", {
  frame <- data.frame(
    id = seq_len(24),
    stratum = rep(c("equal", "varying"), each = 12),
    mos = c(rep(1, 12), seq_len(12))
  )
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 4, method = "pps_brewer", mos = mos)

  expect_no_warning(
    sample <- execute(design, frame, seed = 91)
  )
  no_digest <- execute(
    design,
    frame,
    seed = 91,
    frame_digest = "none"
  )
  full_digest <- execute(
    design,
    frame,
    seed = 91,
    frame_digest = "full"
  )
  expect_identical(strip_to_data(sample), strip_to_data(no_digest))
  expect_identical(strip_to_data(sample), strip_to_data(full_digest))
  expect_identical(attr(sample, "seed"), attr(no_digest, "seed"))
  expect_identical(attr(sample, "seed"), attr(full_digest, "seed"))
  expect_identical(
    digest_of(full_digest)$stages[[1]]$storage,
    "units"
  )
  digest <- digest_of(sample)
  expect_false(is.null(digest))

  stage <- digest$stages[[1]]
  expect_identical(stage$storage, "quantiles")
  counts <- tapply(
    stage$chance_distribution$n_units,
    stage$chance_distribution$pool_id,
    sum
  )
  expect_identical(
    unname(as.integer(counts[as.character(stage$pools$pool_id)])),
    stage$pools$N
  )

  equal_pool <- stage$pools$pool_id[stage$pools$stratum == "equal"]
  equal_dist <- stage$chance_distribution[
    stage$chance_distribution$pool_id == equal_pool,
    ,
    drop = FALSE
  ]
  expect_identical(nrow(equal_dist), 1L)
  expect_equal(equal_dist$quantile, 0.5)
  expect_equal(equal_dist$chance, 1 / 3)
  expect_identical(equal_dist$n_units, 12L)
  expect_no_error(samplyr:::validate_frame_digest(digest))
})

test_that("two-stage mixed household pools retain the summary digest", {
  frame <- data.frame(
    village = rep(c("constant", "varying"), each = 6),
    household = seq_len(12),
    size = c(rep(10, 6), c(2, 4, 6, 8, 10, 12))
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(village) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3, method = "pps_brewer", mos = size)

  expect_no_warning(
    sample <- execute(design, frame, seed = 92)
  )
  digest <- digest_of(sample)
  expect_false(is.null(digest))
  stage <- digest$stages[[2]]
  expect_identical(stage$storage, "quantiles")
  counts <- tapply(
    stage$chance_distribution$n_units,
    stage$chance_distribution$pool_id,
    sum
  )
  expect_identical(
    unname(as.integer(counts[as.character(stage$pools$pool_id)])),
    stage$pools$N
  )
  expect_no_error(frame_summary(sample))
  expect_no_error(capture.output(summary(sample)))
  expect_no_error(capture.output(print(sample)))
  expect_no_warning(validate_frame(sample, frame))
})

test_that("compact quantile pools preserve expected-hit counts", {
  frame <- data.frame(
    id = seq_len(24),
    stratum = rep(c("equal", "varying"), each = 12),
    mos = c(rep(1, 12), seq_len(12))
  )
  expect_no_warning(
    sample <- sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 5, method = "pps_multinomial", mos = mos) |>
      execute(frame, seed = 93)
  )
  stage <- digest_of(sample)$stages[[1]]
  expect_identical(stage$storage, "quantiles")
  expect_identical(stage$chance_kind, "expected_hits")
  represented <- vapply(
    split(stage$chance_distribution, stage$chance_distribution$pool_id),
    function(pool) sum(pool$chance * pool$n_units),
    numeric(1)
  )
  expect_equal(
    unname(represented[as.character(stage$pools$pool_id)]),
    stage$pools$n_expected
  )
})

test_that("digest quantile bins reject inconsistent pool sizes", {
  expect_error(
    samplyr:::digest_quantile_bins(
      chance_by_pool = list(c(0.1, 0.2)),
      pool_ids = 1L,
      pool_sizes = 3L
    ),
    class = "samplyr_error_internal"
  )
  expect_error(
    samplyr:::digest_quantile_bins(
      chance_by_pool = list(0.25, c(0.1, 0.2)),
      pool_ids = 1L,
      pool_sizes = 4L
    ),
    class = "samplyr_error_internal"
  )
})

## Fixture 4: random-size methods (expected differs from realized)

test_that("random-size stages keep target, expectation, and realization", {
  s <- sampling_design() |>
    draw(frac = 0.1, method = "bernoulli", on_empty = "silent") |>
    execute(test_frame, seed = 5)
  d <- digest_of(s)
  p <- d$stages[[1]]$pools
  expect_equal(p$n_target, 12)
  expect_equal(p$n_expected, 12)
  expect_identical(p$n_realized, nrow(s))
  expect_equal(d$stages[[1]]$pools$chance, 0.1)

  s2 <- sampling_design() |>
    draw(
      frac = 0.1,
      method = "pps_poisson",
      mos = mos,
      on_empty = "silent"
    ) |>
    execute(test_frame, seed = 5)
  p2 <- digest_of(s2)$stages[[1]]$pools
  expect_equal(p2$n_target, 12)
  expect_identical(p2$n_realized, nrow(s2))

  # A fraction is a nominal expected count and need not be an integer.
  s3 <- sampling_design() |>
    draw(frac = 0.085, method = "bernoulli", on_empty = "silent") |>
    execute(test_frame, seed = 5)
  p3 <- digest_of(s3)$stages[[1]]$pools
  expect_equal(p3$n_target, 10.2)
  expect_equal(p3$n_expected, 10.2)

  # PPS capping can keep the resolved expectation below the nominal request.
  dominant <- data.frame(id = 1:20, mos = c(100, rep(1, 19)))
  s4 <- suppressWarnings(
    sampling_design() |>
      draw(n = 5, method = "pps_poisson", mos = mos, on_empty = "silent") |>
      execute(dominant, seed = 5),
    classes = "samplyr_warning_poisson_shortfall"
  )
  p4 <- digest_of(s4)$stages[[1]]$pools
  expect_equal(p4$n_target, 5)
  expect_lt(p4$n_expected, p4$n_target)
})

## Fixture 5: with-replacement methods (expected hits, multiplicity)

test_that("with-replacement stages record expected hits and occurrences", {
  s <- sampling_design() |>
    draw(n = 15, method = "pps_multinomial", mos = mos) |>
    execute(test_frame, seed = 6)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$chance_kind, "expected_hits")
  expect_equal(st$pools$n_expected, 15, tolerance = 1e-8)
  # One trace row per draw, and occurrences count repeat hits.
  expect_identical(nrow(st$selected), 15L)
  expect_identical(st$pools$n_realized, 15L)
  hit_counts <- table(st$selected$unit_id)
  for (u in names(hit_counts)) {
    occ <- st$selected$occurrence[st$selected$unit_id == as.integer(u)]
    expect_identical(sort(occ), seq_len(hit_counts[[u]]))
  }
})

## Fixture 6: two-stage cluster (units storage, descendants, linkage)

test_that("cluster stages store the anonymous unit registry", {
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 8)
  d <- digest_of(s)

  st1 <- d$stages[[1]]
  expect_identical(st1$storage, "units")
  expect_identical(st1$unit_level, "cluster")
  expect_identical(st1$scope, "universe")
  expect_identical(nrow(st1$units), 24L)
  expect_identical(st1$units$n_descendants, rep(5L, 24))
  expect_identical(nrow(st1$selected), 8L)

  # A single universe frame resolves the 16 unselected clusters' pools too.
  st2 <- d$stages[[2]]
  expect_identical(st2$scope, "universe")
  expect_identical(nrow(st2$pools), 24L)
  executed <- st2$pools$chance_status != "design_resolved"
  expect_identical(sum(executed), 8L)
  expect_setequal(
    st2$pools$parent_unit[executed],
    st1$selected$unit_id
  )
  expect_setequal(st2$pools$parent_unit, st1$units$unit_id)
  expect_identical(st2$pools$N, rep(5L, 24))
  expect_identical(st2$pools$n_realized[executed], rep(3L, 8))
  expect_identical(st2$pools$n_realized[!executed], rep(0L, 16))
  expect_equal(st2$pools$chance, rep(3 / 5, 24))
  expect_identical(st2$pools$scope[!executed], rep("universe", 16))
})

test_that("the values of the unit registry agree with the sample weights", {
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 9)
  d <- digest_of(s)
  st1 <- d$stages[[1]]
  sel_chance <- st1$units$chance[
    match(st1$selected$unit_id, st1$units$unit_id)
  ]
  weight_chance <- 1 /
    unique(
      as.data.frame(s)[, c("cluster", ".weight_1")]
    )$.weight_1
  expect_equal(sort(sel_chance), sort(weight_chance), tolerance = 1e-10)
  # Unselected units keep their resolved first-order values.
  expect_identical(nrow(st1$units), 24L)
  expect_equal(
    sum(st1$units$chance[st1$units$pool_id == 1]),
    st1$pools$n_expected[1]
  )
})

test_that("full mode keeps the exact inclusion probabilities of units for element PPS stages", {
  s <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos) |>
    execute(test_frame, seed = 10, frame_digest = "full")
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$storage, "units")
  expect_identical(d$privacy$mode, "full")
  expect_identical(nrow(st$units), 120L)
  sel_chance <- st$units$chance[
    match(st$selected$unit_id, st$units$unit_id)
  ]
  expect_equal(sort(sel_chance), sort(1 / s$.weight), tolerance = 1e-10)
})

test_that("an element stage cannot be a parent stage", {
  # After an element stage, a following stage has no parent unit.
  frame <- data.frame(
    id = 1:200,
    region = rep(c("North", "South"), each = 100),
    value = 1
  )
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 40) |>
    add_stage() |>
    draw(n = 5)

  expect_error(
    execute(design, frame, seed = 12),
    class = "samplyr_error_stage_parent_id"
  )
})

## Fixture 8: on_empty designs (empty pools stay present)

test_that("the pool of a zero-selection realization is kept in the digest", {
  frame <- data.frame(id = 1:4, y = 1)
  s <- withr::with_seed(
    30,
    sampling_design() |>
      draw(frac = 1e-9, method = "bernoulli", on_empty = "silent") |>
      execute(frame)
  )
  expect_identical(nrow(s), 0L)
  d <- digest_of(s)
  expect_no_error(samplyr:::validate_frame_digest(d))
  p <- d$stages[[1]]$pools
  expect_identical(p$N, 4L)
  expect_identical(p$n_realized, 0L)
  expect_null(d$stages[[1]]$selected)
  fs <- frame_summary(s)
  expect_equal(fs$n_realized, 0)
})

test_that("stages not executed are absent from the digest", {
  # Stage 2 never executes, so it is absent rather than zero-filled.
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(frac = 1e-9, method = "bernoulli", on_empty = "silent") |>
    add_stage() |>
    draw(n = 2) |>
    execute(test_frame, seed = 31)
  expect_identical(nrow(s), 0L)
  d <- digest_of(s)
  expect_length(d$stages, 1)
  expect_identical(d$stages[[1]]$pools$n_realized, 0L)
})

## Fixture 9: replicates, continuation, two-phase

test_that("replicated executions share structure and split traces", {
  r <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 20) |>
    execute(test_frame, seed = 40, reps = 3)
  d <- digest_of(r)
  expect_no_error(samplyr:::validate_frame_digest(d))
  st <- d$stages[[1]]
  # Fixed-size allocation is identical across replicates, so it is kept.
  expect_identical(nrow(st$pools), 4L)
  expect_identical(st$pools$n_realized, rep(5L, 4))
  expect_identical(sort(unique(st$selected$replicate)), 1:3)
  expect_identical(nrow(st$selected), 60L)
  for (rep in 1:3) {
    expect_identical(
      sum(st$selected$replicate == rep),
      sum(r$.replicate == rep)
    )
  }
})

test_that("replicate-varying realized sizes are NA, not a guess", {
  r <- sampling_design() |>
    draw(frac = 0.1, method = "bernoulli", on_empty = "silent") |>
    execute(test_frame, seed = 41, reps = 3)
  d <- digest_of(r)
  st <- d$stages[[1]]
  expect_true(is.na(st$pools$n_realized))
  expect_equal(st$pools$n_target, 12)
  counts <- table(factor(st$selected$replicate, levels = 1:3))
  expect_identical(
    as.integer(counts),
    as.integer(table(factor(r$.replicate, levels = 1:3)))
  )
})

test_that("replicated multistage digests keep the shared stage prefix", {
  # Later-stage pools are replicate-specific, so only stage 1 is kept.
  r <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 70, reps = 2)
  d <- digest_of(r)
  expect_no_error(samplyr:::validate_frame_digest(d))
  expect_identical(d$status, "partial")
  expect_length(d$stages, 1)
  st <- d$stages[[1]]
  expect_identical(st$storage, "units")
  expect_identical(sort(unique(st$selected$replicate)), 1:2)
  expect_identical(nrow(st$selected), 16L)
})

test_that("a continuation extends the prior digest with linked stages", {
  part <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 42, stages = 1)
  d1 <- digest_of(part)
  expect_length(d1$stages, 1)
  # Selected cluster keys are recorded for continuation linkage.
  expect_true("key" %in% names(d1$stages[[1]]$selected))

  cont <- part |> execute(test_frame, seed = 43)
  d <- digest_of(cont)
  expect_no_error(samplyr:::validate_frame_digest(d))
  expect_length(d$stages, 2)
  expect_identical(d$stages[[1]]$pools, d1$stages[[1]]$pools)
  expect_identical(d$stages[[1]]$units, d1$stages[[1]]$units)
  expect_setequal(
    d$stages[[2]]$pools$parent_unit,
    d1$stages[[1]]$selected$unit_id
  )
  expect_identical(d$stages[[2]]$scope, "eligible")
  # One frame, supplied twice, recorded once.
  expect_length(d$frames, 1)
  fs <- frame_summary(cont)
  expect_equal(fs$n_realized, c(8, 24))
})

test_that("a replicated continuation keeps the prior manifest as partial", {
  part <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 80, stages = 1, reps = 2)
  cont <- part |> execute(test_frame, seed = 81)
  d <- digest_of(cont)
  expect_false(is.null(d))
  expect_identical(d$status, "partial")
  # The continued stages are replicate-specific and are not manufactured.
  expect_length(d$stages, 1)
  expect_no_error(samplyr:::validate_frame_digest(d))
})

test_that("a continuation without a prior digest records none", {
  part <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 44, stages = 1, frame_digest = "none")
  cont <- part |> execute(test_frame, seed = 45)
  expect_null(digest_of(cont))
})

test_that("a modified input sample does not extend its stale digest", {
  part <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 46, stages = 1)
  part$.weight <- part$.weight * 2
  cont <- suppressWarnings(
    part |> execute(test_frame, seed = 47),
    classes = "samplyr_warning_modified_sample"
  )
  expect_null(digest_of(cont))
})

test_that("a second phase records the phase-1 sample as its universe", {
  p1 <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 40) |>
    execute(test_frame, seed = 48)
  p2 <- sampling_design() |>
    draw(n = 10) |>
    execute(p1, seed = 49)
  d <- digest_of(p2)
  expect_no_error(samplyr:::validate_frame_digest(d))
  expect_identical(d$frames[[1]]$n_rows, 40L)
  expect_identical(d$stages[[1]]$scope, "universe")
  expect_identical(d$stages[[1]]$pools$N, 40L)
  expect_identical(d$stages[[1]]$pools$n_realized, 10L)
})

## Fixture 10: registered custom methods

test_that("the resolved inclusion probabilities of custom WOR methods are recorded", {
  on.exit(sondage::unregister_method("digest_wor"), add = TRUE)
  # Deterministic: always selects the n units with the largest values.
  sondage::register_method(
    "digest_wor",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      order(pik, decreasing = TRUE)[seq_len(n)]
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "pps_digest_wor", mos = mos) |>
    execute(test_frame, seed = 50, frame_digest = "full")
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$chance_kind, "inclusion_probability")
  expect_identical(st$storage, "units")
  # The recorded first-order values are exactly those passed to the registered
  # method.
  expect_equal(
    st$units$chance,
    sondage::inclusion_prob(test_frame$mos, 10),
    tolerance = 1e-12
  )
  expect_setequal(
    st$selected$unit_id,
    order(st$units$chance, decreasing = TRUE)[1:10]
  )
  expect_equal(st$pools$n_expected, 10, tolerance = 1e-8)
})

test_that("custom WR methods record expected hits", {
  on.exit(sondage::unregister_method("digest_wr"), add = TRUE)
  sondage::register_method(
    "digest_wr",
    "wr",
    sample_fn = function(hits, n = NULL, prn = NULL, ...) {
      sample.int(length(hits), size = n, replace = TRUE, prob = hits)
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 12, method = "pps_digest_wr", mos = mos) |>
    execute(test_frame, seed = 51)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$chance_kind, "expected_hits")
  expect_equal(st$pools$n_expected, 12, tolerance = 1e-8)
  expect_identical(nrow(st$selected), 12L)
  expect_true(all(st$selected$occurrence >= 1))
})

test_that("custom random-size methods retain their nominal target", {
  on.exit(sondage::unregister_method("digest_rand"), add = TRUE)
  sondage::register_method(
    "digest_rand",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      which(runif(length(pik)) < pik)
    },
    fixed_size = FALSE,
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 20, method = "pps_digest_rand", mos = mos, on_empty = "silent") |>
    execute(test_frame, seed = 52)
  d <- digest_of(s)
  p <- d$stages[[1]]$pools
  expect_equal(p$n_target, 20)
  expect_identical(p$n_realized, nrow(s))
})

test_that("the inclusion probabilities and diagnostics of custom balanced methods are recorded", {
  on.exit(sondage::unregister_method("digest_bal"), add = TRUE)
  # Delegates to the cube landing so it behaves like a real method.
  sondage::register_method(
    "digest_bal",
    "balanced",
    sample_fn = function(pik, aux = NULL, spread = NULL, ...) {
      sondage::balanced_wor(pik, aux = aux)$sample
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 12, method = "balanced_digest_bal", mos = mos, aux = y) |>
    execute(test_frame, seed = 53)
  d <- digest_of(s)
  st <- d$stages[[1]]
  expect_identical(st$chance_kind, "inclusion_probability")
  bal <- st$diagnostics$balance
  expect_identical(bal$term, "y")
  expect_equal(bal$target, sum(test_frame$y))
  expect_equal(bal$residual, bal$realized - bal$target)
})

test_that("custom cluster selection keeps registry and linkage", {
  on.exit(sondage::unregister_method("digest_wor"), add = TRUE)
  sondage::register_method(
    "digest_wor",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      order(pik, decreasing = TRUE)[seq_len(n)]
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_digest_wor", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 54)
  d <- digest_of(s)
  st1 <- d$stages[[1]]
  expect_identical(st1$storage, "units")
  expect_identical(nrow(st1$units), 24L)
  # For registered methods, samplyr computes the values of unreached pools.
  p2 <- d$stages[[2]]$pools
  expect_setequal(
    p2$parent_unit[p2$chance_status != "design_resolved"],
    st1$selected$unit_id
  )
  for (pool in 1:4) {
    in_pool <- st1$units$pool_id == pool
    top2 <- st1$units$unit_id[in_pool][
      order(st1$units$chance[in_pool], decreasing = TRUE)[1:2]
    ]
    sel <- st1$selected$unit_id[st1$selected$pool_id == pool]
    expect_setequal(sel, top2)
  }
})

## Design-resolved universe expansion: guards

test_that("expansion requires a resolvable design", {
  # Allocation needs stratum statistics the resolution does not replay.
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 6) |>
    add_stage() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 3) |>
    execute(test_frame, seed = 20)
  st2 <- digest_of(s)$stages[[2]]
  expect_identical(st2$scope, "eligible")
  expect_true(all(st2$pools$chance_status != "design_resolved"))
})

test_that("expansion requires a single universe frame", {
  frame2 <- test_frame
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, frame2[frame2$stratum != "Z", ], seed = 21)
  st2 <- digest_of(s)$stages[[2]]
  # Equal content shares one registry record, but a different frame does not.
  frame3 <- test_frame
  frame3$extra <- 1
  s2 <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, frame3, seed = 21)
  st2b <- digest_of(s2)$stages[[2]]
  expect_identical(st2b$scope, "eligible")
  expect_identical(st2$scope, "universe")
})

test_that("expansion stops behind a with-replacement parent stage", {
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 4, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(test_frame, seed = 22)
  st2 <- digest_of(s)$stages[[2]]
  expect_true(all(st2$pools$chance_status != "design_resolved"))
})

test_that("resolved expansion is observational", {
  d <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3)
  none <- execute(d, test_frame, seed = 23, frame_digest = "none")
  summ <- execute(d, test_frame, seed = 23, frame_digest = "summary")
  expect_identical(strip_to_data(none), strip_to_data(summ))
})

## sample_row locator and parent_occurrence

test_that("the final-stage trace records a verified sample_row", {
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(test_frame, seed = 24)
  sel <- digest_of(s)$stages[[2]]$selected
  expect_identical(sel$sample_row, seq_len(nrow(s)))
  # Each trace row lands on the sample row of its pool's parent cluster.
  d <- digest_of(s)
  key_of_unit <- d$stages[[1]]$selected$key[
    match(
      d$stages[[2]]$pools$parent_unit[
        match(sel$pool_id, d$stages[[2]]$pools$pool_id)
      ],
      d$stages[[1]]$selected$unit_id
    )
  ]
  expect_identical(as.character(s$cluster[sel$sample_row]), key_of_unit)

  s1 <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 40) |>
    execute(test_frame, seed = 25)
  sel1 <- digest_of(s1)$stages[[1]]$selected
  expect_identical(sel1$sample_row, seq_len(nrow(s1)))
})

test_that("no sample_row is recorded for cluster-final stages", {
  s <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 6) |>
    execute(test_frame, seed = 26)
  expect_false(
    "sample_row" %in% names(digest_of(s)$stages[[1]]$selected)
  )
})

test_that("pools under a with-replacement parent record the occurrence", {
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(test_frame, seed = 27)
  d <- digest_of(s)
  st1 <- d$stages[[1]]
  st2 <- d$stages[[2]]
  # One stage-2 pool per selected draw, not per distinct parent.
  expect_identical(nrow(st2$pools), 6L)
  expect_true("parent_occurrence" %in% names(st2$pools))
  # parent_occurrence is the draw index (the sample's .draw_k).
  expect_setequal(
    paste(st2$pools$parent_unit, st2$pools$parent_occurrence),
    paste(st1$selected$unit_id, seq_len(nrow(st1$selected)))
  )
})

## Fixture 11: balanced and spatial diagnostics

test_that("cube stages record balance targets and residuals", {
  s <- sampling_design() |>
    draw(n = 20, method = "cube", mos = mos, aux = y) |>
    execute(test_frame, seed = 60)
  d <- digest_of(s)
  bal <- d$stages[[1]]$diagnostics$balance
  expect_identical(
    names(bal),
    c("pool_id", "term", "target", "realized", "residual")
  )
  expect_equal(bal$target, sum(test_frame$y))
  # The realized value is the HT estimate from the recorded selection.
  expect_equal(bal$realized, sum(s$y * s$.weight), tolerance = 1e-8)
})

test_that("stratified cluster cube balances on cluster totals", {
  s <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "cube", mos = mos, aux = y) |>
    execute(test_frame, seed = 61)
  d <- digest_of(s)
  bal <- d$stages[[1]]$diagnostics$balance
  expect_identical(nrow(bal), 4L)
  expect_equal(
    bal$target,
    vapply(
      c("A", "B", "C", "D"),
      function(h) {
        sum(test_frame$y[test_frame$stratum == h])
      },
      numeric(1)
    ),
    ignore_attr = TRUE
  )
})

test_that("bound() constraints record expected, bounds, and realized", {
  s <- sampling_design() |>
    draw(n = 20, method = "cube", mos = mos, aux = c(y, bound(stratum))) |>
    execute(test_frame, seed = 62)
  d <- digest_of(s)
  bounds <- d$stages[[1]]$diagnostics$bounds
  expect_identical(
    names(bounds),
    c(
      "pool_id",
      "term",
      "level",
      "expected",
      "lower",
      "upper",
      "realized",
      "satisfied"
    )
  )
  expect_identical(bounds$term, rep("stratum", 4))
  expect_setequal(bounds$level, c("A", "B", "C", "D"))
  expect_true(all(bounds$satisfied))
  expect_true(all(
    bounds$realized >= bounds$lower &
      bounds$realized <= bounds$upper
  ))
  for (h in c("A", "B", "C", "D")) {
    expect_identical(
      bounds$realized[bounds$level == h],
      sum(s$stratum == h)
    )
  }
})

test_that("spatial stages record coordinate metadata, not coordinates", {
  frame <- test_frame
  set.seed(99)
  frame$lon <- runif(120)
  frame$lat <- runif(120)
  frame$lat[2] <- frame$lat[1]
  frame$lon[2] <- frame$lon[1]
  s <- sampling_design() |>
    draw(n = 15, method = "lpm2", mos = mos, spread = c(lon, lat)) |>
    execute(frame, seed = 63)
  d <- digest_of(s)
  sp <- d$stages[[1]]$diagnostics$spatial
  expect_identical(sp$variables, c("lon", "lat"))
  expect_identical(sp$dimensions, 2L)
  expect_equal(sp$ranges$min, c(min(frame$lon), min(frame$lat)))
  expect_equal(sp$ranges$max, c(max(frame$lon), max(frame$lat)))
  expect_identical(sp$n_duplicate_coordinates, 1L)
  expect_null(d$stages[[1]]$units)
  expect_false(any(c("lon", "lat") %in% names(d$stages[[1]]$pools)))
})

## Fixture 7: synthetic three-stage reference (helper-fixtures.R)

test_that("the synthetic three-stage design yields the expected scope chain", {
  frame <- synth_three_stage_frame()
  # One stage-3 village has fewer units than the sample size, which caps a pool.
  s <- suppressWarnings(
    synth_three_stage_design() |> execute(frame, seed = 7),
    classes = "samplyr_warning_size_capped"
  )

  n_districts <- length(unique(frame$district))
  n_villages <- length(unique(frame$village))
  whole_takes <- sum(table(frame$village) <= 3L)

  fu <- frame_summary(s, scope = "universe")
  expect_equal(fu$N, c(n_districts, n_villages, nrow(frame)))
  expect_equal(fu$n_realized, c(6, 24, nrow(s)))
  expect_identical(fu$scope, rep("universe", 3))

  d <- digest_of(s)
  st2 <- d$stages[[2]]
  st3 <- d$stages[[3]]
  # Two executed pools per selected district, never merged across parents.
  executed2 <- st2$pools$chance_status != "design_resolved"
  expect_identical(
    as.integer(table(st2$pools$parent_unit[executed2])),
    rep(2L, 6)
  )
  expect_identical(nrow(st2$units), n_villages)
  expect_identical(nrow(st3$pools), n_villages)
  expect_identical(sum(st3$pools$chance >= 1 - 1e-9), whole_takes)
  # Descendant counts are ultimate frame rows at every cluster stage.
  expect_identical(sum(d$stages[[1]]$units$n_descendants), nrow(frame))
  expect_identical(sum(st2$units$n_descendants), nrow(frame))
  expect_identical(st3$selected$sample_row, seq_len(nrow(s)))
})

## Fixture 10b: probabilities declarations (sondage >= 0.8.7)

test_that("an unknown-probabilities method is rejected by draw()", {
  on.exit(sondage::unregister_method("weight_only"), add = TRUE)
  # Treats pik as a selection weight, so 1/pik design weights are biased.
  sondage::register_method(
    "weight_only",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      sample.int(length(pik), size = n, prob = pik)
    },
    probabilities = "unknown"
  )
  cnd <- expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_weight_only", mos = mos),
    class = "samplyr_error_unknown_probabilities"
  )
  expect_match(
    conditionMessage(cnd),
    "sondage::unregister_method(\"weight_only\")",
    fixed = TRUE
  )

  # The recovery in the message gives a design that draw() accepts.
  sondage::unregister_method("weight_only")
  sondage::register_method(
    "weight_only",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      sample.int(length(pik), size = n, prob = pik)
    },
    probabilities = "approximate"
  )
  expect_s3_class(
    sampling_design() |> draw(n = 10, method = "pps_weight_only", mos = mos),
    "sampling_design"
  )
})

test_that("the recovery of an unknown-probabilities WR method works", {
  on.exit(sondage::unregister_method("weight_only_wr"), add = TRUE)
  # A with-replacement sampler receives the expected hits, not pik.
  sampler <- function(hits, n = NULL, prn = NULL, ...) {
    sample.int(length(hits), size = n, replace = TRUE, prob = hits)
  }
  sondage::register_method(
    "weight_only_wr",
    "wr",
    sample_fn = sampler,
    probabilities = "unknown"
  )
  build <- function() {
    sampling_design() |>
      draw(n = 5, method = "pps_weight_only_wr", mos = size)
  }
  cnd <- expect_error(build(), class = "samplyr_error_unknown_probabilities")
  msg <- cli::ansi_strip(conditionMessage(cnd))
  expect_match(msg, "expected numbers of hits it receives", fixed = TRUE)
  expect_no_match(msg, "`pik`", fixed = TRUE)
  expect_match(
    msg,
    "sondage::unregister_method(\"weight_only_wr\")",
    fixed = TRUE
  )

  sondage::unregister_method("weight_only_wr")
  sondage::register_method(
    "weight_only_wr",
    "wr",
    sample_fn = sampler,
    probabilities = "exact"
  )
  s <- execute(build(), data.frame(id = 1:6, size = 1:6), seed = 12)
  expect_identical(nrow(s), 5L)
})

test_that("a declared exact tier records pik", {
  on.exit(sondage::unregister_method("declared_exact"), add = TRUE)
  sondage::register_method(
    "declared_exact",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      order(pik, decreasing = TRUE)[seq_len(n)]
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "pps_declared_exact", mos = mos) |>
    execute(test_frame, seed = 55, frame_digest = "full")
  st <- digest_of(s)$stages[[1]]
  expect_false(identical(unique(st$pools$chance_status), "unavailable"))
  expect_equal(
    st$units$chance,
    sondage::inclusion_prob(test_frame$mos, 10),
    tolerance = 1e-12
  )
})

test_that("digest stages record the probabilities tier", {
  s <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_sps", mos = mos) |>
    add_stage("Units") |>
    draw(n = 3) |>
    execute(test_frame, seed = 21)
  d <- samplyr::get_frame_digest(s)
  expect_identical(d$stages[[1]]$probabilities, "approximate")
  expect_identical(d$stages[[2]]$probabilities, "exact")

  fs <- frame_summary(s)
  expect_identical(fs$probabilities, c("approximate", "exact"))
})

## Grouping frame rows for the universe expansion

test_that("rows group by value, and values that print alike share a group", {
  df <- data.frame(x = c(2, 0.1 + 0.2, 1, 0.3, 2, 0.1 + 0.2))
  grouped <- group_rows_by_key(df, function(k) as.character(k$x))
  expect_identical(grouped$key, c("2", "0.3", "1"))
  expect_identical(grouped$rows, list(c(1L, 5L), c(2L, 4L, 6L), 3L))
})

test_that("the digest of a stage sampled within PSUs under a certainty plan is kept without a warning", {
  plan <- certainty_plan_fixture()
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    draw(n = plan)
  expect_no_warning(
    s <- execute(design, certainty_element_frame(), seed = 3)
  )
  digest <- attr(s, "metadata")$frame_digest
  expect_length(digest$stages, 2L)
  expect_identical(digest$stages[[2]]$scope, "eligible")
})

test_that("the inclusion probability of each unit is computed in unselected cluster pools of unequal size", {
  households <- c(3L, 5L, 4L, 6L, 3L, 5L)
  frame <- data.frame(psu = rep(seq_along(households), households * 2))
  frame$hh <- unlist(lapply(households, function(h) rep(seq_len(h), each = 2)))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2)
  s <- execute(design, frame, seed = 1)
  stage <- attr(s, "metadata")$frame_digest$stages[[2]]
  resolved <- stage$pools[stage$pools$chance_status == "design_resolved", ]
  expect_identical(nrow(resolved), 4L)
  units <- stage$units[stage$units$pool_id %in% resolved$pool_id, ]
  size <- resolved$N[match(units$pool_id, resolved$pool_id)]
  expect_identical(sort(resolved$N), sort(households[-unique(s$psu)]))
  expect_equal(units$chance, 2 / size)
  expect_identical(
    units$unit_order,
    unlist(
      lapply(split(units$unit_order, units$pool_id), seq_along),
      use.names = FALSE
    )
  )
  expect_true(all(units$unit_order <= size))
  expect_identical(units$n_descendants, rep(2L, nrow(units)))
})

## Key text. A round double prints as 1e+05 under the default scipen, while
## the integer of the same value prints as 100000, so keys built with
## as.character() depended on the storage and on getOption("scipen").

test_that("key text is plain digits regardless of the storage and scipen", {
  for (scipen in c(0, 100, -9)) {
    withr::local_options(scipen = scipen)
    expect_identical(
      key_value_text(c(100000, 2e5, 1e6, -0, 2^53)),
      c("100000", "200000", "1000000", "0", "9007199254740992"),
      label = scipen
    )
    expect_identical(
      key_value_text(c(100000L, NA)),
      c("100000", NA),
      label = scipen
    )
    expect_identical(
      key_value_text(c(0.1 + 0.2, 123.456, 2^53 + 2, 1e20)),
      c("0.3", "123.456", "9.00719925474099e+15", "1e+20"),
      label = scipen
    )
    # NaN stays a value distinct from NA, and Inf keeps its sign.
    expect_identical(
      key_value_text(c(NA, NaN, Inf, -Inf)),
      c(NA, "NaN", "Inf", "-Inf"),
      label = scipen
    )
  }
  skip_if_not_installed("bit64")
  skip_if_not_installed("haven")
  expect_identical(key_value_text(bit64::as.integer64("100000")), "100000")
  expect_identical(
    key_value_text(haven::labelled(c(1e5, 2.5))),
    c("100000", "2.5")
  )
  expect_identical(
    key_value_text(haven::labelled_spss(c(1e5, 2e5), na_values = 1e5)),
    c(NA, "200000")
  )
})

test_that("an integer stage 1 and a double stage 2 record one digest", {
  frame1 <- data.frame(
    psu_id = 100000L:100005L,
    region = rep(c(100000L, 200000L), 3)
  )
  frame2 <- data.frame(
    psu_id = rep(as.double(100000:100005), each = 10L),
    region = rep(rep(c(1e5, 2e5), 3), each = 10L),
    unit_id = seq_len(60L)
  )
  as_integer <- frame2
  as_integer$psu_id <- as.integer(frame2$psu_id)
  as_integer$region <- as.integer(frame2$region)
  plain <- sampling_design() |>
    add_stage() |>
    cluster_by(psu_id) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 4)
  # A stratified stage 1 keys stage 2's pools by two columns.
  stratified <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(psu_id) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 4)
  withr::local_options(scipen = 0)
  for (design in list(plain = plain, stratified = stratified)) {
    expect_no_warning(mixed <- execute(design, list(frame1, frame2), seed = 1))
    same <- execute(design, list(frame1, as_integer), seed = 1)
    expect_false(is.null(get_frame_digest(mixed)))
    expect_identical(mixed$unit_id, same$unit_id)
    expect_identical(
      unclass(get_frame_digest(mixed))$stages,
      unclass(get_frame_digest(same))$stages
    )
  }
})

test_that("whole doubles up to 2^53 are distinct keys at every digit", {
  # Sixteen digits, which as.character() would write alike.
  frame <- data.frame(cl = rep(1e15 + 1:4, each = 5), id = 1:20)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  s <- execute(design, frame, seed = 1, frame_digest = "full")
  expect_identical(length(unique(s$cl)), 2L)
  expect_identical(vctrs::vec_count(s$cl)$count, c(2L, 2L))
  expect_false(is.null(get_frame_digest(s)))
  # Beyond 2^53, values equal to 15 digits are still an error.
  frame$cl <- rep(1e16 + 2 * (1:4), each = 5)
  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
})

test_that("an occasion is drawn identically regardless of the scipen of the master", {
  psu <- data.frame(
    psu_id = 1e5 * (1:12),
    size = rep(c(10, 12, 9), 4),
    region = rep(c(1e5, 2e5), 6)
  )
  el <- data.frame(
    psu_id = rep(psu$psu_id, psu$size),
    unit_id = seq_len(sum(psu$size))
  )
  plain <- sampling_design() |>
    add_stage() |>
    cluster_by(psu_id) |>
    draw(n = 3, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 4)
  # A stratified master keys its cohorts' pools by the strata too.
  stratified <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(psu_id) |>
    draw(n = 2, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 4)
  rotation <- data.frame(
    panel = rep(1:2, times = 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  occasion <- function(design, master_scipen, occasion_scipen) {
    master <- withr::with_options(
      list(scipen = master_scipen),
      execute(
        design,
        list(psu, el),
        seed = 1,
        panels = rotation,
        frame_digest = "full"
      )
    )
    withr::with_options(
      list(scipen = occasion_scipen),
      list(master = master, occasion = execute(master, period = 1))
    )
  }
  for (kind in c("plain", "stratified")) {
    design <- list(plain = plain, stratified = stratified)[[kind]]
    reference <- occasion(design, 0, 0)
    expect_gt(nrow(reference$occasion), 0)
    for (pair in list(c(100, 0), c(0, 100))) {
      label <- paste(kind, paste(pair, collapse = " then "))
      got <- occasion(design, pair[1], pair[2])
      expect_identical(
        got$occasion$.sample_id,
        reference$occasion$.sample_id,
        label = label
      )
      expect_equal(
        got$occasion$.weight,
        reference$occasion$.weight,
        label = label
      )
      expect_identical(
        get_frame_digest(got$master),
        get_frame_digest(reference$master),
        label = label
      )
    }
  }
})
