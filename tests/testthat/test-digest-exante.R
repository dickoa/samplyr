# The ex-ante digest: resolved from (design, frame) without drawing,
# mirroring what execution would resolve. The card built on it lives
# in the samplens package.

exante_two_stage <- function() {
  sampling_design("Two-stage") |>
    add_stage("Clusters") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage("Units") |>
    draw(n = 3)
}

test_that("the preview has the first-order values and pools that execution records", {
  design <- exante_two_stage()
  d <- samplyr::exante_digest(design, test_frame)
  expect_identical(d$status, "complete")
  expect_identical(length(d$stages), 2L)
  expect_identical(d$frames[[1]]$n_rows, 120L)

  st1 <- d$stages[[1]]
  expect_identical(st1$scope, "universe")
  expect_identical(st1$storage, "units")
  expect_identical(nrow(st1$pools), 4L)
  expect_identical(nrow(st1$units), 24L)
  expect_identical(unique(st1$pools$chance_status), "design_resolved")
  expect_identical(sum(st1$pools$n_realized), 0L)
  expect_null(st1$selected)

  # Brewer's values are the inclusion probabilities of six clusters at n = 2.
  cl_mos <- test_frame$mos[seq(1, 120, by = 5)]
  for (p in 1:4) {
    u <- st1$units[st1$units$pool_id == p, ]
    expect_equal(
      u$chance,
      sondage::inclusion_prob(cl_mos[(p - 1) * 6 + 1:6], 2),
      tolerance = 1e-12
    )
    expect_identical(u$n_descendants, rep(5L, 6))
  }

  # Stage 2: one pool per cluster, constant 3/5, in stage-1 unit order.
  st2 <- d$stages[[2]]
  expect_identical(st2$storage, "constant")
  expect_identical(nrow(st2$pools), 24L)
  expect_equal(st2$pools$chance, rep(3 / 5, 24))
  expect_equal(st2$pools$n_target, rep(3, 24))
  expect_identical(st2$pools$parent_unit, st1$units$unit_id)

  # The executed digest agrees pool for pool, up to unit order.
  s <- design |> execute(test_frame, seed = 8)
  ed <- samplyr::get_frame_digest(s)
  expect_equal(
    sort(ed$stages[[1]]$units$chance),
    sort(st1$units$chance),
    tolerance = 1e-12
  )
  est2 <- ed$stages[[2]]$pools
  expect_equal(
    sort(paste(est2$N, est2$n_target, round(est2$n_expected, 9))),
    sort(paste(
      st2$pools$N,
      st2$pools$n_target,
      round(st2$pools$n_expected, 9)
    ))
  )
})

test_that("stratum allocation and per-stratum sizes are replayed", {
  d_alloc <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 40) |>
    samplyr::exante_digest(test_frame)
  st <- d_alloc$stages[[1]]
  expect_identical(st$storage, "constant")
  expect_equal(st$pools$n_target, rep(10, 4))
  expect_equal(st$pools$chance, rep(1 / 3, 4))
  expect_equal(sum(st$pools$n_expected), 40)
  ed <- samplyr::get_frame_digest(fix_strat_prop)
  expect_equal(st$pools$n_target, ed$stages[[1]]$pools$n_target)

  d_named <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(A = 5, B = 10, C = 15, D = 20)) |>
    samplyr::exante_digest(test_frame)
  pools <- d_named$stages[[1]]$pools
  expect_equal(
    pools$n_target[match(c("A", "B", "C", "D"), as.character(pools$stratum))],
    c(5, 10, 15, 20)
  )

  d_df <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = data.frame(stratum = c("A", "B", "C", "D"), n = c(4, 6, 8, 12))) |>
    samplyr::exante_digest(test_frame)
  expect_equal(sum(d_df$stages[[1]]$pools$n_target), 30)
})

test_that("varying first-order values of elements are stored as quantiles", {
  design <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos)
  d <- samplyr::exante_digest(design, test_frame)
  st <- d$stages[[1]]
  expect_identical(st$storage, "quantiles")
  expect_identical(unique(st$pools$chance_status), "design_resolved")
  dist <- st$chance_distribution
  expect_identical(sum(dist$n_units), 120L)
  expect_equal(sum(dist$chance * dist$n_units), 10, tolerance = 1e-9)

  # Deterministic values: the executed digest binned the same vector.
  ed <- samplyr::get_frame_digest(fix_pps_brewer)
  expect_equal(
    dist$chance,
    ed$stages[[1]]$chance_distribution$chance,
    tolerance = 1e-12
  )
  expect_identical(dist$n_units, ed$stages[[1]]$chance_distribution$n_units)
})

test_that("ex-ante mixed compact and varying pools preserve pool sizes", {
  frame <- data.frame(
    id = seq_len(24),
    stratum = rep(c("equal", "varying"), each = 12),
    mos = c(rep(1, 12), seq_len(12))
  )
  digest <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 4, method = "pps_brewer", mos = mos) |>
    samplyr::exante_digest(frame)

  stage <- digest$stages[[1]]
  counts <- tapply(
    stage$chance_distribution$n_units,
    stage$chance_distribution$pool_id,
    sum
  )
  expect_identical(
    unname(as.integer(counts[as.character(stage$pools$pool_id)])),
    stage$pools$N
  )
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

test_that("designs with certainty units or drawn with replacement are resolved before the draw", {
  frame_cert <- data.frame(
    cluster = rep(sprintf("c%d", 1:5), each = 2),
    mos = rep(c(1000, 10, 10, 10, 10), each = 2)
  )
  d <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_systematic", mos = mos) |>
    samplyr::exante_digest(frame_cert)
  u <- d$stages[[1]]$units
  expect_identical(u$is_certainty, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(sum(u$chance), 2, tolerance = 1e-9)

  d_wr <- sampling_design() |>
    draw(n = 15, method = "pps_multinomial", mos = mos) |>
    samplyr::exante_digest(test_frame)
  st <- d_wr$stages[[1]]
  expect_identical(st$chance_kind, "expected_hits")
  expect_equal(sum(st$pools$n_expected), 15, tolerance = 1e-9)
})

test_that("a design whose pools depend on the realization is rejected", {
  wr_parent <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 4, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2)
  expect_error(
    samplyr::exante_digest(wr_parent, test_frame),
    class = "samplyr_error_exante_unsupported"
  )

  # The preview stops with an error on an unexecutable design, with the class
  # of execute().
  element_parent <- sampling_design() |>
    add_stage() |>
    draw(n = 50) |>
    add_stage() |>
    draw(n = 10)
  expect_error(
    samplyr::exante_digest(element_parent, test_frame),
    class = "samplyr_error_stage_parent_id"
  )
  expect_error(
    execute(element_parent, test_frame, seed = 1),
    class = "samplyr_error_stage_parent_id"
  )

  expect_error(
    samplyr::exante_digest(sampling_design(), test_frame),
    class = "samplyr_error_exante_unsupported"
  )

  missing_col <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = not_there)
  expect_error(
    samplyr::exante_digest(missing_col, test_frame),
    "not_there",
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("a second-phase design is resolved before the draw on a first-phase sample", {
  phase1 <- sampling_design() |>
    draw(n = 60) |>
    execute(test_frame, seed = 1)
  d <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 20) |>
    samplyr::exante_digest(phase1)
  st <- d$stages[[1]]
  expect_identical(d$frames[[1]]$n_rows, 60L)
  expect_equal(sum(st$pools$N), 60L)
  expect_equal(sum(st$pools$n_target), 20)
})

test_that("the synthetic three-stage design is resolved before the draw", {
  frame <- synth_three_stage_frame()
  design <- synth_three_stage_design()
  d <- samplyr::exante_digest(design, frame)

  expect_identical(
    nrow(d$stages[[1]]$units),
    length(unique(frame$district))
  )
  expect_identical(
    nrow(d$stages[[2]]$units),
    length(unique(frame$village))
  )
  expect_identical(sum(d$stages[[1]]$units$n_descendants), nrow(frame))
  expect_equal(sum(d$stages[[1]]$pools$n_expected), 6)
  # Every compound of a village with at most 3 compounds is a certainty.
  expect_identical(
    sum(d$stages[[3]]$pools$chance >= 1 - 1e-9),
    sum(table(frame$village) <= 3L)
  )

  # Stage 3 has the same capped pool as the executed-digest fixture.
  s <- suppressWarnings(
    design |> execute(frame, seed = 7),
    classes = "samplyr_warning_size_capped"
  )
  ed <- samplyr::get_frame_digest(s)
  expect_equal(
    sort(d$stages[[2]]$units$chance),
    sort(ed$stages[[2]]$units$chance),
    tolerance = 1e-9
  )
  expect_equal(
    sort(round(d$stages[[3]]$pools$n_expected, 9)),
    sort(round(ed$stages[[3]]$pools$n_expected, 9))
  )
})

test_that("the ex-ante digest depends on the declared probabilities tier", {
  on.exit(sondage::unregister_method("exante_exact"), add = TRUE)
  on.exit(sondage::unregister_method("exante_weight"), add = TRUE)
  sondage::register_method(
    "exante_exact",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      order(pik, decreasing = TRUE)[seq_len(n)]
    },
    probabilities = "exact"
  )
  sondage::register_method(
    "exante_weight",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      sample.int(length(pik), size = n, prob = pik)
    },
    probabilities = "unknown"
  )

  d <- sampling_design() |>
    draw(n = 10, method = "pps_exante_exact", mos = mos) |>
    samplyr::exante_digest(test_frame)
  dist <- d$stages[[1]]$chance_distribution
  expect_equal(sum(dist$chance * dist$n_units), 10, tolerance = 1e-9)

  # draw() stops with an error on a method of unknown probabilities before the
  # digest.
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_exante_weight", mos = mos),
    class = "samplyr_error_unknown_probabilities"
  )
})

test_that("the ex-ante digest records the probabilities tier", {
  design <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_pareto", mos = mos) |>
    add_stage("Units") |>
    draw(n = 3)
  d <- samplyr::exante_digest(design, test_frame)
  expect_identical(d$stages[[1]]$probabilities, "approximate")
  expect_identical(d$stages[[2]]$probabilities, "exact")
})

## frame_summary(design, frame): the ex-ante preview

test_that("a preview reports what the design would do, without drawing", {
  design <- exante_two_stage()
  preview <- frame_summary(design, test_frame, detail = "stage")
  recorded <- frame_summary(
    execute(design, test_frame, seed = 8),
    detail = "stage"
  )

  expect_s3_class(preview, "tbl_df")
  expect_identical(names(preview), names(recorded))
  expect_identical(
    vapply(preview, class, character(1)),
    vapply(recorded, class, character(1))
  )
  expect_equal(preview$N, recorded$N)
  expect_equal(preview$n_target, recorded$n_target)
  expect_equal(preview$n_expected, recorded$n_expected)

  # No realization exists, so these are NA rather than a measured zero.
  expect_true(all(is.na(preview$n_realized)))
  expect_true(all(is.na(preview$realized_sampling_rate)))
  expect_false(anyNA(recorded$n_realized))

  # The same holds at the pool and unit detail levels.
  pool_preview <- frame_summary(design, test_frame, detail = "pool")
  pool_recorded <- frame_summary(
    execute(design, test_frame, seed = 8),
    detail = "pool"
  )
  expect_identical(names(pool_preview), names(pool_recorded))
  expect_true(all(is.na(pool_preview$n_realized)))
  expect_true(all(is.na(pool_preview$realized_sampling_rate)))
  expect_false(anyNA(pool_recorded$n_realized))

  unit_preview <- frame_summary(design, test_frame, detail = "unit")
  unit_recorded <- frame_summary(
    execute(design, test_frame, seed = 8),
    detail = "unit"
  )
  expect_identical(names(unit_preview), names(unit_recorded))
  expect_true(nrow(unit_preview) > 0)
  expect_true(all(is.na(unit_preview$is_selected)))
  expect_true(all(is.na(unit_preview$n_hits)))
  expect_false(anyNA(unit_recorded$is_selected))
})

test_that("a preview selects no unit and leaves .Random.seed unchanged", {
  design <- exante_two_stage()

  # No withr::with_seed(), which restores the stream and would hide an advance.
  set.seed(99)
  invisible(stats::runif(1))
  before <- .Random.seed
  invisible(frame_summary(design, test_frame, detail = "pool"))
  expect_identical(before, .Random.seed)

  # When no seed exists, none is created.
  if (exists(".Random.seed", envir = globalenv())) {
    rm(".Random.seed", envir = globalenv())
  }
  invisible(frame_summary(design, test_frame, detail = "pool"))
  expect_false(exists(".Random.seed", envir = globalenv()))

  # The inputs are left as they were.
  frame_before <- test_frame
  design_before <- design
  invisible(frame_summary(design, test_frame))
  expect_identical(frame_before, test_frame)
  expect_identical(design_before, design)
})

test_that("a multistage stage row is the expected size, not the candidate total", {
  frame <- data.frame(
    cl = rep(sprintf("c%03d", seq_len(100)), each = 20),
    id = seq_len(2000)
  )
  design <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 10) |>
    add_stage() |>
    draw(n = 5)

  preview <- frame_summary(design, frame, detail = "stage")
  sample <- execute(design, frame, seed = 1)

  # 10 of 100 clusters, 5 each: 50, not the unweighted 500 over all pools.
  expect_identical(preview$n_pools, c(1L, 100L))
  expect_equal(preview$n_target, c(10, 50))
  expect_equal(preview$N, c(100, 200))
  expect_identical(nrow(sample), 50L)
  expect_equal(
    preview$n_target,
    frame_summary(sample, detail = "stage")$n_target
  )

  # The per-pool table stays conditional on the parent being selected.
  pools <- frame_summary(design, frame, detail = "pool")
  expect_identical(nrow(pools[pools$stage == 2, ]), 100L)
  expect_equal(unique(pools$n_target[pools$stage == 2]), 5)
})

test_that("a preview of three stages weights each pool by the probabilities of its parent units", {
  frame <- data.frame(
    cl = rep(sprintf("c%03d", seq_len(100)), each = 20),
    hh = rep(sprintf("h%04d", seq_len(400)), each = 5),
    id = seq_len(2000)
  )
  design <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 10) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3)

  preview <- frame_summary(design, frame, detail = "stage")
  # 0.1 * 0.5 * 1200 candidate takes = 60.
  expect_equal(preview$n_target, c(10, 20, 60))
  expect_identical(nrow(execute(design, frame, seed = 5)), 60L)
})

test_that("a preview rejects a frame that execute() rejects", {
  design <- sampling_design() |> draw(n = 1)

  duplicated_names <- data.frame(a = 1:3, b = 4:6)
  names(duplicated_names) <- c("a", "a")
  reserved <- data.frame(a = 1:3, .weight = 1)
  stripped <- execute(
    sampling_design() |> draw(n = 2),
    data.frame(a = 1:10),
    seed = 1
  )
  class(stripped) <- c("tbl_df", "tbl", "data.frame")

  cases <- list(
    samplyr_error_frame_duplicate_names = duplicated_names,
    samplyr_error_frame_reserved_names = reserved,
    samplyr_error_stripped_sample_frame = stripped
  )
  for (class in names(cases)) {
    expect_error(frame_summary(design, cases[[class]]), class = class)
    expect_error(
      samplyr::exante_digest(design, cases[[class]]),
      class = class
    )
    expect_error(execute(design, cases[[class]], seed = 1), class = class)
  }

  # An intact previous-phase sample is a legitimate frame.
  phase1 <- execute(sampling_design() |> draw(n = 8), test_frame, seed = 1)
  expect_s3_class(
    frame_summary(sampling_design() |> draw(n = 2), phase1),
    "tbl_df"
  )
})

test_that("each stage records the frame it would select from", {
  registers <- list(mf_schools(), mf_classes(), mf_students())
  digest <- samplyr::exante_digest(mf_design(), registers)

  expect_length(digest$frames, 3L)
  expect_identical(
    vapply(digest$stages, `[[`, integer(1), "frame_ref"),
    1:3
  )
  expect_identical(
    vapply(digest$frames, `[[`, integer(1), "n_rows"),
    vapply(registers, nrow, integer(1))
  )
  # Each stage's referenced record is the register it was given.
  for (k in seq_along(digest$stages)) {
    ref <- digest$stages[[k]]$frame_ref
    expect_identical(digest$frames[[ref]]$n_rows, nrow(registers[[k]]))
  }

  # Linking keeps row counts, so the fingerprint tells the supplied register.
  expect_identical(
    vapply(digest$frames, `[[`, character(1), "fingerprint_exact"),
    vapply(registers, samplyr:::frame_content_hash, character(1))
  )

  executed <- get_frame_digest(
    execute(mf_design(), mf_schools(), mf_classes(), mf_students(), seed = 7)
  )
  expect_identical(
    vapply(executed$stages, `[[`, integer(1), "frame_ref"),
    vapply(digest$stages, `[[`, integer(1), "frame_ref")
  )
  # A continuation merges registries on fingerprint_exact.
  expect_identical(
    vapply(digest$frames, `[[`, character(1), "fingerprint_exact"),
    vapply(executed$frames, `[[`, character(1), "fingerprint_exact")
  )
  expect_identical(
    lapply(digest$frames, `[[`, "roles"),
    lapply(executed$frames, `[[`, "roles")
  )

  # One shared hierarchy is one record, though the linked frames differ.
  hierarchy <- mf_hierarchy()
  shared <- samplyr::exante_digest(mf_design(), hierarchy)
  expect_length(shared$frames, 1L)
  expect_identical(
    vapply(shared$stages, `[[`, integer(1), "frame_ref"),
    rep(1L, 3)
  )
  expect_identical(
    shared$frames[[1]]$fingerprint_exact,
    samplyr:::frame_content_hash(hierarchy)
  )
  expect_identical(
    shared$frames[[1]]$fingerprint_exact,
    get_frame_digest(
      execute(mf_design(), hierarchy, seed = 7)
    )$frames[[1]]$fingerprint_exact
  )
})

test_that("a preview accepts stage registers as well as one data frame", {
  design <- exante_two_stage()
  hierarchy <- frame_summary(design, test_frame, detail = "stage")
  listed <- frame_summary(design, list(test_frame), detail = "stage")
  expect_identical(as.data.frame(hierarchy), as.data.frame(listed))

  # One register per stage agrees pool for pool with the shared hierarchy.
  registers <- frame_summary(
    mf_design(),
    list(mf_schools(), mf_classes(), mf_students()),
    detail = "pool"
  )
  shared <- frame_summary(mf_design(), mf_hierarchy(), detail = "pool")
  expect_identical(as.data.frame(registers), as.data.frame(shared))

  # The frame grammar is the shared one.
  expect_error(
    frame_summary(design, list()),
    class = "samplyr_error_frame_count"
  )
  expect_error(
    frame_summary(design, list(test_frame, 42)),
    class = "samplyr_error_frame_not_data_frame"
  )
})

test_that("with frame, the report is a preview even when x has a digest", {
  design <- exante_two_stage()
  sample <- execute(design, test_frame, seed = 8)

  # An executed sample previewed against a frame reports expectations.
  expect_true(all(is.na(frame_summary(sample, test_frame)$n_realized)))
  # Without a frame it reports what happened.
  expect_false(anyNA(frame_summary(sample)$n_realized))

  # A design without a frame has no digest, and the error names `frame`.
  bare <- sampling_design() |> draw(n = 5)
  err <- expect_error(frame_summary(bare), class = "samplyr_error_no_digest")
  expect_match(cli::ansi_strip(conditionMessage(err)), "frame")
})

test_that("capped is the same in the preview and in the execution", {
  # Neyman over bfa_eas leaves n_expected and n_target 7e-15 apart in "Est".
  design <- sampling_design() |>
    stratify_by(region, alloc = "neyman", variance = bfa_eas_variance) |>
    draw(n = 300)
  preview <- frame_summary(design, bfa_eas, detail = "pool")
  recorded <- frame_summary(
    execute(design, bfa_eas, seed = 3),
    detail = "pool"
  )
  expect_identical(preview$capped, recorded$capped)
  expect_false(any(preview$capped))

  # A pool that genuinely cannot supply its target is still reported.
  short <- data.frame(stratum = c(rep("A", 5), rep("B", 200)))
  capped <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(A = 20, B = 50))
  pools <- frame_summary(capped, short, detail = "pool")
  expect_identical(
    pools$capped[order(as.character(pools$stratum))],
    c(TRUE, FALSE)
  )
})

test_that("an empty register has no pool, for every sample size", {
  empty <- data.frame(
    id = integer(),
    h = character(),
    psu = integer(),
    m = numeric()
  )
  stratified <- function(...) {
    sampling_design() |> stratify_by(h) |> draw(...)
  }
  designs <- list(
    sampling_design() |> draw(n = 2),
    stratified(n = 2),
    stratified(n = c(A = 2)),
    stratified(n = data.frame(h = "A", n = 2)),
    stratified(frac = c(A = 0.2)),
    stratified(n = c(A = 2), method = "pps_brewer", mos = m),
    sampling_design() |>
      stratify_by(h, alloc = "proportional") |>
      draw(n = 10),
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(psu) |>
      draw(n = c(A = 2)) |>
      add_stage() |>
      draw(n = 3)
  )
  for (design in designs) {
    summary <- frame_summary(design, empty)
    expect_identical(summary$stage, seq_along(design$stages))
    expect_identical(summary$n_pools, rep(0L, nrow(summary)))
    expect_identical(summary$N, rep(0, nrow(summary)))
    expect_identical(summary$n_expected, rep(0, nrow(summary)))
    expect_identical(nrow(exante_expectation(design, empty, key = id)), 0L)
  }
  # A stratum named in the sizes is still checked on a register with rows.
  expect_error(
    frame_summary(stratified(n = c(A = 2)), data.frame(id = 1:3, h = "B")),
    class = "samplyr_error_alloc_unknown_strata"
  )
})

test_that("an ex-ante error names a wrapper that passes its call", {
  design <- sampling_design() |> stratify_by(region) |> draw(n = 2)
  wrapper <- function(frame) {
    exante_digest(design, frame, call = rlang::current_env())
  }
  err <- tryCatch(wrapper(data.frame(id = 1:5)), error = function(e) e)
  expect_s3_class(err, "samplyr_error_frame_missing_vars")
  expect_identical(conditionCall(err)[[1]], quote(wrapper))
})
