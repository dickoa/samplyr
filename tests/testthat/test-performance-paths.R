test_that("trace-disabled selection preserves the seeded sample", {
  frame <- data.frame(
    id = seq_len(120),
    stratum = rep(letters[1:4], each = 30)
  )
  design <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 24)
  spec <- design$stages[[1L]]

  full <- withr::with_seed(
    91,
    samplyr:::sample_units(
      frame,
      spec$strata,
      spec$draw_spec,
      trace_mode = "full"
    )
  )
  none <- withr::with_seed(
    91,
    samplyr:::sample_units(
      frame,
      spec$strata,
      spec$draw_spec,
      trace_mode = "none"
    )
  )

  expect_identical(none$sample, full$sample)
  expect_null(none$trace)
  expect_type(full$trace, "list")
})

test_that("frame_digest mode does not affect selection", {
  frame <- data.frame(
    id = seq_len(200),
    stratum = rep(letters[1:10], each = 20)
  )
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 4)

  none <- execute(design, frame, seed = 11, frame_digest = "none")
  summary <- execute(design, frame, seed = 11, frame_digest = "summary")

  expect_identical(names(none), names(summary))
  for (column in names(none)) {
    expect_identical(none[[column]], summary[[column]])
  }
  expect_null(get_frame_digest(none))
  expect_type(get_frame_digest(summary), "list")
})

test_that("grouped SRS fast path matches direct sample.int draws", {
  frame <- data.frame(id = seq_len(15))
  indices <- list(1:5, 6:9, 10:15)
  n_per_group <- c(2L, 4L, 3L)

  expected <- withr::with_seed(72, {
    unlist(
      Map(
        function(rows, n) rows[sample.int(length(rows), n)],
        indices,
        n_per_group
      ),
      use.names = FALSE
    )
  })
  actual <- withr::with_seed(
    72,
    samplyr:::sample_srswor_by_group_indices(
      frame,
      indices,
      n_per_group,
      trace_mode = "none"
    )
  )

  expect_identical(actual$sample$id, expected)
  expect_equal(actual$sample$.weight, c(rep(2.5, 2), rep(1, 4), rep(2, 3)))
  expect_equal(actual$sample$.fpc, c(rep(5, 2), rep(4, 4), rep(6, 3)))
  expect_null(actual$leaves)
})

test_that("summary traces compact constant values", {
  frame <- data.frame(
    id = seq_len(40),
    stratum = rep(c("a", "b"), each = 20)
  )
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5)
  spec <- design$stages[[1L]]

  result <- withr::with_seed(
    3,
    samplyr:::sample_units(
      frame,
      spec$strata,
      spec$draw_spec,
      trace_mode = "summary"
    )
  )

  chances <- lapply(result$trace$groups, function(group) group$node$chance)
  expect_true(all(lengths(chances) == 1L))
  expect_equal(unlist(chances), c(0.25, 0.25))
})

test_that("summary digest expands compact values into correct totals", {
  frame <- data.frame(
    id = seq_len(60),
    stratum = rep(letters[1:3], each = 20)
  )
  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5) |>
    execute(frame, seed = 8, frame_digest = "summary")

  pools <- get_frame_digest(sample)$stages[[1L]]$pools

  expect_equal(pools$N, rep(20L, 3))
  expect_equal(pools$n_expected, rep(5, 3))
  expect_equal(pools$chance, rep(0.25, 3))
})

test_that("first rows of row groups are the first index of each group", {
  groups <- list(c(4L, 1L), 7L, c(2L, 3L, 9L))
  expect_identical(
    samplyr:::first_row_indices_by_group(groups),
    c(4L, 7L, 2L)
  )
  names(groups) <- c("a", "b", "c")
  expect_identical(
    samplyr:::first_row_indices_by_group(groups),
    c(a = 4L, b = 7L, c = 2L)
  )
  expect_identical(samplyr:::first_row_indices_by_group(list()), integer(0))
  expect_error(
    samplyr:::first_row_indices_by_group(list(1L, integer(0))),
    class = "samplyr_error_internal"
  )
})

test_that("replicate row locations match subsetting by equality", {
  replicate <- c(2L, 1L, NA, 2L, 3L, 1L)
  ids <- 1:3
  expect_identical(
    samplyr:::replicate_row_locations(replicate, ids),
    lapply(ids, function(r) seq_along(replicate)[replicate == r])
  )
  expect_identical(
    samplyr:::replicate_row_locations(replicate, ids),
    list(c(2L, NA, 6L), c(1L, NA, 4L), c(NA, 5L))
  )
  expect_identical(
    samplyr:::replicate_row_locations(c(1L, 1L), 1:2),
    list(1:2, integer(0))
  )
})

test_that("stacking replicates matches rbind and stops with an error on differing columns", {
  lv <- c("b", "a")
  blocks <- list(
    data.frame(x = integer(0), f = factor(character(0), levels = lv)),
    data.frame(x = 1L, f = factor("a", levels = lv)),
    data.frame(f = factor("b", levels = lv), x = 2L)
  )
  expect_identical(
    samplyr:::stack_replicates(blocks),
    do.call(rbind, blocks)
  )
  # A replicate that ended early has no rows and fewer columns.
  short <- data.frame(x = integer(0))
  expect_identical(
    samplyr:::stack_replicates(list(short, blocks[[2]], short)),
    do.call(rbind, list(short, blocks[[2]], short))
  )
  expect_identical(
    samplyr:::stack_replicates(list(blocks[[1]], short)),
    do.call(rbind, list(blocks[[1]], short))
  )
  expect_error(
    samplyr:::stack_replicates(list(blocks[[2]], data.frame(x = 3L))),
    class = "samplyr_error_internal"
  )
  expect_error(
    samplyr:::stack_replicates(list(blocks[[2]], data.frame(x = 3L, g = 1))),
    class = "samplyr_error_internal"
  )
})

test_that("the replicate memo reuses only bitwise identical calls", {
  calls <- 0L
  f <- function(x) {
    calls <<- calls + 1L
    sum(1 / x)
  }
  memo_call <- samplyr:::memo_call

  expect_identical(memo_call("f", f, 1), 1)
  expect_identical(memo_call("f", f, 1), 1)
  expect_identical(calls, 2L)

  local({
    samplyr:::local_replicate_memo()
    expect_identical(memo_call("f", f, c(1, 2)), 1.5)
    expect_identical(memo_call("f", f, c(1, 2)), 1.5)
    expect_identical(calls, 3L)
    # -0 equals 0 but is a different argument.
    expect_identical(memo_call("f", f, -0), -Inf)
    expect_identical(memo_call("f", f, 0), Inf)
    expect_identical(calls, 5L)
  })

  expect_null(samplyr:::replicate_memo$slots)
})

test_that("the replicate memo replays selection events and skips other conditions", {
  memo_call <- samplyr:::memo_call
  calls <- 0L
  noisy <- function(x) {
    calls <<- calls + 1L
    samplyr:::signal_selection_event("first", value = x)
    samplyr:::signal_selection_event("second", value = -x)
    x
  }
  warns <- function(x) {
    calls <<- calls + 1L
    warning("kept")
    x
  }
  seen <- function(expr) {
    ops <- character()
    value <- withCallingHandlers(
      expr,
      samplyr_condition_selection_event = function(cnd) {
        ops <<- c(ops, paste(cnd$operation, cnd$payload$value))
        rlang::cnd_muffle(cnd)
      }
    )
    list(value = value, ops = ops)
  }

  local({
    samplyr:::local_replicate_memo()
    first <- seen(memo_call("noisy", noisy, 2))
    again <- seen(memo_call("noisy", noisy, 2))
    expect_identical(first, list(value = 2, ops = c("first 2", "second -2")))
    expect_identical(again, first)
    expect_identical(calls, 1L)

    expect_warning(memo_call("warns", warns, 1), "kept")
    expect_warning(memo_call("warns", warns, 1), "kept")
    expect_identical(calls, 3L)

    local({
      samplyr:::local_replicate_memo_paused()
      expect_null(samplyr:::replicate_memo$slots)
      expect_identical(seen(memo_call("noisy", noisy, 2))$ops, first$ops)
      expect_identical(calls, 4L)
    })
    expect_identical(seen(memo_call("noisy", noisy, 2)), first)
    expect_identical(calls, 4L)
  })
})

test_that("a stratum plan consumes no random numbers", {
  frame <- data.frame(
    id = 1:600,
    st = rep(c("a", "b", "c"), times = c(100, 200, 300)),
    mos = rep(1:6, 100),
    x = sin(1:600)
  )
  base <- sampling_design() |> stratify_by(st, alloc = "proportional")
  designs <- list(
    srswor = base |> draw(n = 60),
    bounded = base |> draw(n = 60, min_n = 15, max_n = 25),
    pps_systematic = base |> draw(n = 60, method = "pps_systematic", mos = mos),
    srswr = base |> draw(n = 400, method = "srswr"),
    bernoulli = sampling_design() |>
      stratify_by(st) |>
      draw(frac = 0.5, method = "bernoulli"),
    cube = base |> draw(n = 60, method = "balanced", aux = x)
  )
  for (nm in names(designs)) {
    spec <- designs[[nm]]$stages[[1L]]
    set.seed(11)
    before <- .Random.seed
    plan <- samplyr:::stratum_plan(frame, spec$strata, spec$draw_spec)
    expect_identical(.Random.seed, before, info = nm)
    expect_identical(plan$stratum_info$.N_h, c(100L, 200L, 300L), info = nm)
  }
})

test_that("a cluster plan consumes no random numbers", {
  frame <- data.frame(
    cl = rep(1:30, each = 4),
    st = rep(c("a", "b", "c"), each = 40),
    mos = rep(1:30, each = 4),
    x = sin(1:120)
  )
  designs <- list(
    srswor = sampling_design() |> cluster_by(cl) |> draw(n = 6),
    pps = sampling_design() |>
      stratify_by(st) |>
      cluster_by(cl) |>
      draw(n = 2, method = "pps_brewer", mos = mos),
    cube = sampling_design() |>
      cluster_by(cl) |>
      draw(n = 6, method = "balanced", aux = x)
  )
  for (nm in names(designs)) {
    spec <- designs[[nm]]$stages[[1L]]
    set.seed(12)
    before <- .Random.seed
    plan <- samplyr:::cluster_plan(
      frame,
      spec$clusters$vars,
      spec$strata$vars,
      spec$draw_spec
    )
    expect_identical(.Random.seed, before, info = nm)
    expect_identical(plan$first_rows, seq(1L, 117L, by = 4L), info = nm)
  }
})

test_that("a stage-1 warning still fires in every replicate", {
  frame <- data.frame(id = 1:50, m = c(0, 1 + sin(1:49)^2))
  design <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = m)
  classes <- character()
  withCallingHandlers(
    execute(design, frame, seed = 1, reps = 3),
    warning = function(w) {
      classes <<- c(classes, class(w)[[1]])
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(classes, rep("samplyr_warning_mos_zero", 3))
})

test_that("a replicated execution validates only its merged digest", {
  frame <- data.frame(id = 1:200, st = rep(c("a", "b"), 100))
  design <- sampling_design() |> stratify_by(st) |> draw(n = 10)
  checked <- 0L
  validate <- samplyr:::validate_frame_digest
  local_mocked_bindings(
    validate_frame_digest = function(x, ...) {
      checked <<- checked + 1L
      validate(x, ...)
    }
  )
  single <- execute(design, frame, seed = 1)
  expect_identical(checked, 1L)
  replicated <- execute(design, frame, seed = 1, reps = 4)
  expect_identical(checked, 2L)
  expect_identical(get_frame_digest(replicated)$status, "complete")
  selected <- get_frame_digest(replicated)$stages[[1]]$selected
  expect_identical(tabulate(selected$replicate), rep(20L, 4))
})

test_that("replicates share the digest skeleton of stage 1", {
  frame <- data.frame(
    cl = rep(1:30, each = 4),
    st = rep(c("a", "b"), each = 60),
    mos = rep(1:30, each = 4)
  )
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(cl) |>
    draw(n = 3, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 2)
  built <- integer()
  skeleton <- samplyr:::digest_stage_skeleton
  local_mocked_bindings(
    digest_stage_skeleton = function(design, stage_idx, ...) {
      built <<- c(built, stage_idx)
      skeleton(design, stage_idx, ...)
    }
  )
  replicated <- execute(design, frame, seed = 1, reps = 4)
  expect_identical(sum(built == 1L), 1L)
  first <- get_frame_digest(replicated)$stages[[1]]
  single <- get_frame_digest(execute(design, frame, seed = 1))$stages[[1]]
  expect_identical(first$units, single$units)
  expect_identical(
    tabulate(first$selected$replicate),
    rep(6L, 4)
  )
})

test_that("a digest lists repeated selections in order within each pool", {
  frame <- data.frame(id = 1:12, st = rep(c("a", "b"), each = 6))
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 10, method = "srswr")
  sample <- execute(design, frame, seed = 3, frame_digest = "full")
  selected <- get_frame_digest(sample)$stages[[1]]$selected
  expect_identical(selected$pool_id, rep(1:2, each = 10))
  expected <- ave(
    seq_len(nrow(selected)),
    selected$pool_id,
    selected$unit_id,
    FUN = seq_along
  )
  expect_identical(selected$occurrence, as.integer(expected))
  expect_gt(max(selected$occurrence), 1L)
})

test_that("a cluster digest keys each selected cluster", {
  frame <- data.frame(cl = rep(1:8, each = 3), st = rep(c("a", "b"), each = 12))
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(cl) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  sample <- execute(design, frame, seed = 4, reps = 3)
  selected <- get_frame_digest(sample)$stages[[1]]$selected
  units <- get_frame_digest(sample)$stages[[1]]$units
  expect_identical(nrow(selected), 12L)
  expect_identical(tabulate(selected$replicate), rep(4L, 3))
  keys <- as.character(1:8)
  expect_identical(selected$key, keys[selected$unit_id])
  expect_identical(units$unit_id, 1:8)
})

test_that("values that would share a key never reach the singleton check", {
  # 0.1 + 0.2 and 0.3 differ as doubles but print as "0.3".
  frame <- data.frame(x = c(rep(0.1 + 0.2, 3), rep(0.3, 3), rep(1, 4)))
  design <- sampling_design() |> stratify_by(x) |> draw(n = 1)
  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
  # The check itself builds keys, so it stops with an error on them too.
  sample <- frame[c(4, 7, 8), , drop = FALSE]
  expect_error(
    samplyr:::signal_singleton_strata(
      frame,
      "x",
      sample,
      design$stages[[1]]$draw_spec
    ),
    class = "samplyr_error_key_precision"
  )
})

test_that("replicate blocks are the rows of each replicate in the stack", {
  sizes <- c(3L, 0L, 2L, 0L, 4L)
  results <- lapply(seq_along(sizes), function(r) {
    data.frame(x = seq_len(sizes[[r]]), .replicate = rep.int(r, sizes[[r]]))
  })
  stacked <- samplyr:::stack_replicates(results)
  expect_identical(
    samplyr:::replicate_blocks(results),
    samplyr:::replicate_row_locations(stacked$.replicate, seq_along(sizes))
  )
})

test_that("replicates share the parent units of a lower-stage frame", {
  frame <- data.frame(cl = rep(1:20, each = 5), id = 1:100)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  calls <- 0L
  distinct <- samplyr:::distinct_parent_units
  local_mocked_bindings(
    distinct_parent_units = function(...) {
      calls <<- calls + 1L
      distinct(...)
    }
  )
  replicated <- execute(design, frame, seed = 1, reps = 5)
  expect_identical(calls, 1L)
  expect_identical(tabulate(replicated$.replicate), rep(8L, 5))
})

test_that("only replicates keep every stratum's rows", {
  frame <- data.frame(id = 1:300, st = rep(c("a", "b", "c"), 100), m = 1:300)
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 5, method = "pps_systematic", mos = m)
  calls <- 0L
  parts <- samplyr:::stratum_parts
  local_mocked_bindings(
    stratum_parts = function(...) {
      calls <<- calls + 1L
      parts(...)
    }
  )
  single <- execute(design, frame, seed = 1)
  expect_identical(calls, 0L)
  replicated <- execute(design, frame, seed = 1, reps = 3)
  expect_identical(calls, 1L)
  first <- dplyr::filter(as.data.frame(replicated), .replicate == 1)
  alone <- execute(
    design,
    frame,
    seed = attr(replicated, "metadata")$replicate_seeds[[1]]
  )
  expect_identical(first$id, alone$id)
})

test_that("replicates reuse each pool's values and draw as each seed alone", {
  m <- c(5, 1, 9, 2, 7, 3, 8, 4, 6, 10)
  frame <- data.frame(
    id = 1:30,
    st = rep(c("a", "b", "c"), each = 10),
    m = c(m, m, rev(m))
  )
  computed <- 0L
  chances <- samplyr:::pool_chances
  local_mocked_bindings(
    pool_chances = function(...) {
      computed <<- computed + 1L
      chances(...)
    }
  )
  for (method in c("pps_brewer", "pps_multinomial", "pps_poisson")) {
    design <- sampling_design() |>
      stratify_by(st) |>
      draw(
        n = c(a = 2, b = 5, c = 3),
        method = method,
        mos = m,
        on_empty = "silent"
      )
    computed <- 0L
    replicated <- execute(design, frame, seed = 4, reps = 4)
    expect_identical(computed, 3L, label = method)
    seeds <- attr(replicated, "metadata")$replicate_seeds
    for (r in 1:4) {
      own <- as.data.frame(replicated)[replicated$.replicate == r, ]
      alone <- execute(design, frame, seed = seeds[[r]])
      expect_identical(own$id, alone$id, label = paste(method, r))
      expect_identical(own$.weight, alone$.weight, label = paste(method, r))
    }
  }
})

test_that("unstratified SRS draws as draw_sample() does", {
  frame <- data.frame(id = 1:50, x = rnorm(50))
  spec <- list(method = "srswor")
  for (mode in c("full", "summary", "none")) {
    for (n in c(7L, 50L)) {
      set.seed(3)
      fast <- samplyr:::draw_srswor_compact(frame, n, trace_mode = mode)
      fast_rng <- .Random.seed
      set.seed(3)
      slow <- samplyr:::draw_sample(frame, n, spec, trace_mode = mode)
      expect_identical(fast, slow)
      expect_identical(fast_rng, .Random.seed)
    }
  }
  summary <- samplyr:::draw_srswor_compact(frame, 7L, trace_mode = "summary")
  expect_identical(summary$trace$chance, 7 / 50)
})

test_that("a stratum draws on every column selection uses", {
  set.seed(4)
  frame <- data.frame(
    st = rep(c("a", "b"), each = 30),
    c = runif(60),
    .row = runif(60, 1, 5),
    note = sample(letters, 60, TRUE),
    id = 1:60
  )
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 4, method = "pps_systematic", mos = .row, control = c)
  spec <- design$stages[[1L]]
  expect_identical(
    samplyr:::selection_columns(frame, "st", spec$draw_spec),
    c("st", "c", ".row")
  )
  expect_identical(samplyr:::selection_row_column(c("st", ".row")), "..row")
  parts <- samplyr:::stratum_parts(
    frame,
    samplyr:::split_row_indices(frame, "st"),
    "st",
    spec$draw_spec
  )
  expect_identical(names(parts[[2L]]$data), c("st", "c", ".row", "..row"))
  expect_identical(parts[[2L]]$data[["..row"]], 31:60)

  s <- execute(design, frame, seed = 2)
  presorted <- execute(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = 4, method = "pps_systematic", mos = .row),
    frame[order(frame$st, frame$c), ],
    seed = 2
  )
  expect_identical(s$id, presorted$id)
  expect_identical(s$note, frame$note[s$id])
  expect_identical(s$.row, frame$.row[s$id])
  totals <- vapply(split(frame$.row, frame$st), sum, numeric(1))
  expect_equal(s$.weight, unname(totals[s$st]) / (4 * s$.row))
})

test_that("a parent unit draws on every column selection uses", {
  set.seed(5)
  frame <- data.frame(
    cl = rep(1:4, each = 15),
    c = runif(60),
    .row = runif(60, 1, 5),
    note = sample(letters, 60, TRUE),
    id = 1:60
  )
  stage_1 <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 4)
  seen <- NULL
  units <- samplyr:::sample_units
  local_mocked_bindings(
    sample_units = function(frame, ...) {
      seen <<- names(frame)
      units(frame, ...)
    }
  )
  s <- execute(
    stage_1 |>
      add_stage() |>
      draw(n = 3, method = "pps_systematic", mos = .row, control = c),
    frame,
    seed = 2
  )
  expect_identical(seen, c("c", ".row", "..row"))

  presorted <- execute(
    stage_1 |>
      add_stage() |>
      draw(n = 3, method = "pps_systematic", mos = .row),
    frame[order(frame$cl, frame$c), ],
    seed = 2
  )
  expect_identical(s$id, presorted$id)
  expect_identical(s$note, frame$note[s$id])
  expect_identical(s$.row, frame$.row[s$id])
  totals <- vapply(split(frame$.row, frame$cl), sum, numeric(1))
  expect_equal(s$.weight, unname(totals[s$cl]) / (3 * s$.row))
})

test_that("copied parent columns match a join on the selected units", {
  frame <- data.frame(psu = c(3L, 1L, 3L, 2L, NA), id = 1:5)
  previous <- data.frame(
    psu = c(1, 3, 3, NA),
    st = c("a", "b", "b", "z"),
    .weight = 2
  )
  expect_identical(
    samplyr:::carry_vars_by_parent(frame, previous, "st", NULL, 2L, "psu"),
    dplyr::left_join(frame, unique(previous[c("psu", "st")]), by = "psu")
  )

  frame$psu <- factor(frame$psu, levels = c(4, 3, 2, 1))
  previous$psu <- as.character(previous$psu)
  expect_identical(
    samplyr:::carry_vars_by_parent(frame, previous, "st", NULL, 2L, "psu"),
    dplyr::left_join(frame, unique(previous[c("psu", "st")]), by = "psu")
  )
})

test_that("a later stage keeps the selected parents' rows in frame order", {
  set.seed(6)
  psus <- data.frame(psu = 1:10, st = rep(c("a", "b"), each = 5))
  units <- data.frame(psu = sample(rep(1:10, each = 4)), id = 1:40)
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  linked <- NULL
  parents <- NULL
  carry <- samplyr:::carry_vars_by_parent
  local_mocked_bindings(
    carry_vars_by_parent = function(frame, previous_sample, ...) {
      # Preflight links the complete stage-1 frame first. The last call links
      # the selected units.
      linked <<- frame
      parents <<- previous_sample
      carry(frame, previous_sample, ...)
    }
  )
  execute(design, psus, units, seed = 1)
  expected <- dplyr::semi_join(units, parents["psu"], by = "psu")
  expect_identical(linked$id, expected$id)
  expect_identical(length(unique(linked$psu)), 4L)
})

test_that("a later stage checks its clusters once over all parents", {
  frame <- data.frame(
    psu = rep(1:4, each = 6),
    ssu = rep(1:12, each = 2),
    m = rep(1:12, each = 2) + 0.5,
    id = 1:24
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(n = 1, method = "pps_brewer", mos = m)
  checks <- logical(0)
  clusters <- samplyr:::sample_clusters
  local_mocked_bindings(
    sample_clusters = function(..., check_invariants = TRUE) {
      checks <<- c(checks, check_invariants)
      clusters(..., check_invariants = check_invariants)
    }
  )
  s <- execute(design, frame, seed = 1, reps = 2)
  # In each replicate, stage 1 checks its frame and stage 2 checked both
  # parents at once.
  expect_identical(checks, rep(c(TRUE, FALSE, FALSE), 2))
  expect_identical(tabulate(s$.replicate), c(4L, 4L))
})

test_that("the count over all parents agrees with the check per parent", {
  frame <- data.frame(
    p = c(1, 1, 1, 2, 2, 2),
    c = c(1, 1, 2, 1, 1, 2),
    m = c(5, 5, 6, 7, 7, 8)
  )
  spec <- list(method = "pps_brewer", mos = "m")
  expect_true(
    samplyr:::cluster_invariants_hold(frame, "p", "c", NULL, spec)
  )
  # Cluster 1 has two values across parents, one within each.
  expect_false(
    samplyr:::cluster_invariants_hold(frame, character(0), "c", NULL, spec)
  )
  frame$m[[2]] <- 4
  expect_false(
    samplyr:::cluster_invariants_hold(frame, "p", "c", NULL, spec)
  )
  expect_true(
    samplyr:::cluster_invariants_hold(frame, "p", "c", NULL, list())
  )
})

test_that("only the documented control grammar narrows a pool", {
  reads_named <- function(expr, env = globalenv()) {
    samplyr:::control_reads_named_columns(rlang::new_quosure(expr, env))
  }
  expect_true(reads_named(quote(x)))
  expect_true(reads_named(quote(desc(x))))
  expect_true(reads_named(quote(serp(a, b))))
  expect_false(reads_named(quote(get("x"))))
  expect_false(reads_named(quote(desc(get("x")))))
  expect_false(reads_named(quote(-x)))
  expect_false(reads_named(quote(serp(a, "b"))))

  # A local function of a documented name is the one evaluation calls.
  local_serp <- rlang::env(globalenv(), serp = function(...) NULL)
  expect_false(reads_named(quote(serp(a, b)), local_serp))
  # A top-level desc() is stripped, never called, so its binding is moot.
  local_desc <- rlang::env(globalenv(), desc = function(x) NULL)
  expect_true(reads_named(quote(desc(x)), local_desc))
  expect_false(reads_named(quote(serp(a, desc(x))), local_desc))
})

test_that("a local serp() that reads a column by name sees the frame", {
  frame <- data.frame(id = 1:60, st = rep(c("a", "b"), each = 30))
  frame$key <- rev(frame$id)
  serp <- function(...) get("key", envir = parent.frame())
  s <- execute(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = 4, method = "systematic", control = serp(st)),
    frame,
    seed = 2
  )
  by_key <- execute(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = 4, method = "systematic", control = key),
    frame,
    seed = 2
  )
  expect_identical(s$id, by_key$id)
})

test_that("a control that reads a column by name sees the frame's column", {
  set.seed(7)
  frame <- data.frame(
    st = rep(c("a", "b"), each = 30),
    id = 1:60,
    m = runif(60, 1, 5)
  )
  frame$.row <- sample(60)
  by_name <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 4, method = "pps_systematic", mos = m, control = get(".row"))
  expect_identical(
    samplyr:::selection_columns(frame, "st", by_name$stages[[1L]]$draw_spec),
    names(frame)
  )
  expect_identical(samplyr:::selection_row_column(names(frame)), "..row")

  sorted <- frame[order(frame$st, frame$.row), ]
  for (reps in list(NULL, 2L)) {
    s <- execute(by_name, frame, seed = 3, reps = reps)
    presorted <- execute(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = 4, method = "pps_systematic", mos = m),
      sorted,
      seed = 3,
      reps = reps
    )
    expect_identical(s$id, presorted$id)
  }

  parent <- function(...) {
    sampling_design() |>
      add_stage() |>
      cluster_by(st) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 3, method = "pps_systematic", mos = m, ...)
  }
  for (reps in list(NULL, 2L)) {
    s <- execute(parent(control = get(".row")), frame, seed = 3, reps = reps)
    presorted <- execute(parent(), sorted, seed = 3, reps = reps)
    expect_identical(s$id, presorted$id)
  }
})

## A frame linked to its own rows

test_that("linking a frame to its own rows matches the general link", {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  base <- data.frame(
    psu = rep(1:6, each = 3),
    h = rep(c("a", "b"), each = 9),
    id = 1:18,
    when = as.Date("2020-01-01") + 0:17
  )
  frames <- list(
    automatic = base,
    integer_names = base[c(2, 1, 3:18), ],
    character_names = `rownames<-`(base, paste0("r", 1:18)),
    tibble = tibble::as_tibble(base),
    list_column = within(base, extra <- as.list(id))
  )
  for (nm in names(frames)) {
    frame <- frames[[nm]]
    # An equal copy is a different object, so it takes the general path.
    copy <- vctrs::vec_slice(frame, seq_len(nrow(frame)))
    attributes(copy) <- attributes(frame)
    fast <- link_stage_frame(frame, frame, design, 2L, check_coverage = FALSE)
    general <- link_stage_frame(frame, copy, design, 2L, check_coverage = FALSE)
    # Base identical(): waldo reads explicit 1:n row names as automatic.
    expect_true(identical(fast, general), info = nm)
  }
})

test_that("a stratum varying within a unit is an error on its rows too", {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu, nest = FALSE) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)
  frame <- data.frame(psu = rep(1:4, each = 2), h = c("a", "b", rep("b", 6)))
  expect_error(
    link_stage_frame(frame, frame, design, 2L, check_coverage = FALSE),
    class = "samplyr_error_frame_parent_conflict"
  )
})

## Key locations shared within one execution

test_that("cached key locations equal a direct deduplication", {
  frame <- data.frame(
    m = rep(c(3, 1, 2, 1), each = 3),
    h = rep(c("b", "a", "a", "a"), each = 3),
    r = rep(c("x", "y"), 6),
    stringsAsFactors = TRUE
  )
  frame$m[5] <- NA
  direct <- function(vars) vctrs::vec_unique_loc(frame[vars])
  # A column named twice is the set without the repeat, and a cached set
  # of three columns is not it.
  sets <- list(
    "m",
    "h",
    c("m", "h"),
    c("h", "m"),
    c("m", "h", "r"),
    "r",
    c("h", "m", "h")
  )

  # Inactive, and active with each order of first requests.
  for (vars in sets) {
    expect_identical(unique_key_loc(frame, vars), direct(vars))
  }
  for (order in list(sets, rev(sets))) {
    local({
      local_key_loc_cache()
      for (vars in order) {
        expect_identical(
          unique_key_loc(frame, vars),
          direct(vars),
          info = paste(vars, collapse = "+")
        )
      }
    })
  }
})

test_that("cached key locations follow the columns, not the frame object", {
  local_key_loc_cache()
  frame <- data.frame(m = c(1, 1, 2, 2, 3), h = c("a", "a", "b", "b", "c"))
  expect_identical(unique_key_loc(frame, c("m", "h")), c(1L, 3L, 5L))

  # A narrowed frame shares the columns, so it reads the cached rows.
  narrow <- vctrs::new_data_frame(.subset(frame, "m"), n = nrow(frame))
  expect_identical(unique_key_loc(narrow, "m"), c(1L, 3L, 5L))

  # A changed column is a new vector, so it is deduplicated again.
  changed <- frame
  changed$m[2] <- 9
  expect_identical(unique_key_loc(changed, c("m", "h")), c(1L, 2L, 3L, 5L))
  expect_identical(unique_key_loc(frame, c("m", "h")), c(1L, 3L, 5L))
})

## Cluster invariance checks counted with vctrs

test_that("ex-ante and preflight cluster invariance checks agree with execute", {
  # Mixed NA and NaN in one cluster is two values to vctrs and to execute().
  nan_frame <- data.frame(
    cl = c(1L, 1L, 2L, 2L),
    mos = c(10, 10, 20, 20),
    ctrl = c(NA_real_, NaN, 1, 1)
  )
  d_ctrl <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 1, method = "pps_brewer", mos = mos, control = ctrl)
  expect_error(
    execute(d_ctrl, nan_frame, seed = 1),
    class = "samplyr_error_frame_cluster_invariant"
  )
  # The preview raises the class execute() raises for the same frame.
  expect_error(
    frame_summary(d_ctrl, nan_frame),
    "ctrl",
    class = "samplyr_error_frame_cluster_invariant"
  )
  expect_error(
    validate_frame(d_ctrl, nan_frame),
    "ctrl",
    class = "samplyr_error_frame_cluster_invariant"
  )

  # Near-equal doubles in a key or invariant column still raise key_precision.
  near_frame <- data.frame(
    cl = c(0.1 + 0.2, 0.3, 1, 2),
    mos = c(10, 10, 20, 20)
  )
  d_near <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 1, method = "pps_brewer", mos = mos)
  expect_error(
    frame_summary(d_near, near_frame),
    class = "samplyr_error_key_precision"
  )

  # Factor invariants with unused levels pass when constant within cluster
  # and fail when varying.
  fac_ok <- data.frame(
    cl = c(1L, 1L, 2L, 2L),
    fac = factor(c("a", "a", "b", "b"), levels = c("z", "b", "a")),
    mos = c(10, 10, 20, 20)
  )
  d_fac <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 1, method = "pps_brewer", mos = mos, control = fac)
  expect_no_error(validate_frame(d_fac, fac_ok))
  expect_s3_class(frame_summary(d_fac, fac_ok), "tbl_df")

  fac_bad <- fac_ok
  fac_bad$fac[2] <- "b"
  expect_error(
    frame_summary(d_fac, fac_bad),
    "fac",
    class = "samplyr_error_frame_cluster_invariant"
  )
  expect_error(
    validate_frame(d_fac, fac_bad),
    "fac",
    class = "samplyr_error_frame_cluster_invariant"
  )
})
