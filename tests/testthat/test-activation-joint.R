## Joint expectations of the activation

# The exact reference. Given the frozen quotas, a block's panels arrange its
# label multiset, so the joint law at two positions comes from enumerating all
# ordered pairs of distinct positions rather than the closed form under test.

enumerate_block <- function(labels, first, second) {
  m <- length(labels)
  in_first <- labels %in% first
  in_second <- labels %in% second

  same <- mean(in_first & in_second)
  distinct <- if (m < 2L) {
    NA_real_
  } else {
    pairs <- 0
    for (a in seq_len(m)) {
      for (b in seq_len(m)) {
        if (a != b && in_first[a] && in_second[b]) {
          pairs <- pairs + 1
        }
      }
    }
    pairs / (m * (m - 1))
  }
  list(marginal = mean(in_first), same = same, distinct = distinct)
}

## Reconstruct a block's label multiset from the record's quotas.
block_labels <- function(pool, block) {
  rep(seq_len(ncol(pool$quotas)), pool$quotas[block, ])
}

joint_frame <- function(n = 400) {
  data.frame(
    id = seq_len(n),
    region = rep(c("North", "South"), each = n / 2),
    mos = rep(c(rep(10, (n / 2) - 3), 900, 950, 1000), times = 2),
    value = seq_len(n) / n
  )
}

joint_rotation <- function() {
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

joint_master <- function(seed = 42, n = 60) {
  sampling_design() |>
    stratify_by(region) |>
    draw(n = n) |>
    execute(joint_frame(), seed = seed, panels = joint_rotation())
}

## The closed form against enumeration

test_that("every block's joint expectations match enumerated arrangements", {
  skip_if_slow()
  master <- joint_master()
  record <- attr(master, "metadata")$panel_assignment
  schedule <- record$schedule

  for (pair in list(c(1L, 2L), c(1L, 3L), c(2L, 2L), c(4L, 1L))) {
    result <- joint_expectation(master, period = pair)
    first <- schedule$panel[schedule$occasion == pair[1] & schedule$active]
    second <- schedule$panel[schedule$occasion == pair[2] & schedule$active]

    expect_identical(unique(result$period_t), pair[1])
    expect_identical(unique(result$period_u), pair[2])
    expect_identical(unique(c(result$subround_t, result$subround_u)), 1L)

    for (i in seq_len(nrow(result))) {
      pool <- record$pools[[result$pool[i]]]
      reference <- enumerate_block(
        block_labels(pool, result$block[i]),
        first,
        second
      )
      expect_equal(result$prob_t[i], reference$marginal)
      expect_equal(result$joint_same[i], reference$same)
      expect_equal(result$joint_distinct[i], reference$distinct)
    }
  }
})

test_that("the within-occasion case is the same expression at t equals s", {
  master <- joint_master()
  result <- joint_expectation(master, period = c(3L, 3L))

  # Both takes coincide, so the pairwise expectation is a(a-1)/{m(m-1)}.
  expect_identical(result$take_t, result$take_u)
  expect_identical(result$take_t, result$shared)
  expect_equal(result$joint_same, result$take_t / result$units)
  expect_equal(
    result$joint_distinct,
    result$take_t * (result$take_t - 1) / (result$units * (result$units - 1))
  )
})

test_that("unequal realized quotas are read, not assumed flat", {
  # A pool not a multiple of the block size gives one block an extra unit.
  master <- joint_master(seed = 7, n = 82)
  record <- attr(master, "metadata")$panel_assignment
  quotas <- do.call(rbind, lapply(record$pools, function(p) p$quotas))
  uneven <- apply(quotas, 1, function(row) length(unique(row)) > 1L)
  expect_true(any(uneven))

  result <- joint_expectation(master, period = c(1L, 2L))
  expect_true(any(result$units != min(result$units)))

  for (i in which(result$units > 4L)) {
    pool <- record$pools[[result$pool[i]]]
    schedule <- record$schedule
    reference <- enumerate_block(
      block_labels(pool, result$block[i]),
      schedule$panel[schedule$occasion == 1L & schedule$active],
      schedule$panel[schedule$occasion == 2L & schedule$active]
    )
    expect_equal(result$joint_distinct[i], reference$distinct)
  }
})

## Published rotation patterns

test_that("published overlap figures are reproduced", {
  # With equal quotas, the size-weighted overlap is the published proportion.
  overlap <- function(master, t, s) {
    result <- joint_expectation(master, period = c(t, s))
    sum(result$shared) / sum(result$take_t)
  }

  frame <- joint_frame(800)

  # A cyclic in-for-D-out-of-C rotation, with one spell per cycle.
  cyclic <- function(cycle, live) {
    grid <- expand.grid(panel = seq_len(cycle), period = seq_len(2 * cycle))
    grid$active <- ((grid$period - grid$panel) %% cycle) < live
    grid
  }

  # CPS 4-8-4 panels have a finite life, as cycling would keep 7 of 8 groups.
  cps <- expand.grid(panel = 1:40, period = 1:55)
  offset <- cps$period - cps$panel
  cps$active <- offset %in% c(0:3, 12:15)
  cps_master <- sampling_design() |>
    draw(n = 160) |>
    execute(frame, seed = 3, panels = cps)

  expect_equal(overlap(cps_master, 20L, 21L), 0.75)
  expect_equal(overlap(cps_master, 20L, 32L), 0.50)

  # ONS in-for-15 and in-for-27: consecutive (D-1)/D, annual (D-12)/D.
  ons15 <- sampling_design() |>
    draw(n = 60) |>
    execute(frame, seed = 4, panels = cyclic(30L, 15L))
  expect_equal(overlap(ons15, 40L, 41L), 14 / 15)
  expect_equal(overlap(ons15, 40L, 52L), 3 / 15)

  ons27 <- sampling_design() |>
    draw(n = 108) |>
    execute(frame, seed = 5, panels = cyclic(54L, 27L))
  expect_equal(overlap(ons27, 60L, 61L), 26 / 27)
  expect_equal(overlap(ons27, 60L, 72L), 15 / 27)
})

## Blocks the formula has to degrade on

test_that("a block of one unit has no distinct pair", {
  frame <- data.frame(
    id = 1:41,
    stratum = c(rep("big", 40), "alone")
  )
  # Promotion keeps the one-unit pool in the table.
  expect_warning(
    master <- sampling_design() |>
      stratify_by(stratum) |>
      draw(n = c(big = 20, alone = 1)) |>
      execute(
        frame,
        seed = 2,
        panels = joint_rotation(),
        small_pool = "permanent"
      ),
    class = "samplyr_warning_panel_small_pool"
  )

  result <- joint_expectation(master, period = c(1L, 2L))
  singles <- result[result$units == 1L, ]

  expect_gt(nrow(singles), 0L)
  expect_false(any(singles$has_pair))
  expect_true(all(is.na(singles$joint_distinct)))
  # The marginal and the same-unit joint are still exact.
  expect_true(all(singles$joint_same %in% c(0, 1)))
  expect_true(all(singles$prob_t %in% c(0, 1)))
})

test_that("a permanent pool is certain at every occasion and every pair", {
  master <- sampling_design() |>
    draw(n = 30, method = "pps_systematic", mos = mos, certainty_size = 800) |>
    execute(joint_frame(60), seed = 3, panels = joint_rotation())

  result <- joint_expectation(master, period = c(1L, 3L))
  permanent <- result[result$class == "certainty", ]
  expect_gt(nrow(permanent), 0L)

  # Every block is selected in full, so the pairwise term is
  # (m^2 - m) / {m(m-1)}.
  expect_identical(permanent$take_t, permanent$units)
  expect_identical(permanent$shared, permanent$units)
  expect_equal(permanent$prob_t, rep(1, nrow(permanent)))
  expect_equal(permanent$joint_same, rep(1, nrow(permanent)))
  expect_equal(
    permanent$joint_distinct[permanent$has_pair],
    rep(1, sum(permanent$has_pair))
  )

  # The rotating part of the same master is not certain.
  rotating <- result[result$class == "rotating", ]
  expect_true(all(rotating$prob_t < 1))
})

test_that("no column pre-judges what is estimable", {
  # The table states moments and structure only, never estimability.
  master <- joint_master()
  result <- joint_expectation(master, period = c(1L, 2L))

  expect_identical(
    names(result),
    c(
      "pool",
      "stratum",
      "class",
      "activation",
      "block",
      "period_t",
      "subround_t",
      "period_u",
      "subround_u",
      "units",
      "take_t",
      "take_u",
      "shared",
      "prob_t",
      "prob_u",
      "joint_same",
      "joint_distinct",
      "has_pair"
    )
  )
  expect_false(any(is.na(result$joint_same)))
})

test_that("an assignment record from another algorithm is refused", {
  master <- joint_master()
  metadata <- attr(master, "metadata")
  metadata$panel_assignment$algorithm <- "some_future_algorithm"
  attr(master, "metadata") <- metadata

  expect_error(
    joint_expectation(master, period = c(1L, 2L)),
    class = "samplyr_error_panel_record_unsupported"
  )
  # The weights path reads the same quotas and is guarded with it.
  expect_error(
    execute(master, period = 1),
    class = "samplyr_error_panel_record_unsupported"
  )

  newer <- joint_master()
  metadata <- attr(newer, "metadata")
  metadata$panel_assignment$version <- 99L
  attr(newer, "metadata") <- metadata

  expect_error(
    joint_expectation(newer, period = c(1L, 2L)),
    class = "samplyr_error_panel_record_unsupported"
  )
})

test_that("only a version this build reads is accepted", {
  # Support is a set, not a ceiling.
  master <- joint_master()
  with_version <- function(value) {
    metadata <- attr(master, "metadata")
    metadata$panel_assignment$version <- value
    attr(master, "metadata") <- metadata
    master
  }

  for (bad in list(
    0L,
    -5L,
    6L,
    7L,
    99L,
    c(8L, 8L),
    NULL,
    "8",
    NA_integer_,
    6.5
  )) {
    expect_error(
      joint_expectation(with_version(bad), period = c(1L, 2L)),
      class = "samplyr_error_panel_record_unsupported"
    )
  }

  # The supported version is accepted whether or not it is typed as integer.
  expect_s3_class(
    joint_expectation(with_version(8L), period = c(1L, 2L)),
    "tbl_df"
  )
  expect_s3_class(
    joint_expectation(with_version(8), period = c(1L, 2L)),
    "tbl_df"
  )

  # Only a record from the future is reported as newer.
  expect_match(
    conditionMessage(tryCatch(
      joint_expectation(with_version(99L), period = c(1L, 2L)),
      error = function(e) e
    )),
    "newer than this version"
  )
  expect_match(
    conditionMessage(tryCatch(
      joint_expectation(with_version(0L), period = c(1L, 2L)),
      error = function(e) e
    )),
    "does not state a version"
  )
})

## The mode itself

test_that("activation mode stops with an error on what it does not use", {
  master <- joint_master()
  frame <- joint_frame()

  expect_error(
    joint_expectation(master, frame, period = c(1L, 2L)),
    class = "samplyr_error_joint_activation_arguments"
  )
  expect_error(
    joint_expectation(master, period = c(1L, 2L), stages = 1),
    class = "samplyr_error_joint_activation_arguments"
  )
  expect_error(
    joint_expectation(master, period = c(1L, 2L), nsim = 500),
    class = "samplyr_error_joint_activation_arguments"
  )
})

test_that("activation mode needs a pair of declared occasions", {
  master <- joint_master()

  expect_error(
    joint_expectation(master, period = 1L),
    class = "samplyr_error_occasions_not_a_pair"
  )
  expect_error(
    joint_expectation(master, period = c(1L, 2L, 3L)),
    class = "samplyr_error_occasions_not_a_pair"
  )
  expect_error(
    joint_expectation(master, period = c(1, 2.5)),
    class = "samplyr_error_occasions_not_a_pair"
  )
  expect_error(
    joint_expectation(master, period = c(1L, 9L)),
    class = "samplyr_error_occasion_undeclared"
  )
})

test_that("activation mode needs a scheduled master", {
  frame <- joint_frame()

  unscheduled <- sampling_design() |>
    draw(n = 60) |>
    execute(frame, seed = 1, panels = 4)
  expect_error(
    joint_expectation(unscheduled, period = c(1L, 2L)),
    class = "samplyr_error_occasion_no_schedule"
  )

  unpartitioned <- sampling_design() |>
    draw(n = 60) |>
    execute(frame, seed = 1)
  expect_error(
    joint_expectation(unpartitioned, period = c(1L, 2L)),
    class = "samplyr_error_occasion_no_schedule"
  )
})

test_that("a drawn occasion is an error that points to its master", {
  master <- joint_master()
  materialized <- execute(master, period = 1)

  expect_error(
    joint_expectation(materialized, period = c(1L, 2L)),
    class = "samplyr_error_occasion_joint_unsupported"
  )
  expect_error(
    joint_expectation(materialized),
    class = "samplyr_error_occasion_joint_unsupported"
  )
})

test_that("the stage modes are untouched by the new argument", {
  # A gentle size measure, so no unit is clipped and the draw is silent.
  frame <- data.frame(
    id = 1:400,
    mos = 10 + (seq_len(400) %% 7),
    region = rep(c("North", "South"), each = 200)
  )

  # Poisson joint inclusion probabilities are the outer product of marginals.
  sample <- sampling_design() |>
    draw(n = 40, method = "pps_poisson", mos = mos) |>
    execute(frame, seed = 8)

  result <- joint_expectation(sample, frame)
  expect_type(result, "list")
  expect_length(result, 1L)

  pi <- 1 / as.data.frame(sample)$.weight_1
  expected <- outer(pi, pi)
  diag(expected) <- pi
  expect_equal(result$stage_1, expected)

  scheduled <- sampling_design() |>
    draw(n = 40, method = "pps_poisson", mos = mos) |>
    execute(frame, seed = 8, panels = joint_rotation())
  expect_equal(joint_expectation(scheduled, frame)$stage_1, expected)
})

## Quotas checked against the panels of the master's units

aj_two_periods <- function() {
  data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
}

aj_edit_record <- function(sample, edit) {
  meta <- attr(sample, "metadata")
  meta$panel_assignment <- edit(meta$panel_assignment)
  attr(sample, "metadata") <- meta
  sample
}

test_that("quotas that do not match the units' panels are an error, as in activation", {
  master <- execute(
    sampling_design() |> draw(n = 9),
    data.frame(id = 1:12),
    seed = 1,
    panels = aj_two_periods()
  )
  pool <- attr(master, "metadata")$panel_assignment$pools[[1L]]
  # Blocks of 5 and 4 units: 3 of 5 and 2 of 4 have panel 1.
  expect_identical(as.integer(pool$blocks), c(5L, 4L))
  expect_identical(unname(pool$quotas[, 1L]), c(3L, 2L))
  healthy <- joint_expectation(master, period = c(1L, 2L))
  expect_equal(healthy$prob_t, c(0.6, 0.5))
  expect_equal(healthy$prob_u, c(0.4, 0.5))

  # Swapping the panels keeps the layout valid, but not the units' panels.
  swapped <- aj_edit_record(master, function(r) {
    r$pools[[1L]]$quotas <- r$pools[[1L]]$quotas[, 2:1, drop = FALSE]
    r
  })
  for (period in list(c(1L, 2L), c(1L, 1L), c(2L, 2L))) {
    err <- expect_error(
      joint_expectation(swapped, period = period),
      class = "samplyr_error_panel_record_malformed"
    )
    expect_match(
      cli::ansi_strip(conditionMessage(err)),
      "do not match its block quotas"
    )
  }
  expect_error(
    execute(swapped, period = 1),
    class = "samplyr_error_panel_record_malformed"
  )
})

test_that("a recorded unit with no rows left still counts in its block", {
  frame <- data.frame(psu = rep(1:10, each = 5L), id = 1:50)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(frac = 0.15, method = "bernoulli", on_empty = "silent")
  parent <- execute(
    design,
    frame,
    seed = 1,
    stages = 1,
    panels = aj_two_periods()
  )
  pool <- attr(parent, "metadata")$panel_assignment$pools[[1L]]
  expect_identical(as.integer(pool$blocks), 6L)
  expect_identical(unname(pool$quotas[1L, ]), c(3L, 3L))
  master <- execute(parent, frame, seed = 5, stages = 2)
  # One primary unit drew no rows, and another drew two.
  expect_length(setdiff(pool$keys, as.character(master$psu)), 1L)
  expect_true(any(duplicated(master$psu)))

  # The recorded block of 6 is read, 3 of them in each panel:
  # 3 / 6 at each period and 3 * 3 / (6 * 5) for two distinct units.
  result <- joint_expectation(master, period = c(1L, 2L))
  expect_identical(result$units, 6L)
  expect_equal(
    c(result$prob_t, result$prob_u, result$joint_distinct),
    c(0.5, 0.5, 0.3)
  )
  expect_identical(result, joint_expectation(parent, period = c(1L, 2L)))
})

test_that("a block of more than 46,340 units is read in double precision", {
  # Every unit is active at both periods, and the product of the two takes
  # exceeds the largest integer.
  units <- 50000L
  pool <- list(
    blocks = units,
    quotas = matrix(c(25000L, 25000L), nrow = 1L),
    activation = "randomized",
    class = "rotating"
  )
  periods <- list(period = c(1L, 2L), subround = c(NA_integer_, NA_integer_))
  result <- expect_no_warning(
    activation_joint_pool(pool, 1L, periods, 1:2, 1:2, 1:2)
  )
  expect_equal(c(result$prob_t, result$joint_distinct), c(1, 1))
})
