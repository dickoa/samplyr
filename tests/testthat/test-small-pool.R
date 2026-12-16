## Small-pool positivity: an error by default, promotion on request

# A pool of `m` units selects nothing in an occasion activating `r` of `k`
# panels exactly when `m <= k - r`, which biases the estimator. The default
# stops with an error, and `small_pool = "permanent"` activates the pool at
# every occasion.

small_pool_frame <- function() {
  data.frame(
    reg = c(rep("A", 400), rep("B", 400), rep("C", 20)),
    psu = c(
      rep(sprintf("A%02d", 1:20), each = 20),
      rep(sprintf("B%02d", 1:20), each = 20),
      rep("C01", 20)
    ),
    y = rep(c(1, 2, 50), times = c(400, 400, 20))
  )
}

# 4 panels, 2 active per occasion, so k - r_min = 2 and a pool of 1 or 2 fails.
small_pool_schedule <- function() {
  data.frame(
    panel = rep(1:4, times = 2),
    period = rep(1:2, each = 4),
    active = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
  )
}

# One PSU per stratum: every pool has a single assignment unit.
small_pool_design <- function() {
  sampling_design() |>
    add_stage("psu") |>
    stratify_by(reg) |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage("hh") |>
    draw(n = 5)
}

## The default stops with an error before any panel is drawn

test_that("a schedule that would leave a pool with no active unit is rejected", {
  expect_error(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule()
    ),
    class = "samplyr_error_panel_small_pool"
  )
})

test_that("the error names every affected pool and the remedies", {
  err <- tryCatch(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule()
    ),
    samplyr_error_panel_small_pool = function(cnd) cnd
  )
  message <- cli::ansi_strip(paste(
    conditionMessage(err),
    paste(err$body, collapse = " ")
  ))
  # All three pools, not just the first one found.
  expect_match(message, "reg = A")
  expect_match(message, "reg = B")
  expect_match(message, "reg = C")
  expect_match(message, "small_pool")
})

test_that("the error is raised from execute(), not from an internal helper", {
  err <- tryCatch(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule()
    ),
    samplyr_error_panel_small_pool = function(cnd) cnd
  )
  expect_identical(deparse(conditionCall(err)[[1]]), "execute")
})

test_that("the error does not depend on the assignment draw", {
  # The check uses realized pool sizes before any panel label is drawn.
  for (seed in c(1L, 2L, 3L, 99L)) {
    expect_error(
      execute(
        small_pool_design(),
        small_pool_frame(),
        seed = seed,
        panels = small_pool_schedule()
      ),
      class = "samplyr_error_panel_small_pool"
    )
  }
})

test_that("a pool above the threshold is not rejected", {
  # Three PSUs is the first safe size, and it is below the block size B = 4.
  design <- sampling_design() |>
    add_stage("psu") |>
    stratify_by(reg) |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage("hh") |>
    draw(n = 5)
  frame <- small_pool_frame()
  frame <- frame[frame$reg != "C", , drop = FALSE]

  master <- execute(design, frame, seed = 5, panels = small_pool_schedule())
  record <- attr(master, "metadata")$panel_assignment
  expect_true(all(vapply(
    record$pools,
    function(pool) pool$size >= 3L,
    logical(1)
  )))
  expect_identical(record$small_pool_policy, "error")
})

## Promotion, when it is asked for

test_that("small_pool = 'permanent' promotes the pool and reports it", {
  expect_warning(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    class = "samplyr_warning_panel_small_pool"
  )
  record <- attr(master, "metadata")$panel_assignment
  expect_identical(record$small_pool_policy, "permanent")
  expect_identical(record$version, 8L)

  # These pools are permanent without being selection-certain.
  expect_identical(
    vapply(record$pools, function(pool) pool$class, character(1)),
    rep("rotating", 3L)
  )
  expect_identical(
    vapply(record$pools, function(pool) pool$activation, character(1)),
    rep("permanent", 3L)
  )
  expect_identical(
    vapply(record$pools, function(pool) pool$permanent_reason, character(1)),
    rep("small_pool", 3L)
  )
})

test_that("a promoted pool appears in every occasion with its weight intact", {
  suppressWarnings(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  total <- sum(master$.weight * master$y)

  for (t in 1:2) {
    occasion <- execute(master, period = t)
    # Activation probability is one, so the occasion reproduces the master.
    expect_setequal(unique(occasion$reg), c("A", "B", "C"))
    expect_equal(sum(occasion$.weight * occasion$y), total)
  }
})

test_that("promotion does not make a pool selection-certain", {
  suppressWarnings(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  joint <- joint_expectation(master, period = c(1L, 2L))
  expect_true(all(joint$class == "rotating"))
  expect_true(all(joint$activation == "permanent"))
  expect_true(all(joint$prob_t == 1))
  expect_true(all(joint$prob_u == 1))
})

## Where the policy does and does not apply

test_that("small_pool requires a schedule", {
  expect_error(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = 4,
      small_pool = "permanent"
    ),
    class = "samplyr_error_small_pool_not_applicable"
  )
  expect_error(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      small_pool = "permanent"
    ),
    class = "samplyr_error_small_pool_not_applicable"
  )
})

test_that("small_pool rejects a value it does not define", {
  for (value in list("nope", 1L, c("error", "permanent"), NA_character_)) {
    expect_error(
      execute(
        small_pool_design(),
        small_pool_frame(),
        seed = 5,
        panels = small_pool_schedule(),
        small_pool = value
      ),
      class = "samplyr_error_small_pool_value"
    )
  }
})

test_that("an occasion cannot revisit the policy its master froze", {
  suppressWarnings(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  expect_error(
    execute(master, period = 1, small_pool = "error"),
    class = "samplyr_error_occasion_extra_arguments"
  )
})

test_that("a misspelled small_pool is named rather than read as a frame", {
  expect_error(
    execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pools = "permanent"
    ),
    class = "samplyr_error_unknown_argument"
  )
})

## The policy survives serialization and replay

test_that("replay reproduces a master with permanent pools instead of rejecting it", {
  suppressWarnings(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  record <- attr(master, "metadata")$panel_assignment
  expect_identical(record$small_pool_policy, "permanent")

  path <- withr::local_tempfile(fileext = ".json")
  write_design(master, path, frame = small_pool_frame())

  suppressWarnings(
    replayed <- replay_design(read_design(path), small_pool_frame()),
    classes = "samplyr_warning_panel_small_pool"
  )
  expect_identical(replayed$.panel, master$.panel)

  replayed_record <- attr(replayed, "metadata")$panel_assignment
  expect_identical(replayed_record$small_pool_policy, "permanent")
  expect_identical(
    vapply(replayed_record$pools, function(p) p$activation, character(1)),
    vapply(record$pools, function(p) p$activation, character(1))
  )
})

## Export of an activation that retains everything

test_that("an all-permanent occasion exports as the single-phase design it is", {
  skip_if_not_installed("survey")
  suppressWarnings(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  occasion <- execute(master, period = 1)

  # Every activation probability is one, so the design is the master's.
  expect_warning(
    design <- as_svydesign(occasion),
    class = "samplyr_warning_lonely_psu"
  )
  expect_s3_class(design, "survey.design2")
  expect_false(inherits(design, "twophase2"))

  withr::local_options(survey.lonely.psu = "adjust")
  expect_equal(
    coef(survey::svytotal(~y, design)),
    coef(survey::svytotal(~y, as_svydesign(master)))
  )
})

test_that("an occasion activating every panel also reduces to single phase", {
  skip_if_not_installed("survey")
  # No pool is permanent, but the occasion activates every panel.
  frame <- small_pool_frame()
  frame <- frame[frame$reg != "C", , drop = FALSE]
  schedule <- data.frame(
    panel = rep(1:4, times = 2),
    period = rep(1:2, each = 4),
    active = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
  )
  design <- sampling_design() |>
    add_stage("psu") |>
    stratify_by(reg) |>
    cluster_by(psu) |>
    draw(n = 8) |>
    add_stage("hh") |>
    draw(n = 5)
  master <- execute(design, frame, seed = 5, panels = schedule)

  record <- attr(master, "metadata")$panel_assignment
  expect_true(all(vapply(
    record$pools,
    function(pool) pool$activation == "rotating",
    logical(1)
  )))

  full <- as_svydesign(execute(master, period = 1))
  expect_s3_class(full, "survey.design2")
  expect_false(inherits(full, "twophase2"))

  # Period 2 subsamples, so it has a second phase, exported on request.
  partial <- as_svydesign(execute(master, period = 2), method = "full")
  expect_s3_class(partial, "twophase2")
})

test_that("a mixed occasion keeps its second phase", {
  skip_if_not_installed("survey")
  frame <- rbind(
    small_pool_frame(),
    data.frame(
      reg = rep("D", 400),
      psu = rep(sprintf("D%02d", 1:20), each = 20),
      y = 3
    )
  )
  design <- sampling_design() |>
    add_stage("psu") |>
    stratify_by(reg) |>
    cluster_by(psu) |>
    draw(n = c(A = 1, B = 1, C = 1, D = 8)) |>
    add_stage("hh") |>
    draw(n = 5)
  suppressWarnings(
    master <- execute(
      design,
      frame,
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    classes = "samplyr_warning_panel_small_pool"
  )
  activations <- vapply(
    attr(master, "metadata")$panel_assignment$pools,
    function(pool) pool$activation,
    character(1)
  )
  expect_setequal(activations, c("permanent", "rotating"))
  expect_s3_class(
    as_svydesign(execute(master, period = 1), method = "full"),
    "twophase2"
  )
})

## Diagnostics name the public call

test_that("the promotion warning is anchored on execute()", {
  warning <- NULL
  withCallingHandlers(
    master <- execute(
      small_pool_design(),
      small_pool_frame(),
      seed = 5,
      panels = small_pool_schedule(),
      small_pool = "permanent"
    ),
    samplyr_warning_panel_small_pool = function(cnd) {
      warning <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(deparse(conditionCall(warning)[[1]]), "execute")
})
