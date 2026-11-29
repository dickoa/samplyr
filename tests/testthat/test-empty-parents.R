## A selected parent with nothing to sample
#
# Some selected households have no eligible member. Under `on_empty` they are
# empty pools, and each contributes zero to every total.

# Six EAs of four households. The roster lists 0 to 3 eligible persons per
# household, 29 in all, and seven households have none.
ep_eas <- function() data.frame(ea = 1:6)
ep_households <- function() data.frame(ea = rep(1:6, each = 4), hh = 1:24)
ep_persons <- function() {
  n_persons <- c(
    2,
    0,
    1,
    3,
    0,
    2,
    1,
    1,
    0,
    0,
    2,
    3,
    1,
    2,
    0,
    1,
    3,
    0,
    1,
    1,
    2,
    0,
    1,
    2
  )
  hh <- ep_households()
  out <- data.frame(
    ea = rep(hh$ea, n_persons),
    hh = rep(hh$hh, n_persons)
  )
  out$pid <- seq_len(nrow(out))
  out
}

ep_design <- function(on_empty = "silent", ...) {
  sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    draw(..., on_empty = on_empty)
}

test_that("the default still refuses, and names on_empty", {
  # The candidate-gap warning comes first under "error".
  err <- tryCatch(
    suppressWarnings(execute(
      ep_design("error", frac = 1),
      list(ep_eas(), ep_households(), ep_persons()),
      seed = 4
    )),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_frame_missing_parent")
  expect_match(conditionMessage(err), "on_empty", fixed = TRUE)
})

test_that("a refused continuation names execute() in its header", {
  design <- ep_design("error", frac = 1)
  frames <- list(ep_eas(), ep_households())
  two <- execute(design, frames, stages = 1:2, seed = 4)
  two_reps <- execute(design, frames, stages = 1:2, seed = 4, reps = 2)
  attempts <- list(
    single = function() execute(two, ep_persons(), seed = 5),
    plain_reps = function() execute(two, ep_persons(), seed = 5, reps = 2),
    replicated = function() execute(two_reps, ep_persons(), seed = 5)
  )
  for (nm in names(attempts)) {
    err <- tryCatch(suppressWarnings(attempts[[nm]]()), error = identity)
    expect_s3_class(err, "samplyr_error_frame_missing_parent")
    expect_identical(condition_header(err), "execute", info = nm)
  }
})

test_that("empty households contribute zero and are recorded exactly", {
  persons <- ep_persons()
  two <- execute(
    ep_design(frac = 1),
    list(ep_eas(), ep_households()),
    stages = 1:2,
    seed = 4
  )
  three <- execute(two, persons, seed = 5)

  selected <- unique(as.data.frame(two)[, c("ea", "hh")])
  empty <- dplyr::anti_join(selected, persons, by = c("ea", "hh"))
  expect_gt(nrow(empty), 0L)

  records <- attr(three, "metadata")$empty_parents
  expect_length(records, 1L)
  expect_identical(records[[1]]$stage, 3L)
  expect_identical(records[[1]]$n, nrow(empty))
  expect_identical(
    sort(paste(records[[1]]$keys$ea, records[[1]]$keys$hh)),
    sort(paste(empty$ea, empty$hh))
  )

  # Every eligible person of a selected household, at its household weight.
  hh_weight <- as.data.frame(two)[, c("ea", "hh", ".weight")]
  per_hh <- stats::aggregate(pid ~ ea + hh, data = persons, FUN = length)
  hand <- merge(hh_weight, per_hh, by = c("ea", "hh"))
  expect_equal(sum(three$.weight), sum(hand$.weight * hand$pid))
  expect_identical(nrow(three), sum(hand$pid))
})

test_that("warn reports once per stage, silent says nothing", {
  frames <- list(ep_eas(), ep_households(), ep_persons())
  caught <- list()
  s <- withCallingHandlers(
    execute(ep_design("warn", n = 1), frames, seed = 4),
    samplyr_warning_empty_parent = function(w) {
      caught[[length(caught) + 1L]] <<- w
      invokeRestart("muffleWarning")
    },
    samplyr_warning_lonely_psu = function(w) invokeRestart("muffleWarning")
  )
  expect_length(caught, 1L)
  expect_identical(caught[[1]]$stage, 3L)
  expect_identical(
    caught[[1]]$payload$n_empty,
    attr(s, "metadata")$empty_parents[[1]]$n
  )
  expect_no_warning(
    execute(ep_design("silent", n = 1), frames, seed = 4)
  )
})

test_that("registers with empty parents are not incomplete at that stage", {
  frames <- list(ep_eas(), ep_households(), ep_persons())
  expect_no_error(validate_frame(ep_design("silent", n = 1), frames))
  expect_error(
    validate_frame(ep_design("error", n = 1), frames),
    class = "samplyr_error_frame_incomplete_register"
  )
  expect_no_warning(execute(ep_design("silent", n = 1), frames, seed = 4))
})

test_that("the linearized export says what the empty parents change", {
  skip_if_not_installed("survey")
  frames <- list(ep_eas(), ep_households(), ep_persons())
  caught <- function(s) {
    out <- NULL
    withCallingHandlers(
      as_svydesign(s),
      samplyr_warning_export_empty_parent = function(w) {
        out <<- w
        invokeRestart("muffleWarning")
      },
      samplyr_warning_lonely_psu = function(w) invokeRestart("muffleWarning")
    )
    out
  }
  s <- suppressWarnings(execute(ep_design("warn", frac = 1), frames, seed = 4))
  w <- caught(s)
  expect_false(is.null(w))
  expect_identical(w$stage, 3L)
  expect_identical(w$n_empty, attr(s, "metadata")$empty_parents[[1]]$n)

  # "silent" holds at export too, and keeps the same units.
  quiet <- execute(ep_design("silent", frac = 1), frames, seed = 4)
  expect_identical(
    attr(quiet, "metadata")$empty_parents,
    attr(s, "metadata")$empty_parents
  )
  expect_null(caught(quiet))

  # Replicates resample whole units, whose totals already hold the zeros.
  classes <- character()
  withCallingHandlers(
    as_svrepdesign(s, type = "bootstrap", replicates = 5),
    warning = function(w) {
      classes <<- c(classes, class(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false("samplyr_warning_export_empty_parent" %in% classes)
})

test_that("a primary unit found empty is a zero row, named under warn", {
  skip_if_not_installed("survey")
  # EA 6 lists no households, so it vanishes whenever it is drawn.
  households <- ep_households()
  households <- households[households$ea != 6, ]
  design_for <- function(on_empty) {
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 6) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 2, on_empty = on_empty)
  }
  frames <- list(ep_eas(), households)
  caught <- function(export) {
    out <- NULL
    withCallingHandlers(
      export(),
      samplyr_warning_export_empty_parent = function(w) {
        out <<- w
        invokeRestart("muffleWarning")
      },
      warning = function(w) invokeRestart("muffleWarning")
    )
    out
  }
  loud <- suppressWarnings(execute(design_for("warn"), frames, seed = 1))
  expect_false(6L %in% loud$ea)
  for (export in list(
    function() as_svydesign(loud),
    function() as_svrepdesign(loud, type = "bootstrap", replicates = 5)
  )) {
    w <- caught(export)
    expect_identical(w$n_empty, 1L)
    expect_match(conditionMessage(w), "na.rm = TRUE", fixed = TRUE)
  }

  quiet <- execute(design_for("silent"), frames, seed = 1)
  expect_null(caught(function() as_svydesign(quiet)))
  zero <- function(x) {
    data <- suppressWarnings(as_svydesign(x))$variables
    data[is.na(data$.sample_id), c("ea", "hh", ".weight")]
  }
  expect_identical(zero(quiet), zero(loud))
  expect_identical(zero(quiet)$ea, 6L)
  expect_identical(zero(quiet)$.weight, 0)
})

test_that("summary() counts the parents a stage found empty", {
  s <- execute(
    ep_design(frac = 1),
    list(ep_eas(), ep_households(), ep_persons()),
    seed = 4
  )
  n_empty <- attr(s, "metadata")$empty_parents[[1]]$n
  out <- cli::ansi_strip(utils::capture.output(summary(s)))
  expect_true(any(grepl(
    paste0(n_empty, " selected parents with nothing to sample"),
    out,
    fixed = TRUE
  )))
})

test_that("replicates and continuations keep their own records", {
  frames <- list(ep_eas(), ep_households(), ep_persons())
  reps <- execute(ep_design(frac = 1), frames, seed = 4, reps = 3)
  records <- attr(reps, "metadata")$empty_parents
  expect_identical(
    sort(unique(vapply(records, function(r) r$replicate, integer(1)))),
    sort(unique(reps$.replicate[reps$.replicate %in% 1:3]))
  )

  two <- execute(
    ep_design(frac = 1),
    list(ep_eas(), ep_households()),
    stages = 1:2,
    seed = 4
  )
  expect_length(attr(two, "metadata")$empty_parents, 0L)
  three <- execute(two, ep_persons(), seed = 5)
  expect_length(attr(three, "metadata")$empty_parents, 1L)
})

test_that("the person total stays unbiased with empty households", {
  skip_if_slow()
  # Truth is 29 persons. Band of three SEs of the mean, fixed before the run.
  frames <- list(ep_eas(), ep_households(), ep_persons())
  reps <- execute(ep_design(frac = 1), frames, seed = 11, reps = 1000)
  totals <- tapply(reps$.weight, factor(reps$.replicate, levels = 1:1000), sum)
  totals[is.na(totals)] <- 0
  se <- stats::sd(totals) / sqrt(length(totals))
  expect_lt(abs(mean(totals) - nrow(ep_persons())), 3 * se)
})

test_that("records from earlier calls are carried once, not per replicate", {
  # EA 6 lists no households, so stage 2 finds it empty whenever it is drawn.
  households <- ep_households()
  households <- households[households$ea != 6, ]
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 6) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent") |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  two <- execute(design, list(ep_eas(), households), stages = 1:2, seed = 4)
  expect_identical(
    vapply(attr(two, "metadata")$empty_parents, function(r) r$stage, 1L),
    2L
  )

  three <- execute(two, ep_persons(), seed = 5)
  stages <- vapply(
    attr(three, "metadata")$empty_parents,
    function(r) r$stage,
    1L
  )
  expect_identical(sum(stages == 2L), 1L)
  expect_gt(sum(stages == 3L), 0L)

  replicated <- execute(two, ep_persons(), seed = 1, reps = 3)
  records <- attr(replicated, "metadata")$empty_parents
  stages <- vapply(records, function(r) r$stage, 1L)
  expect_identical(sum(stages == 2L), 1L)
  expect_setequal(
    vapply(records[stages == 3L], function(r) r$replicate, 1L),
    1:3
  )
  # A replicated input keeps its own records once and adds each replicate's.
  two_reps <- execute(
    design,
    list(ep_eas(), households),
    stages = 1:2,
    seed = 1,
    reps = 2
  )
  n_input <- length(attr(two_reps, "metadata")$empty_parents)
  expect_identical(n_input, 2L)
  continued <- execute(two_reps, ep_persons(), seed = 1)
  records <- attr(continued, "metadata")$empty_parents
  stages <- vapply(records, function(r) r$stage, 1L)
  expect_identical(sum(stages == 2L), n_input)
  expect_setequal(
    vapply(records[stages == 3L], function(r) r$replicate, 1L),
    1:2
  )
})

test_that("a unit its later stages found empty keeps a panel", {
  # EA 6 lists no households, so it vanishes whenever it is drawn.
  households <- ep_households()
  households <- households[households$ea != 6, ]
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  schedule <- data.frame(
    panel = c(1, 2, 1, 2),
    period = c(1, 1, 2, 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  keys <- function(sample) {
    sort(unlist(lapply(
      attr(sample, "metadata")$panel_assignment$pools,
      function(p) p$keys
    )))
  }
  seed <- 1
  repeat {
    once <- execute(
      design,
      list(ep_eas(), households),
      seed = seed,
      panels = schedule
    )
    if (!is.null(vanished_primary_units(once))) {
      break
    }
    seed <- seed + 1
  }
  expect_false(6L %in% once$ea)

  # One call assigns the panels over the four EAs drawn, as stage 1 alone
  # does before the households are drawn.
  first <- execute(design, ep_eas(), stages = 1, seed = seed, panels = schedule)
  expect_identical(keys(once), keys(first))
  expect_identical(
    attr(once, "metadata")$panel_assignment$pools[[1]]$size,
    4L
  )
  rows <- attr(once, "metadata")$empty_parents[[1]]$rows
  expect_identical(rows$ea, 6L)
  expect_true(rows$.panel %in% 1:2)
  # The two panels share the four EAs evenly.
  expect_identical(
    as.vector(table(c(once$.panel[!duplicated(once$ea)], rows$.panel))),
    c(2L, 2L)
  )
})

test_that("a continuation assigning panels counts a parent left empty", {
  skip_if_not_installed("survey")
  eas <- data.frame(ea = 1:6)
  households <- data.frame(ea = rep(1:5, each = 4), hh = 1:20)
  households$y <- households$hh %% 5 + 1
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  schedule <- data.frame(
    panel = c(1, 2, 1, 2),
    period = c(1, 1, 2, 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  stage1 <- execute(design, eas, stages = 1, seed = 1)
  # EA 6 lists no household.
  expect_true(6 %in% stage1$ea)
  master <- execute(stage1, households, seed = 1, panels = schedule)
  record <- attr(master, "metadata")$panel_assignment
  expect_identical(record$pools[[1]]$size, 4L)
  empty <- attr(master, "metadata")$empty_parents[[1]]$rows
  expect_identical(empty$ea, 6L)
  expect_false(anyNA(empty$.panel))
  for (period in 1:2) {
    occasion <- execute(master, period = period)
    # 6 / 4 EAs, 2 of 4 households, and one of two panels active.
    expect_equal(occasion$.weight, rep(6, nrow(occasion)))
    svy <- as_svydesign(occasion)
    active <- empty$.panel ==
      schedule$panel[
        schedule$period == period &
          schedule$active
      ]
    expect_identical(6L %in% svy$variables$ea, active)
  }
})
