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

test_that("the default is still an error, and names on_empty", {
  # The candidate-gap warning comes first under "error".
  err <- tryCatch(
    suppressWarnings(
      execute(
        ep_design("error", frac = 1),
        list(ep_eas(), ep_households(), ep_persons()),
        seed = 4
      ),
      classes = "samplyr_warning_frame_incomplete_register"
    ),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_frame_missing_parent")
  expect_match(conditionMessage(err), "on_empty", fixed = TRUE)
})

test_that("the error of a continuation names execute() in its header", {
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
    err <- tryCatch(attempts[[nm]](), error = identity)
    expect_s3_class(err, "samplyr_error_frame_missing_parent")
    expect_identical(condition_header(err), "execute", info = nm)
  }
})

test_that("a unit found empty after the earlier stages is taken by redrawing them", {
  frames <- list(ep_eas(), ep_households())
  refused <- execute(
    ep_design("error", frac = 1),
    frames,
    stages = 1:2,
    seed = 4
  )
  err <- expect_error(
    execute(refused, ep_persons(), seed = 5),
    class = "samplyr_error_frame_missing_parent"
  )
  expect_match(
    conditionMessage(err),
    "execute the earlier stages with their seed",
    fixed = TRUE
  )

  # The design declared again draws the same households, and continues.
  redrawn <- execute(
    ep_design("silent", frac = 1),
    frames,
    stages = 1:2,
    seed = 4
  )
  expect_identical(redrawn$hh, refused$hh)
  expect_identical(redrawn$.weight, refused$.weight)
  persons <- execute(redrawn, ep_persons(), seed = 5)
  expect_setequal(
    unique(persons$hh),
    intersect(refused$hh, ep_persons()$hh)
  )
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

test_that("warn reports once per stage, silent reports nothing", {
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
  # Zero is unbiased only for a unit with nothing to sample.
  expect_match(
    cli::ansi_strip(conditionMessage(caught[[1]])),
    "A unit that could not be listed or reached is a nonresponse",
    fixed = TRUE
  )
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

test_that("the linearized export reports what the empty parents change", {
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
  s <- suppressWarnings(
    execute(ep_design("warn", frac = 1), frames, seed = 4),
    classes = "samplyr_warning_empty_parent"
  )
  w <- caught(s)
  expect_false(is.null(w))
  expect_identical(w$stage, 3L)
  expect_identical(w$n_empty, attr(s, "metadata")$empty_parents[[1]]$n)

  # "silent" applies at export too, and keeps the same units.
  quiet <- execute(ep_design("silent", frac = 1), frames, seed = 4)
  expect_identical(
    attr(quiet, "metadata")$empty_parents,
    attr(s, "metadata")$empty_parents
  )
  expect_null(caught(quiet))

  # Replicates resample whole units, whose totals already include the zeros.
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
  loud <- suppressWarnings(
    execute(design_for("warn"), frames, seed = 1),
    classes = "samplyr_warning_empty_parent"
  )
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
    data <- suppressWarnings(
      as_svydesign(x),
      classes = "samplyr_warning_export_empty_parent"
    )$variables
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
  out <- utils::capture.output(summary(s))
  expect_true(paste0("  on_empty  ", n_empty, " empty parents") %in% out)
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

test_that("records from earlier calls are kept once, not per replicate", {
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
  continued <- execute(two_reps, ep_persons(), seed = 2)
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
  master <- execute(stage1, households, seed = 2, panels = schedule)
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

test_that("a window keeps an empty hit whose unit has another hit with rows", {
  skip_if_not_installed("survey")
  # Panel 1 opens a second cohort at period 3, which is not drawn, so the
  # master stays provisional.
  schedule <- data.frame(panel = rep(1:2, 3), period = rep(1:3, each = 2))
  schedule$active <- (schedule$period - schedule$panel) %% 2 == 0
  schedule$visit <- ifelse(schedule$active, 1L, NA)
  households <- data.frame(ea = rep(1:3, each = 6), hh = 1:18)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4, method = "srswr") |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  master <- execute(
    design,
    data.frame(ea = 1:3),
    stages = 1,
    seed = 1,
    panels = schedule
  )
  # EA 1 has hit 1 in panel 1 and hit 3 in panel 2.
  hits <- as.data.frame(master)[master$ea == 1, c(".draw_1", ".panel")]
  expect_identical(hits$.panel[order(hits$.draw_1)], 1:2)
  # The listing of period 1 lacks EA 1, so its hit in panel 1 is empty.
  master <- execute(
    master,
    households[households$ea != 1, ],
    period = 1,
    seed = 11
  )
  master <- execute(master, households, period = 2, seed = 12)
  window <- execute(master, period = 1:2)
  rows <- attr(window, "metadata")$empty_parents[[1]]$rows
  expect_identical(rows$ea, 1L)
  expect_identical(rows$.draw_1, min(hits$.draw_1))
  # The empty hit is kept as a separate row in the export.
  v <- suppressWarnings(as_svydesign(window))$variables
  empty <- is.na(v$hh)
  expect_identical(v$ea[empty], 1L)
  expect_identical(v$.draw_1[empty], min(hits$.draw_1))
  expect_identical(sum(!empty), nrow(window))
})

## Every selected parent empty

test_that("a continuation whose parents are all empty is a sample of no rows", {
  skip_if_not_installed("survey")
  two <- execute(
    ep_design(frac = 1),
    list(ep_eas(), ep_households()),
    stages = 1:2,
    seed = 4
  )
  # A roster with only households the sample did not select.
  persons <- ep_persons()
  persons <- persons[!persons$hh %in% two$hh, ]
  persons$y <- seq_len(nrow(persons))
  expect_gt(nrow(persons), 0L)
  # The digest contains pools, and this stage has none.
  expect_warning(
    three <- execute(two, persons, seed = 5),
    "no selection pools",
    class = "samplyr_warning_digest_unavailable"
  )
  expect_identical(nrow(three), 0L)
  expect_true(all(c("pid", "y", "ea", "hh", ".weight") %in% names(three)))
  records <- attr(three, "metadata")$empty_parents
  expect_identical(records[[1]]$stage, 3L)
  expect_identical(records[[1]]$n, nrow(two))
  # Each selected household is a zero row, so every total is 0.
  svy <- suppressWarnings(as_svydesign(three))
  expect_identical(nrow(svy$variables), nrow(two))
  total <- survey::svytotal(~y, svy, na.rm = TRUE)
  expect_identical(unname(coef(total)), 0)
  expect_identical(as.numeric(survey::SE(total)), 0)
  # A register with no rows at all is read the same way.
  expect_warning(
    none <- execute(two, persons[0, ], seed = 5),
    class = "samplyr_warning_digest_unavailable"
  )
  expect_identical(nrow(none), 0L)
  expect_identical(attr(none, "metadata")$empty_parents[[1]]$n, nrow(two))

  # A cluster stage whose EAs all contain no household ends the selection.
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent") |>
    add_stage() |>
    draw(frac = 1)
  eas <- execute(design, ep_eas(), stages = 1, seed = 4)
  households <- ep_households()
  households <- households[!households$ea %in% eas$ea, ]
  expect_warning(
    two_empty <- execute(eas, households, stages = 2, seed = 6),
    class = "samplyr_warning_digest_unavailable"
  )
  expect_identical(nrow(two_empty), 0L)
  expect_identical(attr(two_empty, "metadata")$empty_parents[[1]]$n, 3L)
  expect_true(all(c("ea", "hh", ".weight") %in% names(two_empty)))

  # Under the default on_empty the empty register is still an error.
  strict <- execute(
    ep_design(frac = 1, on_empty = "error"),
    list(ep_eas(), ep_households()),
    stages = 1:2,
    seed = 4
  )
  expect_error(
    execute(strict, persons, seed = 5),
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("the summary of a sample of no rows describes the stages above it", {
  two <- execute(
    ep_design(frac = 1),
    list(ep_eas(), ep_households()),
    stages = 1:2,
    seed = 4
  )
  persons <- ep_persons()
  persons <- persons[!persons$hh %in% two$hh, ]
  three <- suppressWarnings(execute(two, persons, seed = 5))
  expect_identical(nrow(three), 0L)
  before <- summary(two)$stages_summary
  after <- summary(three)$stages_summary
  expect_identical(after[1:2], before[1:2])
  # 3 of 6 EAs, then 6 of their 12 households.
  lines <- format(summary(three))
  block <- function(k) {
    start <- which(lines == paste("Stage", k))
    lines[start:(start + 3L)]
  }
  expect_identical(block(1)[4], "  3/6 clusters")
  expect_identical(block(2)[4], "  6/12 clusters in 3 pools")
  expect_true("  no units, every parent is empty" %in% lines)
  expect_false(any(grepl("column of this stage is missing", lines)))
})

test_that("the summary of a sample emptied in one call describes the stages above the empty one", {
  areas <- data.frame(ea = 1:6)
  listing <- data.frame(ea = rep(1:6, each = 5L), hh = 1:30)
  persons <- data.frame(ea = listing$ea, hh = listing$hh, pid = listing$hh)
  two <- sampling_design() |>
    add_stage(label = "Areas") |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage(label = "Households") |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  three <- two |>
    add_stage(label = "Persons") |>
    draw(n = 1, on_empty = "silent")
  areas_only <- execute(two, areas, stages = 1, seed = 4)
  empty <- listing[!listing$ea %in% areas_only$ea, ]
  stage_one <- function(x) {
    lines <- format(summary(x))
    start <- which(lines == "Stage 1: Areas")
    lines[start:(start + 3L)]
  }

  # A stage with no pools has no digest, which each call reports once.
  digest_warned <- function(expr) {
    warned <- 0L
    value <- withCallingHandlers(
      expr,
      samplyr_warning_digest_unavailable = function(w) {
        warned <<- warned + 1L
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(warned, 1L)
    value
  }
  direct <- digest_warned(execute(two, list(areas, empty), seed = 4))
  deeper <- digest_warned(execute(three, list(areas, empty, persons), seed = 4))
  continued <- digest_warned(execute(areas_only, empty, seed = 6))
  for (s in list(direct, deeper, continued)) {
    expect_identical(nrow(s), 0L)
    expect_identical(stage_one(s), stage_one(areas_only))
    expect_true(isTRUE(summary(s)$stages_summary[[2]]$realization$empty))
  }
  lines <- format(summary(deeper))
  expect_true("  3/6 clusters" %in% lines)
  expect_true("  no units, every parent is empty" %in% lines)
  expect_true("  no units, an earlier stage selected none" %in% lines)
})

test_that("a partly empty stage does not hide the stage that emptied the sample", {
  areas <- data.frame(ea = 1:6)
  households <- data.frame(ea = rep(1:6, each = 5L), hh = 1:30)
  persons <- transform(households, pid = hh)
  two <- sampling_design() |>
    add_stage(label = "Areas") |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage(label = "Households") |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  three <- two |>
    add_stage(label = "Persons") |>
    draw(n = 1, on_empty = "silent")
  first <- execute(three, areas, stages = 1, seed = 4)
  # One selected area has no listing, so stage 2 takes 2 x 2 households.
  hh <- households[households$ea != first$ea[1L], ]
  through <- execute(three, list(areas, hh), stages = 1:2, seed = 4)
  expect_identical(nrow(through), 4L)
  # None of the four households has a person listed.
  pp <- persons[!persons$hh %in% through$hh, ]
  stage_lines <- function(x) {
    lines <- format(summary(x))
    c(
      grep("clusters", lines, value = TRUE),
      grep("^  no units", lines, value = TRUE)
    )
  }
  expected <- c(
    "  3/6 clusters",
    "  4/10 clusters in 2 pools",
    "  no units, every parent is empty"
  )
  one_call <- execute(
    three,
    list(areas, hh, pp),
    seed = 4,
    frame_digest = "none"
  )
  continued <- execute(through, pp, stages = 3, seed = 6, frame_digest = "none")
  for (s in list(one_call, continued)) {
    expect_identical(nrow(s), 0L)
    expect_identical(stage_lines(s), expected)
  }

  # A random-size draw that takes none from pools with units.
  drawn <- two |>
    add_stage(label = "Persons") |>
    draw(frac = 1e-4, method = "bernoulli", on_empty = "silent")
  none <- execute(
    drawn,
    list(areas, hh, persons),
    seed = 4,
    frame_digest = "none"
  )
  expect_identical(nrow(none), 0L)
  expect_identical(
    stage_lines(none),
    c(expected[1:2], "  no units, the draw selected none")
  )
})

test_that("the summary counts empty parents for any values of the other columns", {
  # The area frame and the listing both have `source_code`, with
  # different types, which the sample keeps from the listing.
  areas <- data.frame(ea = 1:6, source_code = letters[1:6])
  listing <- data.frame(
    ea = rep(1:6, each = 5L),
    hh = 1:30,
    source_code = 100L + 1:30
  )
  design <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2, on_empty = "silent")
  first <- execute(design, areas, stages = 1, seed = 4)
  incomplete <- listing[listing$ea != first$ea[1L], ]
  one_call <- execute(
    design,
    list(areas, incomplete),
    seed = 4,
    frame_digest = "none"
  )
  continued <- execute(first, incomplete, seed = 6, frame_digest = "none")
  for (s in list(one_call, continued)) {
    expect_identical(nrow(s), 4L)
    lines <- format(summary(s))
    expect_true("  3/6 clusters" %in% lines)
    expect_true("  4/10 units in 2 pools" %in% lines)
  }
})

test_that("an empty replicate at any position leaves the other replicates complete", {
  areas <- data.frame(ea = 1:9)
  listing <- data.frame(ea = rep(1:9, each = 3), hh = 1:27)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  # Seed 2 gives each replicate a separate area.
  picked <- execute(design, areas, stages = 1, seed = 2, reps = 3)
  expect_identical(anyDuplicated(picked$ea), 0L)
  for (r in 1:3) {
    held <- listing[listing$ea != picked$ea[r], ]
    warned <- FALSE
    s <- withCallingHandlers(
      execute(design, list(areas, held), seed = 2, reps = 3),
      samplyr_warning_digest_unavailable = function(w) {
        warned <<- TRUE
        invokeRestart("muffleWarning")
      }
    )
    # The digest is either unavailable, with a warning, or the stage-1
    # prefix the replicates share.
    digest <- get_frame_digest(s)
    if (is.null(digest)) {
      expect_true(warned)
    } else {
      stage_ids <- vapply(digest$stages, function(x) x$stage_id, integer(1))
      expect_identical(stage_ids, 1L)
    }
    plain <- execute(
      design,
      list(areas, held),
      seed = 2,
      reps = 3,
      frame_digest = "none"
    )
    expect_identical(as.vector(table(factor(s$.replicate, 1:3)))[r], 0L)
    expect_identical(s$.replicate, plain$.replicate)
    expect_identical(s$hh, plain$hh)
  }
  # Each of the three empty replicates reports that its digest is unavailable.
  warned <- 0L
  none <- withCallingHandlers(
    execute(design, list(areas, listing[0, ]), seed = 2, reps = 3),
    samplyr_warning_digest_unavailable = function(w) {
      warned <<- warned + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(warned, 3L)
  expect_identical(nrow(none), 0L)
})
