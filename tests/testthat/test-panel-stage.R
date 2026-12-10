## Stage-aware panel assignment
#
# `panel_stage` names the stage whose selected units are assigned to panels.
# Stage 1 rotates whole primary units. A lower stage rotates units inside
# parents that stay in the survey, which is the address-panel design.

ps_frame <- function() {
  frame <- expand.grid(
    person = 1:2,
    hh = 1:6,
    psu = sprintf("P%d", 1:6),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  frame <- frame[order(frame$psu, frame$hh, frame$person), ]
  frame$hh_stratum <- ifelse(frame$hh <= 3, "small", "large")
  frame$y <- seq_len(nrow(frame))
  rownames(frame) <- NULL
  frame
}

ps_design <- function(hh_take = 4) {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = hh_take) |>
    add_stage() |>
    draw(n = 1)
}

ps_schedule <- function() {
  data.frame(
    panel = rep(1:4, times = 3),
    period = rep(1:3, each = 4),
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
      TRUE
    )
  )
}

ps_master <- function() {
  execute(
    ps_design(),
    ps_frame(),
    seed = 77,
    panels = ps_schedule(),
    panel_stage = 2
  )
}

ps_record <- function(x) attr(x, "metadata")$panel_assignment

## Assignment below the first stage

test_that("panel_stage = 2 rotates households inside retained parents", {
  master <- ps_master()

  # Every selected PSU carries more than one panel.
  by_psu <- tapply(master$.panel, master$psu, function(x) length(unique(x)))
  expect_length(by_psu, 3L)
  expect_true(all(by_psu == 4L))

  # A household is one assignment unit, and its people inherit its panel.
  by_hh <- tapply(
    master$.panel,
    paste(master$psu, master$hh),
    function(x) length(unique(x))
  )
  expect_true(all(by_hh == 1L))
})

test_that("an occasion of a lower-stage master keeps every parent", {
  master <- ps_master()
  occasion <- execute(master, period = 2)

  expect_identical(sort(unique(occasion$psu)), sort(unique(master$psu)))
  expect_identical(nrow(occasion), nrow(master) %/% 2L)
  # Two of four panels active, so the master weight of 6 doubles.
  expect_identical(unique(occasion$.weight), 12)
  expect_identical(sort(unique(occasion$.panel)), c(2L, 3L))
})

test_that("the lower-stage record states its stage, unit and pools", {
  record <- ps_record(ps_master())

  expect_identical(record$version, 8L)
  expect_identical(record$assignment_stage, 2L)
  expect_identical(record$unit, "cluster")
  expect_identical(record$key_vars, c("psu", "hh"))
  # One pool per realized PSU, so every parent rotates.
  expect_identical(record$pool_vars, "psu")
  expect_length(record$pools, 3L)
  expect_identical(
    vapply(record$pools, function(p) p$stratum$psu, character(1)),
    sort(unique(as.data.frame(ps_master())$psu))
  )
  for (pool in record$pools) {
    expect_identical(pool$size, 4L)
    expect_identical(pool$quotas, matrix(1L, nrow = 1, ncol = 4))
  }
})

test_that("a lower-stage stratified stage pools inside each parent", {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(hh_stratum) |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  record <- ps_record(
    execute(design, ps_frame(), seed = 88, panels = 2, panel_stage = 2)
  )

  expect_identical(record$pool_vars, c("psu", "hh_stratum"))
  expect_identical(record$key_vars, c("psu", "hh_stratum", "hh"))
  expect_length(record$pools, 4L)
})

test_that("a terminal stage assigns its own rows", {
  record <- ps_record(
    execute(ps_design(), ps_frame(), seed = 77, panels = 2, panel_stage = 3)
  )

  expect_identical(record$assignment_stage, 3L)
  expect_identical(record$unit, "element")
  expect_identical(record$key_vars, ".sample_id")
  expect_identical(record$pool_vars, c("psu", "hh"))
})

test_that("panel_stage = 1 is what omitting it already did", {
  design <- ps_design()
  frame <- ps_frame()

  explicit <- execute(
    design,
    frame,
    seed = 77,
    panels = ps_schedule(),
    panel_stage = 1
  )
  implicit <- execute(design, frame, seed = 77, panels = ps_schedule())

  expect_identical(explicit$.panel, implicit$.panel)
  expect_identical(explicit$.weight, implicit$.weight)
  expect_identical(ps_record(explicit), ps_record(implicit))
})

## Refusals

test_that("panel_stage without panels is refused", {
  expect_error(
    execute(ps_design(), ps_frame(), seed = 1, panel_stage = 2),
    class = "samplyr_error_panel_stage_not_applicable"
  )
})

test_that("panel_stage must be a single stage number", {
  for (bad in list(0, -1, 2.5, c(1, 2), "two", NA_integer_)) {
    expect_error(
      execute(ps_design(), ps_frame(), seed = 1, panels = 2, panel_stage = bad),
      class = "samplyr_error_panel_stage_value"
    )
  }
})

test_that("panel_stage must name a stage the execution completes", {
  expect_error(
    execute(ps_design(), ps_frame(), seed = 1, panels = 2, panel_stage = 4),
    class = "samplyr_error_panel_stage_unexecuted"
  )
  # Inside the design but not in this partial execution.
  expect_error(
    execute(
      ps_design(),
      ps_frame(),
      stages = 1,
      seed = 1,
      panels = 2,
      panel_stage = 2
    ),
    class = "samplyr_error_panel_stage_unexecuted"
  )
})

test_that("an unexecuted panel_stage is refused before any draw is taken", {
  # A static misuse must not advance the RNG stream.
  after <- withr::with_seed(4, {
    try(
      execute(ps_design(), ps_frame(), seed = 1, panels = 2, panel_stage = 4),
      silent = TRUE
    )
    runif(1)
  })
  expect_identical(after, withr::with_seed(4, runif(1)))
})

test_that("a misspelled panel_stage is named, not read as a frame", {
  expect_error(
    execute(ps_design(), ps_frame(), seed = 1, panels = 2, panel_stag = 2),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("an occasion takes no panel_stage", {
  expect_error(
    execute(ps_master(), period = 2, panel_stage = 2),
    class = "samplyr_error_occasion_extra_arguments"
  )
})

test_that("a within-parent pool too small to rotate is refused", {
  # Two households per PSU and four panels leave some occasions with no
  # household.
  expect_error(
    execute(
      ps_design(hh_take = 2),
      ps_frame(),
      seed = 77,
      panels = ps_schedule(),
      panel_stage = 2
    ),
    class = "samplyr_error_panel_small_pool"
  )
  # The opt-in promotes rather than refuses.
  expect_warning(
    promoted <- execute(
      ps_design(hh_take = 2),
      ps_frame(),
      seed = 77,
      panels = ps_schedule(),
      panel_stage = 2,
      small_pool = "permanent"
    ),
    class = "samplyr_warning_panel_small_pool"
  )
  expect_true(all(vapply(
    ps_record(promoted)$pools,
    function(p) identical(p$permanent_reason, "small_pool"),
    logical(1)
  )))
})

## Continuations

test_that("a continuation can assign from a stage it has just executed", {
  design <- ps_design()
  frame <- ps_frame()
  stage1 <- execute(design, frame, stages = 1, seed = 3)
  continued <- execute(
    stage1,
    frame,
    stages = 2:3,
    seed = 4,
    panels = 2,
    panel_stage = 2
  )

  record <- ps_record(continued)
  expect_identical(record$assignment_stage, 2L)
  expect_identical(record$key_vars, c("psu", "hh"))
})

test_that("a continuation can assign from a stage executed earlier", {
  design <- ps_design()
  frame <- ps_frame()
  stage1 <- execute(design, frame, stages = 1, seed = 3)
  continued <- execute(
    stage1,
    frame,
    stages = 2:3,
    seed = 4,
    panels = 2,
    panel_stage = 1
  )

  record <- ps_record(continued)
  expect_identical(record$assignment_stage, 1L)
  expect_identical(record$key_vars, "psu")
})

## Serialization and replay

test_that("the assignment stage survives a receipt round trip", {
  master <- ps_master()
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(
    write_design(master, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  encoded <- jsonlite::fromJSON(
    path,
    simplifyVector = FALSE
  )$execution$panel_assignment

  expect_identical(encoded$version, 8L)
  expect_identical(encoded$assignment_stage, 2L)
  expect_identical(encoded$unit, "cluster")
  expect_identical(unlist(encoded$key_vars), c("psu", "hh"))
  expect_identical(unlist(encoded$pool_vars), "psu")
})

test_that("replaying a lower-stage master reproduces its assignment", {
  master <- ps_master()
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(
    write_design(master, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  replayed <- replay_design(read_design(path), ps_frame())

  expect_identical(replayed$.panel, master$.panel)
  expect_identical(replayed$.weight, master$.weight)
  expect_identical(ps_record(replayed), ps_record(master))
})

test_that("replay passes the assignment stage back rather than defaulting", {
  # Replaying from stage 1 would give a different assignment, not an error.
  master <- ps_master()
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(
    write_design(master, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  receipt <- jsonlite::fromJSON(path, simplifyVector = FALSE)$execution

  expect_identical(
    samplyr:::decode_panel_stage_argument(
      samplyr:::prepare_receipt_record(receipt$panel_assignment, "A replay")
    ),
    2L
  )

  as_stage_1 <- execute(
    ps_design(),
    ps_frame(),
    seed = 77,
    panels = ps_schedule()
  )
  expect_false(identical(as_stage_1$.panel, master$.panel))
})

test_that("a first-stage receipt replays without the argument", {
  master <- execute(
    ps_design(),
    ps_frame(),
    seed = 77,
    panels = ps_schedule()
  )
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(
    write_design(master, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  receipt <- jsonlite::fromJSON(path, simplifyVector = FALSE)$execution

  # Stage 1 is what an omitted argument already means.
  expect_null(
    samplyr:::decode_panel_stage_argument(
      samplyr:::prepare_receipt_record(receipt$panel_assignment, "A replay")
    )
  )
})

## Reading the record versions

test_that("version 8 is supported and no other is", {
  expect_identical(samplyr:::supported_panel_record_versions, 8L)
  for (version in c(1L, 6L, 7L, 9L)) {
    expect_error(
      samplyr:::check_panel_record_supported(
        list(algorithm = "blocked_random_quota", version = version),
        "A wave"
      ),
      class = "samplyr_error_panel_record_unsupported"
    )
  }
})

## One assignment per master

# An assignment is a record and a `.panel` column together, and the
# continuation guard reads both.

ps_stage1_assigned <- function() {
  execute(ps_design(), ps_frame(), stages = 1, seed = 3, panels = 2)
}

test_that("panels cannot be redeclared once a master carries an assignment", {
  stage1 <- ps_stage1_assigned()

  expect_error(
    execute(
      stage1,
      ps_frame(),
      stages = 2:3,
      seed = 4,
      panels = 2
    ),
    class = "samplyr_error_panels_already_assigned"
  )

  # The record alone would replace a stage-1 assignment with a stage-2 one.
  record_only <- stage1
  record_only$.panel <- NULL
  expect_error(
    suppressWarnings(
      execute(
        record_only,
        ps_frame(),
        stages = 2:3,
        seed = 4,
        panels = 2,
        panel_stage = 2
      ),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_panels_already_assigned"
  )

  # The column alone, with no record behind it.
  column_only <- execute(ps_design(), ps_frame(), stages = 1, seed = 3)
  column_only$.panel <- rep(1:2, length.out = nrow(column_only))
  expect_null(attr(column_only, "metadata")$panel_assignment)
  expect_error(
    suppressWarnings(
      execute(
        column_only,
        ps_frame(),
        stages = 2:3,
        seed = 4,
        panels = 2
      ),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_panels_already_assigned"
  )
})

test_that("a half-assignment is refused even without new panels", {
  stage1 <- ps_stage1_assigned()

  without_column <- stage1
  without_column$.panel <- NULL
  expect_error(
    suppressWarnings(
      execute(
        without_column,
        ps_frame(),
        stages = 2:3,
        seed = 4
      ),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_panel_assignment_incomplete"
  )

  # Labels with no provenance.
  without_record <- execute(ps_design(), ps_frame(), stages = 1, seed = 3)
  without_record$.panel <- rep(1:2, length.out = nrow(without_record))
  expect_error(
    suppressWarnings(
      execute(
        without_record,
        ps_frame(),
        stages = 2:3,
        seed = 4
      ),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_panel_assignment_incomplete"
  )
})

test_that("a complete assignment still continues", {
  stage1 <- ps_stage1_assigned()
  continued <- execute(stage1, ps_frame(), stages = 2:3, seed = 4)

  expect_true(".panel" %in% names(continued))
  expect_identical(ps_record(continued)$assignment_stage, 1L)
  # Neither a record nor a column is a sample with no panels.
  plain <- execute(ps_design(), ps_frame(), stages = 1, seed = 3)
  expect_false(
    ".panel" %in% names(execute(plain, ps_frame(), stages = 2:3, seed = 4))
  )
})

test_that("a window of a lower-stage master gives a constant outcome no variance", {
  skip_if_not_installed("survey")
  # Every EA has eight households of y = 10, so the window total is the
  # same in every sample (closed form: variance 0). Three households per EA
  # fill four panels unevenly.
  frame <- expand.grid(hh = 1:8, ea = 1:40)
  frame$y <- 10
  frame$mos <- 10
  schedule <- data.frame(
    panel = rep(1:4, times = 3),
    period = rep(1:3, each = 4),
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
      TRUE
    )
  )
  for (method in c("srswor", "pps_brewer")) {
    first <- sampling_design() |> add_stage() |> cluster_by(ea)
    first <- if (method == "srswor") {
      draw(first, n = 10)
    } else {
      draw(first, n = 10, method = method, mos = mos)
    }
    master <- first |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 3) |>
      execute(frame, seed = 1, panels = schedule, panel_stage = 2)
    for (period in list(1, 1:2)) {
      window <- execute(master, period = period)
      expect_equal(sum(window$.weight * window$y), 3200, tolerance = 1e-12)
      se <- survey::SE(survey::svytotal(~y, as_svydesign(window)))
      expect_lt(as.vector(se), 1e-6)
    }
  }
})
