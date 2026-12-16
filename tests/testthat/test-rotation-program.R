## Rotation programs: linking selections across frame vintages

# Two panels, each active for two of the three occasions. Every occasion
# activates one panel, so r_min is 1 and blocks are 2K.
startup_schedule <- function() {
  data.frame(
    panel = rep(1:2, times = 3),
    period = rep(1:3, each = 2),
    active = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)
  )
}

program_startup <- function(seed = 1) {
  sampling_design() |>
    draw(n = 40) |>
    execute(
      data.frame(id = 1:200, value = seq_len(200) / 200),
      seed = seed,
      panels = startup_schedule()
    )
}

# A census refreshment selection from an entrant register: disjoint from
# the master by construction, and never partitioned.
program_intake <- function(seed = 2) {
  sampling_design() |>
    draw(n = 12) |>
    execute(
      data.frame(id = 201:260, value = seq_len(60) / 60),
      seed = seed
    )
}

program_schedule <- function() {
  rbind(
    transform(startup_schedule(), selection = "startup"),
    data.frame(
      selection = "intake_2",
      panel = 1L,
      period = 1:3,
      active = c(FALSE, TRUE, TRUE)
    )
  )
}

two_selection_program <- function() {
  rotation_program(
    selections = list(startup = program_startup(), intake_2 = program_intake()),
    entry_period = c(startup = 1, intake_2 = 2),
    schedule = program_schedule()
  )
}

## Construction

test_that("a program records its selections, entry periods and completed schedule", {
  program <- two_selection_program()

  expect_s3_class(program, "rotation_program")
  expect_identical(names(program$selections), c("startup", "intake_2"))
  expect_identical(program$entry_period, c(startup = 1L, intake_2 = 2L))
  expect_identical(program$panels, c(startup = 2L, intake_2 = 1L))
  expect_identical(
    program$occasions,
    data.frame(period = 1:3, subround = rep(1L, 3))
  )

  # Completed grid: 2 panels of startup plus 1 of period_2, over 3 periods.
  expect_identical(nrow(program$schedule), 9L)
  expect_identical(
    names(program$schedule),
    c("occasion", "selection", "panel", "period", "subround", "active")
  )
  expect_false(any(is.na(program$schedule$active)))
})

test_that("a one-selection schedule may omit the selection column", {
  startup <- program_startup()

  program <- rotation_program(
    selections = list(startup = startup),
    entry_period = c(startup = 1),
    schedule = startup_schedule()
  )

  expect_identical(unique(program$schedule$selection), "startup")
  expect_identical(nrow(program$schedule), 6L)
})

test_that("a schedule for several selections must name them", {
  expect_error(
    rotation_program(
      selections = list(a = program_startup(), b = program_intake()),
      entry_period = c(a = 1, b = 2),
      schedule = startup_schedule()
    ),
    class = "samplyr_error_schedule_columns"
  )
})

test_that("activity that stops and starts again is accepted", {
  # Active, inactive, active again, as in a 4-8-4 rotation by design.
  schedule <- data.frame(
    panel = rep(1:2, times = 4),
    period = rep(1:4, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE)
  )
  master <- sampling_design() |>
    draw(n = 40) |>
    execute(data.frame(id = 1:200, v = 1:200), seed = 3, panels = schedule)

  program <- rotation_program(
    selections = list(m = master),
    entry_period = c(m = 1),
    schedule = schedule
  )

  live <- program$schedule[program$schedule$active, ]
  expect_identical(live$occasion[live$panel == 1L], c(1L, 3L))
})

## Registry validation

test_that("selections must be complete, unmodified, named samples", {
  startup <- program_startup()

  expect_error(
    rotation_program(list(), c(a = 1), startup_schedule()),
    class = "samplyr_error_program_selections"
  )
  expect_error(
    rotation_program(list(startup), c(startup = 1), startup_schedule()),
    class = "samplyr_error_program_selection_names"
  )
  expect_error(
    rotation_program(
      list(a = startup, a = startup),
      c(a = 1),
      startup_schedule()
    ),
    class = "samplyr_error_program_selection_names"
  )
  expect_error(
    rotation_program(
      list(a = data.frame(x = 1)),
      c(a = 1),
      startup_schedule()
    ),
    class = "samplyr_error_program_selections"
  )

  modified <- startup
  modified$.weight <- modified$.weight * 2
  expect_error(
    rotation_program(list(a = modified), c(a = 1), startup_schedule()),
    class = "samplyr_error_modified_sample"
  )

  materialized <- execute(startup, period = 1)
  expect_error(
    rotation_program(list(a = materialized), c(a = 1), startup_schedule()),
    class = "samplyr_error_program_selection_is_occasion"
  )

  design <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(g) |>
    draw(n = 2) |>
    add_stage("Units") |>
    draw(n = 3)
  partial <- execute(
    design,
    data.frame(g = rep(1:10, each = 5), id = 1:50),
    stages = 1,
    seed = 1
  )
  expect_error(
    rotation_program(list(a = partial), c(a = 1), startup_schedule()),
    class = "samplyr_error_program_selection_incomplete"
  )
})

test_that("entry periods are declared for every selection and within range", {
  startup <- program_startup()

  expect_error(
    rotation_program(list(a = startup), c(a = 0), startup_schedule()),
    class = "samplyr_error_program_entry_values"
  )
  expect_error(
    rotation_program(list(a = startup), c(a = 1.5), startup_schedule()),
    class = "samplyr_error_program_entry_values"
  )
  expect_error(
    rotation_program(list(a = startup), c(b = 1), startup_schedule()),
    class = "samplyr_error_program_entry_names"
  )
  expect_error(
    rotation_program(list(a = startup), 1, startup_schedule()),
    class = "samplyr_error_program_entry_names"
  )
  expect_error(
    rotation_program(list(a = startup), c(a = 9), startup_schedule()),
    class = "samplyr_error_program_entry_range"
  )
})

## Schedule validation

test_that("rotation program schedules are rejected with one class per kind of defect", {
  startup <- program_startup()
  one <- function(schedule, entry = c(startup = 1)) {
    rotation_program(
      selections = list(startup = startup),
      entry_period = entry,
      schedule = schedule
    )
  }

  expect_error(
    one(data.frame(panel = 1:2)),
    class = "samplyr_error_schedule_columns"
  )
  expect_error(one(list(panel = 1)), class = "samplyr_error_schedule_columns")

  expect_error(
    one(data.frame(selection = "nope", panel = 1, period = 1)),
    class = "samplyr_error_program_schedule_selection"
  )
  expect_error(
    one(data.frame(panel = c(1, 1), period = c(1, 1))),
    class = "samplyr_error_schedule_duplicates"
  )
  expect_error(
    one(data.frame(panel = c(1, 1), period = c(1, 3))),
    class = "samplyr_error_schedule_gap"
  )
  expect_error(
    one(data.frame(panel = c(1, 5), period = c(1, 1))),
    class = "samplyr_error_program_schedule_panel"
  )
  expect_error(
    one(data.frame(panel = 1, period = 1, active = "yes")),
    class = "samplyr_error_schedule_active"
  )
  expect_error(
    one(data.frame(panel = 1:2, period = c(1, 1), active = c(FALSE, FALSE))),
    class = "samplyr_error_schedule_idle_occasion"
  )
})

test_that("a selection may not be active before it enters", {
  expect_error(
    rotation_program(
      selections = list(
        startup = program_startup(),
        intake_2 = program_intake()
      ),
      entry_period = c(startup = 1, intake_2 = 3),
      schedule = program_schedule()
    ),
    class = "samplyr_error_program_activation_before_entry"
  )
})

test_that("a registered selection must be active at some occasion", {
  schedule <- program_schedule()
  schedule$active[schedule$selection == "intake_2"] <- FALSE

  expect_error(
    rotation_program(
      selections = list(
        startup = program_startup(),
        intake_2 = program_intake()
      ),
      entry_period = c(startup = 1, intake_2 = 2),
      schedule = schedule
    ),
    class = "samplyr_error_program_idle_selection"
  )
})

test_that("a schedule cannot activate fewer panels than the blocks were built for", {
  # Two of four panels active at every occasion give r_min = 2 and blocks of K.
  lean <- data.frame(
    panel = rep(1:4, times = 2),
    period = rep(1:2, each = 4),
    active = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
  )
  master <- sampling_design() |>
    draw(n = 80) |>
    execute(data.frame(id = 1:400, v = 1:400), seed = 4, panels = lean)

  record <- attr(master, "metadata")$panel_assignment
  expect_identical(record$r_min, 2L)
  expect_identical(record$block_size, 4L)

  thinner <- lean
  thinner$active <- c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)

  expect_error(
    rotation_program(list(m = master), c(m = 1), thinner),
    class = "samplyr_error_program_block_size"
  )

  # The schedule it was drawn with is of course acceptable.
  expect_s3_class(
    rotation_program(list(m = master), c(m = 1), lean),
    "rotation_program"
  )
})

## Drawing an occasion

test_that("an occasion contains only the active selections, each with its own receipt", {
  program <- two_selection_program()

  occasion_1 <- execute(program, period = 1)
  expect_identical(names(occasion_1), "startup")

  occasion_2 <- execute(program, period = 2)
  expect_identical(names(occasion_2), c("startup", "intake_2"))
  expect_s3_class(occasion_2, "rotation_occasion")
  expect_identical(attr(occasion_2, "period"), 2L)
  expect_identical(attr(occasion_2, "subround"), 1L)

  for (nm in names(occasion_2)) {
    part <- occasion_2[[nm]]
    expect_s3_class(part, "tbl_sample")
    expect_true(sample_realization_status(part)$ok)

    record <- attr(part, "metadata")$occasion
    expect_identical(record$occasion, 2L)
    expect_identical(record$selection, nm)
    expect_identical(record$entry_period, unname(program$entry_period[[nm]]))
  }
})

test_that("a selection divided into panels has its exact activation factor", {
  program <- two_selection_program()
  occasion_2 <- execute(program, period = 2)

  master <- program$selections$startup
  live <- occasion_2$startup

  # One of two panels, blocks of 2K = 4 with a quota of two each: 2/4.
  factor <- live$.weight /
    master$.weight[match(live$.sample_id, master$.sample_id)]
  expect_identical(unique(factor), 2)
  expect_setequal(unique(live$.panel), 1L)
})

test_that("a census selection is activated in full, with factor one", {
  program <- two_selection_program()
  occasion_2 <- execute(program, period = 2)

  intake <- program$selections$intake_2
  live <- occasion_2$intake_2

  expect_identical(nrow(live), nrow(intake))
  expect_identical(live$.weight, intake$.weight)
  expect_identical(attr(live, "metadata")$occasion$active_panels, 1L)
  # Never partitioned, so it never gained a panel column.
  expect_false(".panel" %in% names(live))
})

test_that("the occasion route rejects other execution input on a program", {
  program <- two_selection_program()

  expect_error(
    execute(program),
    class = "samplyr_error_program_occasion_required"
  )
  expect_error(
    execute(program, period = 2, seed = 1),
    class = "samplyr_error_occasion_extra_arguments"
  )
  expect_error(
    execute(program, data.frame(id = 1), period = 2),
    class = "samplyr_error_occasion_extra_arguments"
  )
  expect_error(
    execute(program, period = 2, frame_digest = "full"),
    class = "samplyr_error_occasion_extra_arguments"
  )
  expect_error(
    execute(program, period = 9),
    class = "samplyr_error_occasion_undeclared"
  )

  expect_error(
    execute(program, period = 2, seed = 1),
    regexp = "Every input of an occasion is stored with the program",
    class = "samplyr_error_occasion_extra_arguments"
  )
  expect_error(
    execute(program, period = 2, seed = 1),
    regexp = "components already assigned in the program",
    class = "samplyr_error_occasion_extra_arguments"
  )
})

## The collection is not a sample

test_that("an occasion bound into one table is a data frame that cannot be exported", {
  occasion_2 <- execute(two_selection_program(), period = 2)
  flat <- as.data.frame(occasion_2)

  expect_identical(class(flat), "data.frame")
  expect_false(is_tbl_sample(flat))
  expect_identical(names(flat)[1], ".selection")
  expect_setequal(unique(flat$.selection), c("startup", "intake_2"))
  expect_identical(nrow(flat), sum(vapply(occasion_2, nrow, integer(1))))
})

test_that("the survey export rejects the occasion by name", {
  skip_if_not_installed("survey")
  occasion_2 <- execute(two_selection_program(), period = 2)

  expect_error(
    as_svydesign(occasion_2),
    class = "samplyr_error_rotation_occasion_not_combinable"
  )
  expect_error(
    as_svrepdesign(occasion_2),
    class = "samplyr_error_rotation_occasion_not_combinable"
  )
  skip_if_not_installed("srvyr")
  expect_error(
    srvyr::as_survey_design(occasion_2),
    class = "samplyr_error_rotation_occasion_not_combinable"
  )
  expect_error(
    srvyr::as_survey_rep(occasion_2),
    class = "samplyr_error_rotation_occasion_not_combinable"
  )
})

test_that("programs and occasions print", {
  program <- two_selection_program()

  # Startup's panels are active at periods 1 to 3, intake_2 enters at 2.
  expect_identical(
    capture.output(print(program)),
    c(
      "Rotation program (2 selections, 3 periods)",
      "",
      "selection  rows  panels  entry  active",
      "startup      40       2      1  1 to 3",
      "intake_2     12       1      2  2 and 3"
    )
  )
  occasion <- execute(program, period = 2)
  expect_identical(
    capture.output(print(occasion)),
    c(
      "Rotation occasion (period 2)",
      "",
      "selection  rows  panels",
      "startup      20  1",
      "intake_2     12  1"
    )
  )
  expect_identical(capture.output(print(occasion)), format(occasion))
  expect_error(print(program, nope = 1), class = "rlib_error_dots_nonempty")
})

## Issue counts and the plan figure they are compared against

test_that("a census selection is counted in the units of the plan", {
  # svyplan's `integer_issue` counts units issued, not the rows they span.
  population <- data.frame(
    psu = rep(sprintf("p%02d", 1:40), each = 10),
    hh = sprintf("h%04d", 1:400),
    stringsAsFactors = FALSE
  )
  whole <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    execute(population, seed = 5)

  expect_identical(nrow(whole), 80L)
  expect_identical(attr(whole, "metadata")$n_selected, 80L)
  expect_identical(selection_issue_count(whole), 8)

  # The same design with panels reaches the record branch, which agrees.
  panelled <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    execute(
      population,
      seed = 5,
      panels = data.frame(
        panel = rep(1:2, times = 2),
        period = rep(1:2, each = 2),
        active = c(TRUE, FALSE, FALSE, TRUE)
      )
    )
  expect_identical(
    attr(panelled, "metadata")$panel_assignment$unit,
    "cluster"
  )
  expect_identical(
    selection_issue_count(panelled),
    selection_issue_count(whole)
  )

  # Unclustered, a row is a unit.
  flat <- sampling_design() |>
    draw(n = 12) |>
    execute(data.frame(id = 1:200), seed = 2)
  expect_identical(selection_issue_count(flat), 12)
})

test_that("the rotation-occasion error recommends an export that runs", {
  program <- two_selection_program()
  occasion <- execute(program, period = 2)

  # The component route the message recommends exports the selection's
  # occasion.
  expect_error(
    as_svydesign(occasion),
    regexp = "Export each sample of the occasion separately",
    class = "samplyr_error_rotation_occasion_not_combinable"
  )
  expect_no_match(
    conditionMessage(tryCatch(as_svydesign(occasion), error = identity)),
    "once the activation phase is supported",
    fixed = TRUE
  )
  skip_if_not_installed("survey")
  expect_s3_class(as_svydesign(occasion[["startup"]]), "survey.design2")
})

test_that("a census selection is excluded from an occasion where its panel is inactive", {
  # A single inactive selection empties the occasion and is an error, so a
  # second is needed.
  frame <- data.frame(id = sprintf("U%03d", 1:120))
  master_sched <- data.frame(
    panel = rep(1:2, 3),
    period = rep(1:3, each = 2),
    active = rep(TRUE, 6)
  )
  partitioned <- execute(
    sampling_design() |> draw(n = 40),
    frame,
    seed = 21,
    panels = master_sched
  )
  solo <- execute(
    sampling_design() |> draw(n = 20),
    data.frame(id = sprintf("B%03d", 1:60)),
    seed = 22
  )
  expect_null(attr(solo, "metadata")$panel_assignment)

  schedule <- data.frame(
    selection = c(rep("main", 6), rep("solo", 3)),
    panel = c(rep(1:2, 3), rep(1L, 3)),
    period = c(rep(1:3, each = 2), 1:3),
    active = c(rep(TRUE, 6), TRUE, FALSE, TRUE)
  )
  program <- rotation_program(
    selections = list(main = partitioned, solo = solo),
    entry_period = c(main = 1L, solo = 1L),
    schedule = schedule
  )

  rows <- function(occasion, selection) {
    if (!selection %in% names(occasion)) {
      return(0L)
    }
    nrow(as.data.frame(occasion[[selection]]))
  }

  # Named selections, not a row count, so 40 rows cannot pass by chance.
  expect_setequal(names(execute(program, period = 1)), c("main", "solo"))
  expect_setequal(names(execute(program, period = 2)), "main")
  expect_setequal(names(execute(program, period = 3)), c("main", "solo"))

  expect_identical(rows(execute(program, period = 2), "solo"), 0L)
  expect_identical(rows(execute(program, period = 1), "solo"), 20L)

  # Activating a complete selection is not a subsample, so weights are unscaled.
  live <- as.data.frame(execute(program, period = 1)[["solo"]])
  expect_equal(
    live$.weight,
    as.data.frame(solo)$.weight[match(live$id, solo$id)]
  )
})

test_that("a part of an occasion drawn with a count of panels prints and replays from its receipt", {
  frame <- data.frame(id = 1:200, value = (1:200) %% 7)
  startup <- sampling_design() |>
    draw(n = 40) |>
    execute(frame, seed = 1, panels = 2)
  entrants <- sampling_design() |>
    draw(n = 12) |>
    execute(data.frame(id = 201:260, value = 1), seed = 2)
  schedule <- rbind(
    data.frame(
      selection = "startup",
      panel = rep(1:2, times = 3),
      period = rep(1:3, each = 2),
      active = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)
    ),
    data.frame(
      selection = "entrants",
      panel = 1,
      period = 1:3,
      active = c(FALSE, TRUE, TRUE)
    )
  )
  program <- rotation_program(
    selections = list(startup = startup, entrants = entrants),
    entry_period = c(startup = 1, entrants = 2),
    schedule = schedule
  )
  part <- execute(program, period = 2)[["startup"]]
  expect_null(attr(part, "metadata")$panel_assignment$schedule)
  expect_output(print(part), "period 2", fixed = TRUE)
  expect_no_error(utils::capture.output(summary(part)))
  replayed <- replay_design(
    read_design(design_json(part, frame = frame)),
    frame
  )
  expect_identical(as.data.frame(replayed)$id, as.data.frame(part)$id)
  expect_equal(as.data.frame(replayed)$.weight, as.data.frame(part)$.weight)
})

test_that("a named through is read by its names", {
  plan <- list(horizon = 6L, subrounds = 3L)
  # Period 2, subround 3 is the sixth occasion of three subrounds a period.
  expect_identical(plan_through_occasion(plan, c(period = 2, subround = 3)), 6L)
  expect_identical(plan_through_occasion(plan, c(subround = 3, period = 2)), 6L)
  expect_identical(plan_through_occasion(plan, c(2, 3)), 6L)
  expect_error(
    plan_through_occasion(plan, c(per = 2, sub = 3)),
    class = "samplyr_error_program_through"
  )
})

test_that("an occasion of a program with subrounds names its subround", {
  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(data.frame(id = 1:100), seed = 1, panels = 2)
  schedule <- data.frame(
    selection = "s",
    panel = rep(1:2, 4),
    period = rep(1:2, each = 4),
    subround = rep(rep(1:2, each = 2), 2),
    active = rep(c(TRUE, FALSE, FALSE, TRUE), 2)
  )
  program <- rotation_program(
    selections = list(s = sample),
    entry_period = c(s = 1),
    schedule = schedule
  )
  expect_output(
    print(execute(program, period = 1, subround = 1)),
    "period 1, subround 1",
    fixed = TRUE
  )
  expect_error(
    print(execute(program, period = 1, subround = 1), extra = 1),
    class = "rlib_error_dots_nonempty"
  )
})

test_that("a program occasion numbers each visit by the program's schedule", {
  frame <- data.frame(id = 1:40)
  # Panel 1 is active at periods 1 and 2, panel 2 at periods 1 and 3.
  program_schedule <- data.frame(
    panel = rep(1:2, times = 3),
    period = rep(1:3, each = 2),
    active = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)
  )
  by_hand <- list(c(`1` = 1L, `2` = 1L), c(`1` = 2L), c(`2` = 2L))
  counted <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 2, panels = 2)
  # A selection drawn with a separate schedule, which the program overrides.
  own <- data.frame(
    panel = rep(1:2, times = 3),
    period = rep(1:3, each = 2),
    active = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE)
  )
  scheduled <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 2, panels = own)
  for (selection in list(counted, scheduled)) {
    program <- rotation_program(list(a = selection), c(a = 1), program_schedule)
    for (p in 1:3) {
      part <- as.data.frame(execute(program, period = p)$a)
      visits <- c(tapply(part$.visit, part$.panel, unique))
      expect_identical(
        visits[names(by_hand[[p]])],
        by_hand[[p]],
        info = paste("period", p)
      )
    }
  }
})

## A start-up master whose panels open several cohorts

# Two panels of EAs. Panel 1 opens a cohort of households at periods 1 and 3,
# panel 2 at periods 2 and 4.
cohort_program_parts <- function() {
  schedule <- data.frame(
    panel = rep(1:2, each = 4),
    period = rep(1:4, 2),
    visit = c(1, 2, 1, 2, NA, 1, 2, 1)
  )
  schedule$active <- !is.na(schedule$visit)
  listing <- data.frame(ea = rep(1:12, each = 10), hh = 1:120)
  listing$y <- listing$hh %% 7
  master <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 6) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    execute(data.frame(ea = 1:12), panels = schedule, stages = 1, seed = 1)
  refresh <- sampling_design() |>
    draw(n = 4) |>
    execute(data.frame(id = 1:20, y = 1:20), seed = 2)
  program_schedule <- rbind(
    cbind(selection = "startup", schedule[c("panel", "period", "active")]),
    data.frame(
      selection = "period_2",
      panel = 1,
      period = 1:4,
      active = c(FALSE, TRUE, TRUE, TRUE)
    )
  )
  list(
    master = master,
    listing = listing,
    refresh = refresh,
    schedule = program_schedule
  )
}

cohort_program <- function(parts, master = parts$master) {
  rotation_program(
    list(startup = master, period_2 = parts$refresh),
    entry_period = c(startup = 1, period_2 = 2),
    schedule = parts$schedule
  )
}

test_that("a start-up master with cohorts gives its occasions", {
  parts <- cohort_program_parts()
  master <- parts$master
  for (p in 1:3) {
    master <- execute(master, parts$listing, period = p, seed = 10 + p)
  }
  program <- cohort_program(parts, master)
  for (p in 1:3) {
    component <- execute(program, period = p)$startup
    own <- execute(master, period = p)
    expect_identical(component$hh, own$hh, info = p)
    expect_identical(component$.weight, own$.weight, info = p)
    expect_identical(component$.visit, own$.visit, info = p)
    expect_identical(sample_occasion(component)$selection, "startup")
    expect_identical(sample_occasion(component)$period, p)
  }

  # Period 4 opens a cohort the master has not drawn.
  expect_error(
    execute(program, period = 4),
    class = "samplyr_error_occasion_incomplete_master"
  )
  master <- execute(master, parts$listing, period = 4, seed = 14)
  component <- execute(cohort_program(parts, master), period = 4)$startup
  expect_identical(component$hh, execute(master, period = 4)$hh)

  # A component has no receipt, as an occasion of its master has none.
  expect_error(
    write_design(component, tempfile(fileext = ".json")),
    class = "samplyr_error_serialize_occasion_provisional"
  )
})

test_that("a selection with cohorts keeps its own schedule and enters at period 1", {
  parts <- cohort_program_parts()
  master <- execute(parts$master, parts$listing, period = 1, seed = 11)
  changed <- parts$schedule
  at <- changed$selection == "startup" &
    changed$panel == 2 &
    changed$period == 1
  changed$active[at] <- TRUE
  expect_error(
    rotation_program(
      list(startup = master, period_2 = parts$refresh),
      entry_period = c(startup = 1, period_2 = 2),
      schedule = changed
    ),
    "Panel 2 at period 1",
    class = "samplyr_error_program_cohort_schedule"
  )
  late <- parts$schedule
  late$active[late$selection == "startup" & late$period == 1] <- FALSE
  late$active[late$selection == "period_2" & late$period == 1] <- TRUE
  expect_error(
    rotation_program(
      list(startup = master, period_2 = parts$refresh),
      entry_period = c(startup = 2, period_2 = 1),
      schedule = late
    ),
    "must enter at period 1",
    class = "samplyr_error_program_cohort_schedule"
  )
})

test_that("a cohort master enters a program built from its svyplan schedule", {
  skip_if_slow()
  # Retained PSUs take a new cohort of 12 households as each one ends.
  plan <- svyplan::design_schedule(
    svyplan::n_panel(
      svyplan::n_prop(p = 0.5, moe = 0.05),
      retention = rep(0.9, 3),
      resp_rate = 0.8,
      design = "rotating",
      start = "immediate",
      rotation = "2-2-2"
    ),
    horizon = 10,
    horizon_policy = "continuing",
    refreshment = "whole_vintage",
    take = 12,
    retain_psus = TRUE
  )
  listing <- data.frame(ea = rep(1:200, each = 40))
  listing$hh <- seq_len(nrow(listing))
  master <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 72) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 12) |>
    execute(data.frame(ea = 1:200), panels = plan, stages = 1, seed = 1)
  for (p in 1:3) {
    master <- execute(master, listing, period = p, seed = 10 + p)
  }
  program <- rotation_program(
    list(startup = master),
    schedule = plan,
    through = 3
  )
  for (p in 1:3) {
    component <- execute(program, period = p)$startup
    own <- execute(master, period = p)
    expect_identical(component$hh, own$hh, info = p)
    expect_identical(component$.weight, own$.weight, info = p)
    expect_identical(component$.visit, own$.visit, info = p)
  }
})
