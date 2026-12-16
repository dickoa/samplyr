# One register per stage, and the continuation linkage between them.
# Fixtures are in helper-stage-registers.R.

## Golden equivalence
#
# The three frame shapes select the same elements and weights under one RNG
# stream, with an explicit `stages` on every intermediate call.

test_that("all three frame spellings select identically under one RNG stream", {
  design <- mf_design()

  all_at_once <- execute(
    design,
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  continued <- withr::with_seed(7, {
    s1 <- execute(design, mf_schools(), stages = 1)
    s2 <- execute(s1, mf_classes(), stages = 2)
    execute(s2, mf_students(), stages = 3)
  })

  hierarchical <- execute(design, mf_hierarchy(), seed = 7)

  expect_identical(mf_keys(all_at_once), mf_keys(continued))
  expect_identical(mf_keys(all_at_once), mf_keys(hierarchical))

  for (col in c(".weight", ".weight_1", ".weight_2", ".weight_3")) {
    expect_identical(all_at_once[[col]], continued[[col]], info = col)
    expect_identical(all_at_once[[col]], hierarchical[[col]], info = col)
  }

  expect_identical(get_stages_executed(all_at_once), 1:3)
  expect_identical(get_stages_executed(continued), 1:3)
})

test_that("per-call seeds are a different RNG boundary, not an equivalence", {
  design <- mf_design()

  one_call <- execute(
    design,
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )
  s1 <- execute(design, mf_schools(), stages = 1, seed = 101)
  s2 <- execute(s1, mf_classes(), stages = 2, seed = 102)
  per_call <- execute(s2, mf_students(), stages = 3, seed = 103)

  expect_s3_class(per_call, "tbl_sample")
  expect_false(identical(mf_keys(one_call), mf_keys(per_call)))
})

test_that("the fixture reproduces its documented compound weights", {
  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  expect_identical(nrow(sample), 4L)
  expect_equal(unique(sample$.weight_1), 2)
  expect_equal(unique(sample$.weight_2), 2)
  expect_equal(unique(sample$.weight_3), 3 / 2)
  expect_equal(unique(sample$.weight), 6)
  expect_equal(sum(sample$.weight), nrow(mf_students()))
})

## Frame scheduling

test_that("the frame count must be one or one per executed stage", {
  design <- mf_design()

  expect_error(
    execute(design, mf_schools(), mf_classes(), seed = 7),
    class = "samplyr_error_frame_count"
  )
  expect_error(
    execute(
      design,
      mf_schools(),
      mf_classes(),
      mf_students(),
      mf_students(),
      seed = 7
    ),
    class = "samplyr_error_frame_count"
  )
  # Two frames for the two stages this call executes is the exact count.
  expect_s3_class(
    execute(design, mf_schools(), mf_classes(), stages = 1:2, seed = 7),
    "tbl_sample"
  )
})

test_that("the frame count error names the stages being executed", {
  # Labels are optional, so the message gives the position in both cases.
  expect_error(
    execute(mf_design(), mf_schools(), mf_classes(), seed = 7),
    "stage 1 \"Schools\"",
    class = "samplyr_error_frame_count"
  )

  unlabelled <- sampling_design() |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)
  expect_error(
    execute(unlabelled, mf_schools(), mf_classes(), mf_students(), seed = 7),
    "stage 1(?! \")",
    perl = TRUE,
    class = "samplyr_error_frame_count"
  )
})

test_that("a check before drawing words its frame errors as reading", {
  design <- mf_design()
  short <- list(mf_schools(), mf_classes())
  expect_error(
    execute(design, short, seed = 7),
    "This call executes 3 stages, and",
    class = "samplyr_error_frame_count"
  )
  for (check in list(variance_estimators, frame_summary, validate_frame)) {
    expect_error(
      check(design, short),
      "This call reads 3 stages without selection",
      class = "samplyr_error_frame_count"
    )
  }
  # Before a draw, the parents are every unit the stage above can select.
  gap <- list(mf_schools(), mf_classes_without_s4(), mf_students())
  for (check in list(variance_estimators, frame_summary)) {
    expect_error(
      check(design, gap),
      "that can be selected at the previous stage",
      class = "samplyr_error_frame_missing_parent"
    )
  }
  expect_error(
    suppressWarnings(
      execute(design, gap, seed = 1),
      classes = "samplyr_warning_frame_incomplete_register"
    ),
    "selected at the previous stage",
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("frame names are diagnostic and position controls the mapping", {
  design <- mf_design()

  positional <- execute(
    design,
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )
  named <- execute(
    design,
    schools = mf_schools(),
    classes = mf_classes(),
    students = mf_students(),
    seed = 7
  )
  # Names that do not match the stage labels still map by position.
  misnamed <- execute(
    design,
    third = mf_schools(),
    first = mf_classes(),
    second = mf_students(),
    seed = 7
  )

  expect_identical(mf_keys(positional), mf_keys(named))
  expect_identical(mf_keys(positional), mf_keys(misnamed))
})

test_that("a static misuse fails before the RNG stream advances", {
  design <- mf_design()
  set.seed(99)
  before <- .Random.seed

  try(execute(design, mf_schools(), mf_classes(), seed = 7), silent = TRUE)
  expect_identical(.Random.seed, before)

  try(execute(design, mf_schools(), stages = 2, seed = 7), silent = TRUE)
  expect_identical(.Random.seed, before)
})

test_that("only the first frame of a new design may be a tbl_sample", {
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = seq_len(200)
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)

  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3)

  expect_error(
    execute(design, frame, phase1, seed = 2),
    class = "samplyr_error_phase_frame_position"
  )

  # In first position it is the previous phase, which is supported.
  expect_s3_class(execute(design, phase1, seed = 2), "tbl_sample")
})

test_that("an element stage may be terminal but cannot be continued", {
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = seq_len(200)
  )
  design <- sampling_design() |>
    add_stage("Elements") |>
    draw(n = 40) |>
    add_stage("Within") |>
    cluster_by(psu) |>
    draw(n = 2)

  # Executing it alone is permitted: nothing samples within it.
  s1 <- execute(design, frame, stages = 1, seed = 3)
  expect_identical(get_stages_executed(s1), 1L)

  # Continuing it is not: stage 1 named no units.
  expect_error(
    execute(s1, frame, stages = 2, seed = 4),
    class = "samplyr_error_stage_parent_id"
  )
})

## Strict stage transitions

test_that("linkage never reaches a join without a resolved key", {
  # The guard keeps a join from an empty `by`, which dplyr takes as cross join.
  design <- sampling_design() |>
    draw(n = 5) |>
    add_stage() |>
    draw(n = 2)
  frame <- data.frame(id = 1:20)

  expect_error(
    samplyr:::link_stage_frame(frame, frame, design, stage_idx = 2L),
    class = "samplyr_error_frame_missing_ancestry"
  )
})

test_that("a row with no parent is filtered, not treated as a frame defect", {
  # An unlinked row matches no selected key and drops out like any other.
  classes <- mf_classes()
  classes$school_id[3] <- NA

  sample <- execute(mf_design(), mf_schools(), classes, mf_students(), seed = 7)

  expect_identical(nrow(sample), 4L)
  # Every selected class comes from a row that named its school.
  linked <- classes[!is.na(classes$school_id), , drop = FALSE]
  selected <- unique(sample[, c("school_id", "class_id")])
  expect_identical(
    nrow(dplyr::anti_join(selected, linked, by = c("school_id", "class_id"))),
    0L
  )
})

test_that("a parent whose only rows are unlinked is a coverage failure", {
  # The coverage check reports a unit represented only by a missing key.
  classes <- mf_classes()
  classes$school_id[classes$school_id == "S4"] <- NA

  expect_warning(
    expect_error(
      execute(mf_design(), mf_schools(), classes, mf_students(), seed = 1),
      class = "samplyr_error_frame_missing_parent"
    ),
    class = "samplyr_warning_frame_incomplete_register"
  )
})

test_that("ancestry NA reporting stays available for explicit preflight", {
  # Strictness belongs to preflight checks, not to sampling.
  classes <- mf_classes()
  classes$school_id[3] <- NA

  expect_error(
    samplyr:::check_parent_key_na(
      classes,
      "school_id",
      mf_design(),
      stage_idx = 2L,
      frame_index = 2L,
      frame_label = NULL
    ),
    class = "samplyr_error_frame_ancestry_na"
  )
})

test_that("ancestry types must be join-compatible", {
  classes <- mf_classes()
  classes$school_id <- seq_len(nrow(classes))

  expect_error(
    execute(mf_design(), mf_schools(), classes, mf_students(), seed = 7),
    class = "samplyr_error_frame_key_type"
  )
})

test_that("compound keys are kept with punctuation and braces", {
  # A key containing cli markup is data, not a template.
  schools <- mf_schools()
  schools$school_id <- c("S/1", "S{2}", "S 3", "S-4")
  classes <- mf_classes()
  classes$school_id <- rep(schools$school_id, each = 2)
  students <- mf_students()
  students$school_id <- rep(schools$school_id, each = 6)

  sample <- execute(mf_design(), schools, classes, students, seed = 7)
  expect_identical(nrow(sample), 4L)
  expect_true(all(sample$school_id %in% schools$school_id))
})

test_that("extra rows for unselected parents do not change the sample", {
  # A national register may serve a design that sampled one region.
  extra_schools <- data.frame(
    school_id = paste0("X", 1:3),
    class_id = "C1",
    stringsAsFactors = FALSE
  )
  padded <- rbind(mf_classes(), extra_schools)

  with_extra <- execute(
    mf_design(),
    mf_schools(),
    padded,
    mf_students(),
    seed = 7
  )
  clean <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  expect_identical(mf_keys(with_extra), mf_keys(clean))
  expect_identical(with_extra$.weight, clean$.weight)
})

test_that("every selected parent missing is reported, not just the first", {
  empty_classes <- mf_classes()[0, , drop = FALSE]

  err <- tryCatch(
    suppressWarnings(
      execute(
        mf_design(),
        mf_schools(),
        empty_classes,
        mf_students(),
        seed = 7
      ),
      classes = "samplyr_warning_frame_incomplete_register"
    ),
    error = function(e) e
  )
  expect_s3_class(err, "samplyr_error_frame_missing_parent")
  expect_match(conditionMessage(err), "2 units")
})

test_that("with-replacement parents are covered once per population unit", {
  # Coverage is per population key, so a parent hit twice needs one set of rows.
  frame <- data.frame(
    psu = rep(1:6, each = 10),
    mos = rep(c(50, 40, 30, 20, 10, 5), each = 10),
    id = seq_len(60),
    y = seq_len(60)
  )
  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 11)

  expect_s3_class(sample, "tbl_sample")
  expect_true(".draw_1" %in% names(sample))
  # A repeated parent contributes an independent second-stage draw.
  expect_gte(max(sample$.draw_1), 1L)
})

test_that("the candidate-register warning fires once per call", {
  classes <- mf_classes_without_s4()

  # Not once per stage, and not once per replicate.
  warnings <- character(0)
  withCallingHandlers(
    execute(mf_design(), mf_schools(), classes, mf_students(), seed = 2),
    samplyr_warning_frame_incomplete_register = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "S4")
})

test_that("one hierarchy sampled three ways gives one sample", {
  # Frame count schedules stages, and cluster_by() identifies the unit.
  design <- mf_design()
  hierarchy <- mf_hierarchy()

  once <- execute(design, hierarchy, seed = 7)
  per_stage <- execute(design, hierarchy, hierarchy, hierarchy, seed = 7)
  continued <- withr::with_seed(7, {
    s1 <- execute(design, hierarchy, stages = 1)
    s2 <- execute(s1, hierarchy, stages = 2)
    execute(s2, hierarchy, stages = 3)
  })

  expect_identical(mf_keys(once), mf_keys(per_stage))
  expect_identical(mf_keys(once), mf_keys(continued))

  for (col in c(".weight", ".weight_1", ".weight_2", ".weight_3")) {
    expect_identical(once[[col]], per_stage[[col]], info = col)
    expect_identical(once[[col]], continued[[col]], info = col)
  }

  # The sampling unit is the distinct compound key, not the row.
  n_schools <- function(x) length(unique(x$school_id))
  n_classes <- function(x) nrow(unique(x[, c("school_id", "class_id")]))
  expect_identical(n_schools(once), n_schools(per_stage))
  expect_identical(n_schools(once), n_schools(continued))
  expect_identical(n_classes(once), n_classes(per_stage))
  expect_identical(n_classes(once), n_classes(continued))
})

## Carry-forward of prior design variables

## Twenty EAs in two strata, each split into one or three segments, and the
## households listed in each segment. Three registers, one per stage.
mos_registers <- function() {
  eas <- data.frame(
    ea = sprintf("e%02d", 1:20),
    stratum = rep(c("A", "B"), each = 10),
    mos = c(seq(60, 240, by = 20), seq(55, 235, by = 20))
  )
  segments <- data.frame(
    ea = rep(eas$ea, ifelse(eas$mos > 150, 3, 1))
  )
  segments$segment <- stats::ave(
    seq_along(segments$ea),
    segments$ea,
    FUN = seq_along
  )
  segments$segment_count <- 20 + 10 * segments$segment
  households <- segments[
    rep(seq_len(nrow(segments)), segments$segment_count + 5),
    c("ea", "segment")
  ]
  households$hh <- seq_len(nrow(households))
  rownames(households) <- NULL
  list(eas = eas, segments = segments, households = households)
}

mos_design <- function(segment_mos = "segment_count") {
  sampling_design() |>
    add_stage("EAs") |>
    stratify_by(stratum) |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_systematic", mos = mos) |>
    add_stage("Segments") |>
    cluster_by(segment) |>
    draw(n = 1, method = "pps_systematic", mos = .data[[segment_mos]]) |>
    add_stage("Households") |>
    draw(n = 10, method = "systematic")
}

test_that("a continuation keeps the measure of size of every completed stage", {
  r <- mos_registers()
  s <- mos_design() |>
    execute(r$eas, seed = 1, stages = 1) |>
    execute(r$segments, seed = 2, stages = 2) |>
    execute(r$households, seed = 3)

  expect_true(all(c("mos", "segment_count") %in% names(s)))
  ea_mos <- stats::setNames(r$eas$mos, r$eas$ea)
  expect_identical(s$mos, unname(ea_mos[s$ea]))
  seg_key <- paste(r$segments$ea, r$segments$segment)
  seg_count <- stats::setNames(r$segments$segment_count, seg_key)
  expect_identical(
    s$segment_count,
    unname(seg_count[paste(s$ea, s$segment)])
  )

  # The stage 1 probability follows from the carried measure:
  # n_h * M_hi / M_h, with M_h the stratum total on the EA register.
  m_h <- tapply(r$eas$mos, r$eas$stratum, sum)
  expect_equal(1 / s$.weight_1, 4 * s$mos / as.vector(m_h[s$stratum]))
  expect_equal(
    1 / s$.weight_2,
    s$segment_count /
      as.vector(tapply(
        r$segments$segment_count,
        r$segments$ea,
        sum
      )[s$ea])
  )
})

test_that("the column of a lower register with the same name is kept", {
  r <- mos_registers()
  # The segment register names its own measure mos, and stage 2 uses it.
  segments <- r$segments
  names(segments)[names(segments) == "segment_count"] <- "mos"

  s1 <- mos_design("mos") |> execute(r$eas, seed = 1, stages = 1)
  s2 <- execute(s1, segments, seed = 2, stages = 2)
  seg_key <- paste(segments$ea, segments$segment)
  own <- stats::setNames(segments$mos, seg_key)
  expect_identical(s2$mos, unname(own[paste(s2$ea, s2$segment)]))

  # A household register with a separate mos column, which no stage
  # selects on, keeps it without a conflict.
  households <- r$households
  households$mos <- 1L
  s <- mos_design() |>
    execute(r$eas, seed = 1, stages = 1) |>
    execute(r$segments, seed = 2, stages = 2) |>
    execute(households, seed = 3)
  expect_true(all(s$mos == 1L))
  expect_true("segment_count" %in% names(s))
})

test_that("every column with one value per selected unit is copied, in every form", {
  r <- mos_registers()
  r$eas$gps <- sprintf("g%02d", 1:20)
  r$segments$seg_name <- paste(r$segments$ea, r$segments$segment, sep = "-")
  design <- mos_design()

  registers <- execute(design, r$eas, r$segments, r$households, seed = 7)
  continued <- withr::with_seed(7, {
    s1 <- execute(design, r$eas, stages = 1)
    s2 <- execute(s1, r$segments, stages = 2)
    execute(s2, r$households, stages = 3)
  })
  one_frame <- execute(
    design,
    merge(merge(r$eas, r$segments), r$households),
    seed = 7
  )

  gps <- stats::setNames(r$eas$gps, r$eas$ea)
  for (s in list(registers, continued, one_frame)) {
    expect_identical(s$gps, unname(gps[s$ea]))
    expect_identical(s$seg_name, paste(s$ea, s$segment, sep = "-"))
  }
  expect_identical(names(continued), names(registers))
  expect_setequal(names(registers), names(one_frame))
})

test_that("a column that varies within a selected unit is not copied", {
  r <- mos_registers()
  # Two rows per EA in the stage-1 register, which differ in `visit` only.
  eas <- r$eas[rep(seq_len(nrow(r$eas)), each = 2), ]
  eas$visit <- rep(1:2, nrow(r$eas))
  eas$gps <- rep(sprintf("g%02d", 1:20), each = 2)
  s <- execute(mos_design(), eas, r$segments, r$households, seed = 1)
  expect_false("visit" %in% names(s))
  expect_true("gps" %in% names(s))

  s1 <- execute(mos_design(), eas, stages = 1, seed = 1)
  s <- execute(s1, r$segments, r$households, seed = 2)
  expect_false("visit" %in% names(s))
  expect_true("gps" %in% names(s))

  # A lower register's own copy wins.
  households <- r$households
  households$gps <- "listed"
  s <- execute(s1, r$segments, households, seed = 2)
  expect_true(all(s$gps == "listed"))
})

test_that("an earlier stage's measure never stands in for this stage's", {
  r <- mos_registers()
  # Stage 2 requires mos, and the segment register does not have it.
  s1 <- mos_design("mos") |> execute(r$eas, seed = 1, stages = 1)
  expect_error(
    execute(s1, r$segments, seed = 2, stages = 2),
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("a stratum introduced at a later stage is also kept", {
  classes <- mf_classes()
  classes$track <- rep(c("Science", "Arts"), times = 4)

  design <- sampling_design() |>
    add_stage("Schools") |>
    stratify_by(school_type) |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage("Classes") |>
    stratify_by(track) |>
    cluster_by(class_id) |>
    draw(n = 1) |>
    add_stage("Students") |>
    draw(n = 2)

  # Each school has one class per track, so all are selected at the class
  # stage.
  expect_warning(
    sample <- execute(design, mf_schools(), classes, mf_students(), seed = 7),
    class = "samplyr_warning_census"
  )

  expect_true(all(c("school_type", "track") %in% names(sample)))
  expect_false(any(grepl("\\.[xy]$", names(sample))))
})

test_that("an agreeing copy in the lower frame is kept, not duplicated", {
  classes <- mf_classes()
  classes$school_type <- rep(
    c("Public", "Public", "Private", "Private"),
    each = 2
  )

  sample <- execute(mf_design(), mf_schools(), classes, mf_students(), seed = 7)
  clean <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  expect_identical(sum(names(sample) == "school_type"), 1L)
  expect_false(any(grepl("\\.[xy]$", names(sample))))
  expect_identical(mf_keys(sample), mf_keys(clean))
  expect_identical(sample$school_type, clean$school_type)
})

test_that("a disagreeing copy in the lower frame is an error", {
  classes <- mf_classes()
  # S1 is Public in the school register.
  classes$school_type <- "Private"

  expect_error(
    execute(mf_design(), mf_schools(), classes, mf_students(), seed = 7),
    class = "samplyr_error_frame_parent_conflict"
  )
})

test_that("copying a variable does not reorder the frame of the stage", {
  # Systematic selection depends on frame order, so the join keeps row order.
  design <- sampling_design() |>
    add_stage("Schools") |>
    stratify_by(school_type) |>
    cluster_by(school_id) |>
    draw(n = 2) |>
    add_stage("Students") |>
    draw(n = 3, method = "systematic")

  students <- mf_students()
  # Shuffle deterministically so frame order is not already sorted by parent.
  students <- students[order(students$student_no, students$class_id), ]
  rownames(students) <- NULL

  pre_joined <- dplyr::left_join(
    students,
    mf_schools()[, c("school_id", "school_type")],
    by = "school_id"
  )

  needs_join <- execute(design, mf_schools(), students, seed = 5)
  no_join <- execute(design, mf_schools(), pre_joined, seed = 5)

  expect_identical(mf_keys(needs_join), mf_keys(no_join))
  expect_identical(needs_join$.weight, no_join$.weight)
})

test_that("copying handles non-syntactic strata names", {
  schools <- mf_schools()
  names(schools)[names(schools) == "school_type"] <- "school type"

  design <- sampling_design() |>
    add_stage("Schools") |>
    stratify_by(`school type`) |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage("Classes") |>
    cluster_by(class_id) |>
    draw(n = 1) |>
    add_stage("Students") |>
    draw(n = 2)

  sample <- execute(design, schools, mf_classes(), mf_students(), seed = 7)
  expect_true("school type" %in% names(sample))
})

test_that("an unstratified stage between stratified stages copies both strata", {
  classes <- mf_classes()
  students <- mf_students()
  students$sex <- rep(c("F", "M", "F"), times = 8)

  design <- sampling_design() |>
    add_stage("Schools") |>
    stratify_by(school_type) |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage("Classes") |>
    cluster_by(class_id) |>
    draw(n = 1) |>
    add_stage("Students") |>
    stratify_by(sex) |>
    draw(n = 1)

  sample <- execute(design, mf_schools(), classes, students, seed = 7)
  expect_true(all(c("school_type", "sex") %in% names(sample)))
})

## Parent coverage, ancestry and carried strata

test_that("a realized parent with no rows in the next register is an error", {
  # The gap is visible before sampling and the selection realizes it.
  expect_warning(
    expect_error(
      execute(
        mf_design(),
        mf_schools(),
        mf_classes_without_s4(),
        mf_students(),
        seed = 1
      ),
      class = "samplyr_error_frame_missing_parent"
    ),
    class = "samplyr_warning_frame_incomplete_register"
  )
})

test_that("an unrealized candidate gap warns once and still samples", {
  expect_warning(
    incomplete <- execute(
      mf_design(),
      mf_schools(),
      mf_classes_without_s4(),
      mf_students(),
      seed = 2
    ),
    class = "samplyr_warning_frame_incomplete_register"
  )

  complete <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 2
  )

  # The gap is diagnostic only: it must not change the realization.
  expect_identical(mf_keys(incomplete), mf_keys(complete))
  expect_identical(incomplete$.weight, complete$.weight)
})

test_that("a register missing parent ancestry fails as a samplyr error", {
  classes_no_ancestry <- mf_classes()[, "class_id", drop = FALSE]

  expect_error(
    execute(
      mf_design(),
      mf_schools(),
      classes_no_ancestry,
      mf_students(),
      seed = 7
    ),
    class = "samplyr_error_frame_missing_ancestry"
  )

  # The failure must not arrive as base R subsetting.
  err <- tryCatch(
    execute(
      mf_design(),
      mf_schools(),
      classes_no_ancestry,
      mf_students(),
      seed = 7
    ),
    error = function(e) e
  )
  expect_false(grepl("undefined columns selected", conditionMessage(err)))
})

test_that("a stage-1 stratum stored only in the school register is kept", {
  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  expect_true("school_type" %in% names(sample))
  expect_setequal(
    unique(sample[, c("school_id", "school_type")])$school_type,
    c("Public", "Private")
  )
  expect_false(any(grepl("\\.[xy]$", names(sample))))
})

test_that("normalized registers are exported to survey with the copied strata", {
  skip_if_not_installed("survey")
  # One school per type makes the strata lonely, which is tested elsewhere.
  withr::local_options(survey.lonely.psu = "adjust")

  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7
  )

  expect_no_error(as_svydesign(sample))
})

## Execution paths, metadata and digest

test_that("a copied column is not attributed to the frame it was joined onto", {
  # school_type comes from the school register, never the class register.
  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7,
    frame_digest = "full"
  )
  digest <- get_frame_digest(sample)

  expect_true("school_type" %in% names(sample))
  roles <- lapply(digest$frames, function(f) f$roles$column)
  carried_anywhere <- vapply(
    roles[-1],
    function(cols) "school_type" %in% cols,
    logical(1)
  )
  expect_false(any(carried_anywhere))
})

test_that("separate registers work in every digest mode", {
  for (mode in c("none", "summary", "full")) {
    sample <- execute(
      mf_design(),
      mf_schools(),
      mf_classes(),
      mf_students(),
      seed = 7,
      frame_digest = mode
    )
    expect_identical(nrow(sample), 4L, info = mode)
    if (identical(mode, "none")) {
      expect_null(get_frame_digest(sample), info = mode)
    } else {
      expect_false(is.null(get_frame_digest(sample)), info = mode)
    }
  }
})

test_that("each register is recorded as a separate frame", {
  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7,
    frame_digest = "full"
  )
  # Three distinct registers, three distinct frame records.
  expect_identical(length(get_frame_digest(sample)$frames), 3L)

  shared <- execute(
    mf_design(),
    mf_hierarchy(),
    seed = 7,
    frame_digest = "full"
  )
  # One frame recycled across stages stays one record.
  expect_identical(length(get_frame_digest(shared)$frames), 1L)
})

test_that("replicates check parent coverage independently", {
  # Coverage depends on what each replicate selected.
  expect_s3_class(
    execute(
      mf_design(),
      mf_schools(),
      mf_classes(),
      mf_students(),
      seed = 7,
      reps = 3
    ),
    "tbl_sample"
  )

  expect_error(
    suppressWarnings(
      execute(
        mf_design(),
        mf_schools(),
        mf_classes_without_s4(),
        mf_students(),
        seed = 1,
        reps = 3
      ),
      classes = "samplyr_warning_frame_incomplete_register"
    ),
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("the register warning is not repeated per replicate", {
  seen <- 0L
  withCallingHandlers(
    try(
      execute(
        mf_design(),
        mf_schools(),
        mf_classes_without_s4(),
        mf_students(),
        seed = 2,
        reps = 3
      ),
      silent = TRUE
    ),
    samplyr_warning_frame_incomplete_register = function(w) {
      seen <<- seen + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(seen, 1L)
})

test_that("panels are assigned over separate registers", {
  sample <- execute(
    mf_design(),
    mf_schools(),
    mf_classes(),
    mf_students(),
    seed = 7,
    panels = 2
  )
  expect_true(".panel" %in% names(sample))
  expect_true(all(sample$.panel %in% 1:2))
})

test_that("a continuation keeps the digest of the stages it did not run", {
  s1 <- execute(
    mf_design(),
    mf_schools(),
    stages = 1,
    seed = 7,
    frame_digest = "full"
  )
  s2 <- execute(s1, mf_classes(), stages = 2, seed = 8, frame_digest = "full")

  digest <- get_frame_digest(s2)
  expect_false(is.null(digest))
  expect_identical(length(digest$stages), 2L)
})

## Compound keys, temporary names and pre-RNG guarantees

test_that("compound ancestry keys are matched exactly, not as pasted text", {
  # ("a/b", "c") and ("a", "b/c") collide if flattened to a string.
  schools <- data.frame(
    school_id = c("a/b", "a"),
    school_type = c("P", "Q"),
    stringsAsFactors = FALSE
  )
  classes <- data.frame(
    school_id = c("a/b", "a"),
    class_id = c("c", "b/c"),
    stringsAsFactors = FALSE
  )
  students <- data.frame(
    school_id = rep(c("a/b", "a"), each = 2),
    class_id = rep(c("c", "b/c"), each = 2),
    student_no = rep(1:2, times = 2),
    stringsAsFactors = FALSE
  )
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(school_type) |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage() |>
    cluster_by(class_id) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)

  # Correct values must not be read as a conflict. Each school has one
  # class, so all are selected at the class stage.
  agreeing <- students
  agreeing$school_type <- rep(c("P", "Q"), each = 2)
  expect_warning(
    s <- execute(design, schools, classes, agreeing, seed = 3),
    class = "samplyr_warning_census"
  )
  expect_s3_class(s, "tbl_sample")

  # A real disagreement must not be masked by a colliding key.
  conflicting <- students
  conflicting$school_type <- rep(c("Q", "P"), each = 2)
  expect_error(
    execute(design, schools, classes, conflicting, seed = 3),
    class = "samplyr_error_frame_parent_conflict"
  )
})

test_that("a static frame failure does not consume the RNG stream", {
  # No explicit seed, so nothing restores the stream afterwards.
  design <- mf_design()
  set.seed(4)
  before <- .Random.seed

  no_ancestry <- mf_classes()[, "class_id", drop = FALSE]
  try(execute(design, mf_schools(), no_ancestry, mf_students()), silent = TRUE)
  expect_identical(.Random.seed, before)

  no_cluster <- mf_classes()[, "school_id", drop = FALSE]
  try(execute(design, mf_schools(), no_cluster, mf_students()), silent = TRUE)
  expect_identical(.Random.seed, before)
})

test_that("internal temporary columns do not collide with frame columns", {
  # Both names are legitimate user columns.
  frame <- data.frame(
    psu = rep(1:6, each = 4),
    mos = rep(c(50, 40, 30, 20, 10, 5), each = 4),
    id = seq_len(24),
    .row_id = seq_len(24),
    .prev_weight = seq_len(24)
  )

  wr <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 6)

  expect_s3_class(wr, "tbl_sample")
  expect_true(all(c(".row_id", ".prev_weight") %in% names(wr)))
  # The user's values survive untouched.
  expect_true(all(wr$.row_id %in% frame$.row_id))
  expect_true(all(wr$.prev_weight %in% frame$.prev_weight))
})

test_that("a previous-phase frame is fingerprinted as given", {
  frame <- data.frame(psu = rep(1:8, each = 5), id = seq_len(40), y = 1)
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1)

  phase2 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    execute(phase1, seed = 2, frame_digest = "full")

  # The digest describes what the user passed, not the prepared frame.
  digest <- get_frame_digest(phase2)
  expect_false(is.null(digest))
  expect_identical(
    digest$frames[[1]]$fingerprint_exact,
    samplyr:::frame_content_hash(phase1)
  )
})

test_that("replicated multiphase keeps the whole phase-1 sample", {
  frame <- data.frame(psu = rep(1:10, each = 4), id = seq_len(40), y = 1)
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    execute(frame, seed = 1, reps = 2)

  phase2 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 1) |>
    execute(phase1, seed = 2)

  prev <- attr(phase2, "metadata")$prev_phase
  # Not the final replicate's subset.
  expect_identical(nrow(prev$sample), nrow(phase1))
  expect_true(".replicate" %in% names(prev$sample))
  expect_identical(
    sort(unique(prev$sample$.replicate)),
    sort(unique(phase1$.replicate))
  )
})

test_that("a single frame for a single stage is neither shared nor separate", {
  design <- mf_design()
  schedule <- samplyr:::stage_frame_schedule(
    design,
    list(mf_schools()),
    stages = 1,
    executed = NULL
  )
  expect_identical(schedule$frame_mode, "single_frame")

  shared <- samplyr:::stage_frame_schedule(
    design,
    list(mf_hierarchy()),
    stages = NULL,
    executed = NULL
  )
  expect_identical(shared$frame_mode, "shared_frame")
})

test_that("clustered PRN and control variables must be cluster-constant", {
  # Selection uses one row per cluster, so varying values depend on row order.
  frame <- data.frame(
    cluster = rep(1:6, each = 4),
    mos = rep(c(50, 40, 30, 20, 10, 5), each = 4),
    id = seq_len(24),
    varying = seq_len(24)
  )
  frame$prn <- seq_len(24) / 25

  expect_error(
    sampling_design() |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_pareto", mos = mos, prn = prn) |>
      execute(frame, seed = 1),
    "constant within each cluster",
    class = "samplyr_error_frame_cluster_invariant"
  )

  expect_error(
    sampling_design() |>
      cluster_by(cluster) |>
      draw(n = 3, method = "systematic", control = varying) |>
      execute(frame, seed = 1),
    "constant within each cluster",
    class = "samplyr_error_frame_cluster_invariant"
  )

  # One value per cluster is accepted.
  frame$prn <- rep(seq_len(6) / 7, each = 4)
  frame$varying <- rep(seq_len(6), each = 4)
  expect_s3_class(
    sampling_design() |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_pareto", mos = mos, prn = prn) |>
      execute(frame, seed = 1),
    "tbl_sample"
  )
})

## Phase linkage and two-phase export

test_that("phase-1 identifiers are kept with a normalized later register", {
  # The element register has hh but not psu.
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = as.numeric(seq_len(200))
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 1)

  elements <- frame[, c("hh", "id", "y")]
  phase2 <- execute(design2, phase1, elements, seed = 2)

  expect_true("psu" %in% names(phase2))
  expect_true(all(phase2$psu %in% phase1$psu))
})

test_that("a phase-2 unit spanning phase-1 PSUs is rejected before any stage is drawn", {
  # Stage 1 reads the phase-1 sample, where a household now spans two PSUs.
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)
  # Every household now spans two PSUs, whichever the stage selects.
  odd <- seq_len(nrow(phase1)) %% 2 == 1
  phase1$psu[odd] <- 999L

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 1)

  expect_error(
    suppressWarnings(
      execute(design2, phase1, frame[, c("hh", "id", "y")], seed = 2),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
})

test_that("phase weights compound exactly once through a multistage phase 2", {
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)
  expect_equal(unique(phase1$.weight), 2)

  phase2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 1) |>
    execute(phase1, seed = 2)

  # Phase 1 (2) x 4 of its 50 households (12.5) x 1 of 2 persons (2).
  expect_equal(unique(phase2$.weight_1), 12.5)
  expect_equal(unique(phase2$.weight_2), 2)
  expect_equal(unique(phase2$.weight), 2 * 12.5 * 2)
  expect_equal(unique(phase2$.weight), 50)

  # The internal carrier must not reach the result.
  expect_false("._prev_phase_weight" %in% names(phase2))
})

test_that("continuing a phase keeps its link and does not reapply its weight", {
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 1)

  partial <- execute(design2, phase1, stages = 1, seed = 2)
  continued <- execute(partial, frame, stages = 2, seed = 3)

  expect_false(is.null(attr(partial, "metadata")$prev_phase))
  expect_false(is.null(attr(continued, "metadata")$prev_phase))
  expect_equal(unique(continued$.weight), 50)
  expect_false("._prev_phase_weight" %in% names(continued))
})

test_that("phase-2 rows drawn from phase 1 link by position, with any keys", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = as.numeric(seq_len(200))
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)

  # (psu, hh) matches two phase-1 element rows, and no identifier is
  # declared at all. Both link by the phase-1 row position.
  ambiguous <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 1) |>
    execute(phase1, seed = 2)
  unbridged <- sampling_design() |>
    draw(n = 20) |>
    execute(phase1, seed = 2)
  for (phase2 in list(ambiguous, unbridged)) {
    expect_identical(phase1$id[phase2$.phase1_row], phase2$id)
    expect_s3_class(
      suppressWarnings(
        as_svydesign(phase2, method = "approx"),
        classes = c(
          "samplyr_warning_twophase_across_units",
          "samplyr_warning_twophase_approximation"
        )
      ),
      "twophase"
    )
  }
})

test_that("each phase numbers the rows of the phase it was drawn from", {
  frame <- data.frame(id = 1:60, x = 1)
  phase1 <- execute(sampling_design() |> draw(n = 30), frame, seed = 1)
  phase2 <- execute(sampling_design() |> draw(n = 12), phase1, seed = 2)
  phase3 <- execute(sampling_design() |> draw(n = 5), phase2, seed = 3)
  expect_identical(phase1$id[phase2$.phase1_row], phase2$id)
  # The third phase replaces the second's key with its own.
  expect_false(".phase1_row" %in% names(phase3))
  expect_identical(phase2$id[phase3$.phase2_row], phase3$id)
  # A frame may not bring the name in itself.
  frame$.phase1_row <- frame$id
  expect_error(
    execute(sampling_design() |> draw(n = 3), frame, seed = 1),
    class = "samplyr_error_frame_reserved_names"
  )
})

test_that("register rows link by declared keys, and an ambiguous key is rejected", {
  skip_if_not_installed("survey")
  households <- data.frame(village = rep(1:10, each = 5), hh = 1:50, x = 1)
  persons <- data.frame(
    village = rep(1:10, each = 10),
    person = 1:100,
    y = 1:100
  )
  # Phase 1 keeps households but declares only villages.
  phase1 <- sampling_design() |>
    cluster_by(village) |>
    draw(n = 4) |>
    execute(households, seed = 2)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(village) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3)
  expect_warning(
    validate_frame(design, list(phase1, persons)),
    class = "samplyr_warning_phase_linkage"
  )
  phase2 <- execute(design, list(phase1, persons), seed = 1)
  # Persons come from their own register, so they have no phase-1 row.
  expect_false(".phase1_row" %in% names(phase2))
  expect_match(
    variance_estimators(phase2)$sample_risk[1],
    "samplyr_error_twophase_bridge",
    fixed = TRUE
  )
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_bridge")
})

test_that("a mistyped or missing bridge key is reported as a bridge failure", {
  df1 <- data.frame(psu = 1:4, hh = 1:4, .weight = 2)
  df2 <- data.frame(psu = as.character(1:4), hh = 1:4)
  expect_error(
    samplyr:::resolve_phase_bridge("psu", "hh", df1, df2),
    class = "samplyr_error_twophase_bridge"
  )

  df2_na <- data.frame(psu = c(1L, NA, 3L, 4L), hh = 1:4)
  expect_error(
    samplyr:::resolve_phase_bridge("psu", "hh", df1, df2_na),
    class = "samplyr_error_twophase_bridge"
  )

  # A phase-2 key with no phase-1 row is an orphan that a left join drops.
  df2_orphan <- data.frame(psu = c(1L, 2L, 99L), hh = c(1L, 2L, 3L))
  expect_error(
    samplyr:::resolve_phase_bridge("psu", "hh", df1, df2_orphan),
    class = "samplyr_error_twophase_bridge"
  )

  # Repeated phase-2 keys are expected: one phase-1 unit, many descendants.
  df2_many <- data.frame(psu = c(1L, 1L, 2L), hh = c(1L, 1L, 2L))
  expect_identical(
    samplyr:::resolve_phase_bridge("psu", "hh", df1, df2_many),
    c("psu", "hh")
  )

  # Integer and double keys are compatible.
  df2_double <- data.frame(psu = c(1, 2), hh = c(1, 2))
  expect_identical(
    samplyr:::resolve_phase_bridge("psu", "hh", df1, df2_double),
    c("psu", "hh")
  )

  # The keys match as combinations: (1, 2) is absent although 1 and 2 occur,
  # and only the combinations of phase 2 must match one phase-1 row.
  p1 <- data.frame(psu = c(1L, 2L, 2L), hh = c(1L, 2L, 2L))
  cnd <- expect_error(
    samplyr:::resolve_phase_bridge(
      "psu",
      "hh",
      p1,
      data.frame(psu = 1, hh = 2)
    ),
    class = "samplyr_error_twophase_bridge"
  )
  expect_match(conditionMessage(cnd), "Each combination of values")
  expect_identical(
    samplyr:::resolve_phase_bridge(
      "psu",
      "hh",
      p1,
      data.frame(psu = 1, hh = 1)
    ),
    c("psu", "hh")
  )
  cnd <- expect_error(
    samplyr:::resolve_phase_bridge(
      "psu",
      "hh",
      p1,
      data.frame(psu = 2, hh = 2)
    ),
    class = "samplyr_error_twophase_bridge"
  )
  expect_match(conditionMessage(cnd), "must match exactly one phase-1 row")
})

test_that("two-phase export agrees with a hand-built survey reference", {
  skip_if_not_installed("survey")
  # Enough units per stage that survey has no lonely PSU.
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:50, each = 4),
    id = seq_len(200),
    y = as.numeric(seq_len(200))
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)

  # Phase 2 declares its own units, so the bridge is (psu, hh, id).
  phase2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 2) |>
    execute(phase1, seed = 2)

  # Phase 2 subsamples inside the PSUs, so survey's simple variance
  # overstates, and the export reports it while matching survey.
  expect_warning(
    exported <- quiet_across(as_svydesign(phase2, method = "simple")),
    class = "samplyr_warning_twophase_approximation"
  )
  expect_s3_class(exported, "twophase")
  # The default method must also survive a multistage phase 2.
  exported_full <- quiet_across(as_svydesign(phase2))
  expect_s3_class(exported_full, "twophase2")

  # The same design, built directly with survey.
  df1 <- as.data.frame(phase1)
  df2 <- as.data.frame(phase2)
  key <- function(d) paste(d$psu, d$hh, d$id)
  df1$.in2 <- key(df1) %in% key(df2)
  # FPCs: 10 PSUs, 3 of the 25 phase-1 households, 2 of 4 elements each.
  df1$fpc_psu <- 10
  df1$fpc_hh <- 25
  df1$fpc_id <- 4
  reference <- survey::twophase(
    id = list(~psu, ~ hh + id),
    data = df1,
    subset = ~.in2,
    fpc = list(~fpc_psu, ~ fpc_hh + fpc_id),
    method = "simple"
  )

  reference_full <- survey::twophase(
    id = list(~psu, ~ hh + id),
    data = df1,
    subset = ~.in2,
    fpc = list(~fpc_psu, ~ fpc_hh + fpc_id)
  )

  for (pair in list(
    list(got = exported, want = reference, label = "simple"),
    list(got = exported_full, want = reference_full, label = "full")
  )) {
    got <- survey::svymean(~y, pair$got)
    want <- survey::svymean(~y, pair$want)
    expect_equal(
      as.numeric(coef(got)),
      as.numeric(coef(want)),
      tolerance = 1e-8,
      info = pair$label
    )
    expect_equal(
      as.numeric(survey::SE(got)),
      as.numeric(survey::SE(want)),
      tolerance = 1e-8,
      info = pair$label
    )
    expect_true(is.finite(as.numeric(survey::SE(got))), info = pair$label)
  }
})

test_that("a legacy element sample in the middle of a design is rejected at export", {
  skip_if_not_installed("survey")
  # This shape cannot be executed, so it is fabricated as a saved object.
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = as.numeric(seq_len(200))
  )
  design <- sampling_design() |>
    add_stage() |>
    draw(n = 100) |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4)

  data <- frame[seq_len(40), ]
  data$.weight <- 5
  data$.weight_1 <- 2
  data$.weight_2 <- 2.5
  data$.fpc_1 <- 200
  data$.fpc_2 <- 10
  data$.sample_id <- seq_len(40)
  data$.stage <- 2L

  legacy <- samplyr:::new_tbl_sample(
    data = data,
    design = design,
    stages_executed = 1:2,
    seed = 5,
    metadata = list(n_selected = 40L)
  )

  expect_error(
    as_svydesign(legacy),
    class = "samplyr_error_survey_midstage_element"
  )
  skip_if_not_installed("svrep")
  expect_error(
    as_svrepdesign(legacy, type = "rwyb"),
    class = "samplyr_error_survey_midstage_element"
  )
})

test_that("replicated multiphase records no digest, as documented", {
  # Each replicate has its own population, so no merged manifest exists.
  frame <- data.frame(psu = rep(1:10, each = 4), id = seq_len(40), y = 1)
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)

  for (mode in c("summary", "full")) {
    phase2 <- sampling_design() |>
      cluster_by(psu) |>
      draw(n = 2) |>
      execute(phase1, seed = 2, frame_digest = mode)
    expect_null(get_frame_digest(phase2), info = mode)
  }
})

test_that("every stage variable family is preflighted before any draw", {
  # No seed, so nothing restores the stream and an advance is observable.
  frame <- data.frame(
    psu = rep(1:8, each = 5),
    id = seq_len(40),
    x = as.numeric(seq_len(40)),
    lon = 1,
    lat = 2,
    grp = rep(c("a", "b"), 20),
    y = 1
  )

  designs <- list(
    aux = sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 2, method = "cube", aux = absent_aux),
    bounds = sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 2, method = "cube", aux = c(x, bound(absent_b))),
    spread = sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 2, method = "lpm2", spread = c(lon, absent_s)),
    control = sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 2, method = "systematic", control = absent_c)
  )

  for (family in names(designs)) {
    set.seed(11)
    before <- .Random.seed
    expect_error(
      execute(designs[[family]], frame),
      class = "samplyr_error_frame_missing_vars",
      info = family
    )
    expect_identical(.Random.seed, before, info = family)
  }
})

test_that("a previous-phase frame is preflighted on its stripped schema", {
  # The checked schema is what is left once generated columns are removed.
  frame <- data.frame(
    psu = rep(1:8, each = 5),
    id = seq_len(40),
    x = as.numeric(seq_len(40))
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1)

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2, method = "cube", aux = absent_aux)

  set.seed(12)
  before <- .Random.seed
  expect_error(
    execute(design2, phase1),
    class = "samplyr_error_frame_missing_vars"
  )
  expect_identical(.Random.seed, before)
})

test_that("a phase key absent from the previous phase is rejected", {
  frame <- data.frame(
    psu = rep(1:8, each = 5),
    hh = rep(1:20, each = 2),
    id = seq_len(40),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1)
  phase1$psu <- NULL

  design2 <- sampling_design() |>
    cluster_by(hh) |>
    draw(n = 3)

  set.seed(13)
  before <- .Random.seed
  expect_error(
    suppressWarnings(
      execute(design2, phase1),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_phase_link_missing"
  )
  expect_identical(.Random.seed, before)
})

test_that("an ambiguous replicate is caught before any replicate is drawn", {
  # Households nest inside PSUs, so only the edit below breaks replicate 2.
  frame <- data.frame(
    psu = rep(1:8, each = 6),
    hh = rep(1:24, each = 2),
    id = seq_len(48),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1, reps = 2)

  # Break the hierarchy in the second replicate only.
  rep2 <- phase1$.replicate == 2
  phase1$psu[rep2] <- ifelse(
    seq_len(sum(rep2)) %% 2 == 1,
    999L,
    phase1$psu[rep2]
  )

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 1)

  set.seed(14)
  before <- .Random.seed
  expect_error(
    suppressWarnings(
      execute(design2, phase1),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
  expect_identical(.Random.seed, before)
})

## Downstream frame consumers

test_that("validate_frame accepts an ordered list of stage registers", {
  design <- mf_design()
  expect_true(
    validate_frame(design, list(mf_schools(), mf_classes(), mf_students()))
  )

  # Names are diagnostics, and position maps a register to a stage.
  expect_true(validate_frame(
    design,
    list(
      schools = mf_schools(),
      classes = mf_classes(),
      students = mf_students()
    )
  ))

  expect_error(
    validate_frame(design, list(mf_schools(), mf_classes())),
    class = "samplyr_error_frame_count"
  )
})

test_that("a finer-grained register with repeated cluster keys validates", {
  # class_id is local, so C1 exists under every school.
  design <- mf_design()
  expect_true(
    validate_frame(design, list(mf_schools(), mf_students(), mf_students()))
  )
})

test_that("validate_frame rejects cluster-level variables that vary", {
  classes <- mf_classes()
  classes <- rbind(classes, classes)
  classes$size <- c(seq_len(8), rev(seq_len(8)))

  design <- sampling_design() |>
    add_stage("Schools") |>
    cluster_by(school_id) |>
    draw(n = 2, method = "pps_brewer", mos = enrollment) |>
    add_stage("Classes") |>
    cluster_by(class_id) |>
    draw(n = 1, method = "pps_brewer", mos = size)

  expect_error(
    validate_frame(design, list(mf_schools(), classes)),
    class = "samplyr_error_frame_cluster_invariant"
  )

  # One value per (school, class) is accepted.
  classes$size <- rep(seq_len(8), times = 2)
  expect_true(validate_frame(design, list(mf_schools(), classes)))
})

test_that("validate_frame rejects ancestry it could not join on", {
  classes <- mf_classes()
  classes$school_id <- seq_len(nrow(classes))
  expect_error(
    validate_frame(mf_design(), list(mf_schools(), classes, mf_students())),
    class = "samplyr_error_frame_key_type"
  )
})

test_that("validate_frame rejects ancestry that names no parent", {
  classes <- mf_classes()
  classes$school_id[1] <- NA
  expect_error(
    validate_frame(mf_design(), list(mf_schools(), classes, mf_students())),
    class = "samplyr_error_frame_ancestry_na"
  )
})

test_that("an uncovered candidate parent is an error, not a warning", {
  # Seed 2 never selects S4, so execute() only warns.
  design <- mf_design()
  registers <- list(mf_schools(), mf_classes_without_s4(), mf_students())

  expect_error(
    validate_frame(design, registers),
    class = "samplyr_error_frame_incomplete_register"
  )
  expect_warning(
    execute(
      design,
      mf_schools(),
      mf_classes_without_s4(),
      mf_students(),
      seed = 2
    ),
    class = "samplyr_warning_frame_incomplete_register"
  )

  # The realized-parent failure keeps its own class.
  expect_error(
    suppressWarnings(
      execute(
        design,
        mf_schools(),
        mf_classes_without_s4(),
        mf_students(),
        seed = 1
      ),
      classes = "samplyr_warning_frame_incomplete_register"
    ),
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("a partial sample preflights the register that would continue it", {
  design <- mf_design()
  stage1 <- execute(design, mf_schools(), stages = 1, seed = 2)

  expect_true(validate_frame(stage1, mf_classes(), stages = 2))

  # With two stages left, one frame may be a stage 2 register or a hierarchy.
  expect_error(
    validate_frame(stage1, mf_classes()),
    class = "samplyr_error_ambiguous_continuation"
  )
  expect_error(
    execute(stage1, mf_classes(), seed = 3),
    class = "samplyr_error_ambiguous_continuation"
  )

  # Stage 1's strata are not required of a stage 2 register.
  expect_false("school_type" %in% names(mf_classes()))

  no_ancestry <- mf_classes()
  no_ancestry$school_id <- NULL
  expect_error(
    validate_frame(stage1, no_ancestry, stages = 2),
    class = "samplyr_error_frame_missing_ancestry"
  )

  mistyped <- mf_classes()
  mistyped$school_id <- seq_len(nrow(mistyped))
  expect_error(
    validate_frame(stage1, mistyped, stages = 2),
    class = "samplyr_error_frame_key_type"
  )

  na_parent <- mf_classes()
  na_parent$school_id[1] <- NA
  expect_error(
    validate_frame(stage1, na_parent, stages = 2),
    class = "samplyr_error_frame_ancestry_na"
  )

  selected <- unique(stage1$school_id)
  orphaned <- mf_classes()
  orphaned <- orphaned[orphaned$school_id != selected[1], , drop = FALSE]
  expect_error(
    validate_frame(stage1, orphaned, stages = 2),
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("a partial sample is not compared against the recorded frame", {
  # The digest describes the school register, not the class register.
  stage1 <- execute(mf_design(), mf_schools(), stages = 1, seed = 2)
  classes <- character()
  withCallingHandlers(
    validate_frame(stage1, mf_classes(), stages = 2),
    message = function(m) {
      classes <<- c(classes, class(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_false("samplyr_message_digest_drift" %in% classes)
  # Validation reports the unselected rows that execution sets aside.
  expect_true("samplyr_message_frame_unselected_rows" %in% classes)

  # A completed sample still reports drift.
  full <- execute(mf_design(), mf_hierarchy(), seed = 2)
  expect_message(
    validate_frame(full, mf_hierarchy()[-1, , drop = FALSE]),
    class = "samplyr_message_digest_drift"
  )
})

test_that("a continuation preflights one register per remaining stage", {
  # A continuation may run any contiguous batch of the remaining stages.
  stage1 <- execute(mf_design(), mf_schools(), stages = 1, seed = 2)
  expect_true(validate_frame(stage1, list(mf_classes(), mf_students())))
  expect_s3_class(
    execute(stage1, mf_classes(), mf_students(), stages = 2:3, seed = 3),
    "tbl_sample"
  )

  # Each register is judged against the stage it belongs to.
  broken <- mf_students()
  broken$class_id <- NULL
  expect_error(
    validate_frame(stage1, list(mf_classes(), broken)),
    class = "samplyr_error_frame_missing_ancestry"
  )

  # One frame with two stages left cannot identify the stage, in either verb.
  expect_error(
    validate_frame(stage1, list(mf_classes())),
    class = "samplyr_error_ambiguous_continuation"
  )
})

test_that("frame-backed and digest-backed joint matrices agree", {
  schools <- mf_schools()
  classes <- mf_classes()
  classes$size <- c(10, 20, 30, 40, 50, 60, 70, 80)
  students <- mf_students()

  design <- sampling_design() |>
    add_stage("Schools") |>
    cluster_by(school_id) |>
    draw(n = 2, method = "pps_brewer", mos = enrollment) |>
    add_stage("Classes") |>
    cluster_by(class_id) |>
    draw(n = 1, method = "pps_brewer", mos = size) |>
    add_stage("Students") |>
    draw(n = 2)

  sample <- execute(
    design,
    schools,
    classes,
    students,
    seed = 7,
    frame_digest = "full"
  )

  from_digest <- joint_expectation(sample)
  from_registers <- joint_expectation(sample, list(schools, classes, students))

  # PPS at an upper and a lower stage, both reconstructed from the registers.
  expect_equal(from_registers[[1]], from_digest[[1]])
  expect_equal(from_registers[[2]], from_digest[[2]])
  expect_identical(dim(from_registers[[1]]), c(2L, 2L))
})

test_that("one register cannot stand in for several", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  expect_error(
    joint_expectation(sample, classes),
    class = "samplyr_error_frame_count"
  )
  expect_error(
    joint_expectation(sample, list(schools, classes)),
    class = "samplyr_error_frame_count"
  )
})

test_that("the receipt records the frame mode and the stage mapping", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()

  separate <- execute(mf_design(), schools, classes, students, seed = 7)
  record <- attr(separate, "metadata")$frame_schedule
  expect_identical(record$mode, "separate_frames")
  expect_identical(record$n_supplied, 3L)
  expect_identical(record$stage_frame_index, 1:3)

  shared <- execute(mf_design(), mf_hierarchy(), seed = 7)
  shared_record <- attr(shared, "metadata")$frame_schedule
  expect_identical(shared_record$mode, "shared_frame")
  expect_identical(shared_record$n_supplied, 1L)
  expect_identical(shared_record$stage_frame_index, rep(1L, 3))
})

test_that("a chained receipt records the registers of every call, in call order", {
  skip_if_slow()
  schools <- mf_schools()
  stage1 <- execute(mf_design(), schools, stages = 1, seed = 2)
  continued <- execute(
    stage1,
    mf_classes(),
    mf_students(),
    stages = 2:3,
    seed = 3
  )

  record <- attr(continued, "metadata")$frame_schedule
  expect_identical(record$mode, "separate_frames")
  expect_identical(record$stages, 2:3)

  # The final call's registers alone describe only one of the two calls.
  path <- withr::local_tempfile(fileext = ".json")
  expect_error(
    write_design(continued, path, frame = list(mf_classes(), mf_students())),
    class = "samplyr_error_serialize_frame_count"
  )
  frames <- list(schools, list(mf_classes(), mf_students()))
  write_design(continued, path, frame = frames)
  expect_length(
    attr(read_design(path), "portable_frame_info")[["fingerprints"]],
    3L
  )
  expect_error(
    replay_design(read_design(path), list(mf_classes(), mf_students())),
    class = "samplyr_error_replay_frame_count"
  )
  expect_error(
    replay_design(
      read_design(path),
      list(mf_classes(), schools, mf_students())
    ),
    class = "samplyr_error_replay_frame_count"
  )
  # Registers in the wrong call are caught by their fingerprints.
  expect_error(
    replay_design(
      read_design(path),
      list(mf_classes(), list(schools, mf_students()))
    ),
    class = "samplyr_error_replay_frame_mismatch"
  )
  replayed <- replay_design(read_design(path), frames)
  expect_identical(
    lapply(as.data.frame(replayed), identity),
    lapply(as.data.frame(continued), identity)
  )
})

# A later phase given a register with the earlier sample was counted as
# reading no frame from the caller, so the writer and the replay refused the
# frames of every call, and the replay drew the phase from the earlier
# sample alone.
test_that("a later phase with a register is written and replayed with it", {
  ea_frame <- data.frame(ea = 1:10, mos = c(3, 5, 2, 8, 4, 6, 7, 3, 9, 5))
  hh_frame <- data.frame(ea = rep(1:10, each = 6), hh = 1:60)
  phase1 <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 6, method = "pps_brewer", mos = mos)
  # fmt: skip
  phase2 <- sampling_design() |>
    add_stage() |>
      cluster_by(ea) |>
      draw(n = 4) |>
    add_stage() |>
      draw(n = 2)
  p1 <- suppressMessages(execute(phase1, ea_frame, seed = 1))
  p2 <- execute(phase2, list(p1, hh_frame), seed = 2)
  same <- function(x) {
    expect_identical(
      lapply(as.data.frame(x), identity),
      lapply(as.data.frame(p2), identity)
    )
  }
  frames <- list(ea_frame, hh_frame)
  same(suppressMessages(replay_design(p2, frames)))
  same(suppressMessages(replay_design(p2, list(ea_frame, list(hh_frame)))))
  path <- withr::local_tempfile(fileext = ".json")
  write_design(p2, path, frame = frames)
  expect_length(
    attr(read_design(path), "portable_frame_info")[["fingerprints"]],
    2L
  )
  same(suppressMessages(replay_design(read_design(path), frames)))
  expect_error(
    replay_design(read_design(path), list(ea_frame, p1, hh_frame)),
    class = "samplyr_error_replay_frame_count"
  )
  # The frame of the first call does not stand for the register.
  expect_error(
    replay_design(read_design(path), ea_frame),
    class = "samplyr_error_replay_frame_mismatch"
  )
})

test_that("registers round trip through a design file and replay", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = list(schools, classes, students))

  payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  # A reader that does not know these fields would replay against one frame.
  expect_identical(payload$format_version, 6L)
  expect_identical(payload$execution$frames$mode, "separate_frames")
  expect_identical(payload$execution$frames$count, 3L)
  expect_length(payload$frame$fingerprints, 3L)

  restored <- read_design(path)
  expect_identical(attr(restored, "execution")$frames$n_supplied, 3L)
  expect_identical(
    attr(restored, "execution")$frames$stage_frame_index,
    1:3
  )

  # A file written without fingerprints declares the current version too.
  bare <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(sample, bare),
    "without a frame fingerprint",
    class = "samplyr_warning_no_fingerprint"
  )
  expect_identical(
    jsonlite::fromJSON(bare, simplifyVector = FALSE)$format_version,
    6L
  )

  replayed <- replay_design(restored, list(schools, classes, students))
  expect_identical(mf_keys(replayed), mf_keys(sample))
  expect_identical(replayed$.weight, sample$.weight)
})

test_that("frame labels are kept for diagnostics only", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = list(schools, classes, students))
  restored <- read_design(path)

  recorded <- vapply(
    attr(restored, "frame_info")$fingerprints,
    function(f) f$name,
    character(1)
  )
  expect_identical(recorded, c("schools", "classes", "students"))

  # The same frames under different names replay identically.
  path2 <- withr::local_tempfile(fileext = ".json")
  write_design(
    sample,
    path2,
    frame = list(a = schools, b = classes, c = students)
  )
  expect_identical(
    mf_keys(replay_design(
      read_design(path2),
      list(schools, classes, students)
    )),
    mf_keys(sample)
  )
})

test_that("a per-frame mismatch names the frame that differs", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = list(schools, classes, students))
  restored <- read_design(path)

  moved <- classes
  moved$class_id[1] <- "CX"
  err <- expect_error(
    replay_design(restored, list(schools, moved, students)),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), 'frame 2 "classes"')

  expect_error(
    replay_design(restored, schools),
    class = "samplyr_error_replay_frame_count"
  )
})

test_that("a receipt without frame-mode fields is read as one frame", {
  # A file with the frame mapping stripped out.
  design <- sampling_design() |> stratify_by(school_type) |> draw(n = 2)
  sample <- execute(design, mf_schools(), seed = 3)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = mf_schools())

  payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_identical(payload$format_version, 6L)
  payload$execution$frames <- NULL
  writeLines(
    jsonlite::toJSON(payload, auto_unbox = TRUE, digits = NA, null = "null"),
    path
  )

  restored <- read_design(path)
  expect_null(attr(restored, "execution")$frames)
  expect_identical(
    replay_design(restored, mf_schools())$school_id,
    sample$school_id
  )
})

test_that("a sample without a frame record is read as one frame", {
  sample <- execute(mf_design(), mf_hierarchy(), seed = 7)
  metadata <- attr(sample, "metadata")
  metadata$frame_schedule <- NULL
  attr(sample, "metadata") <- metadata

  record <- get_frame_schedule(sample)
  expect_identical(record$mode, "shared_frame")
  expect_identical(record$n_supplied, 1L)
  expect_identical(record$stage_frame_index, rep(1L, 3))
  expect_identical(
    mf_keys(replay_design(sample, mf_hierarchy())),
    mf_keys(sample)
  )
})

## Validation models the transitions execution performs

test_that("a copied stratum absent from a lower register is not a defect", {
  # Stage 2 is checked against its frame, which has the stratum.
  design <- sampling_design() |>
    add_stage("Schools") |>
    stratify_by(school_type) |>
    cluster_by(school_id) |>
    draw(n = 1) |>
    add_stage("Classes") |>
    stratify_by(school_type) |>
    cluster_by(class_id) |>
    draw(n = 1) |>
    add_stage("Students") |>
    draw(n = 2)

  expect_false("school_type" %in% names(mf_classes()))
  expect_s3_class(
    execute(design, mf_schools(), mf_classes(), mf_students(), seed = 7),
    "tbl_sample"
  )
  expect_true(
    validate_frame(design, list(mf_schools(), mf_classes(), mf_students()))
  )

  # The same applies to a continuation, whose next stage uses its register.
  stage1 <- execute(design, mf_schools(), stages = 1, seed = 7)
  expect_true(validate_frame(stage1, mf_classes(), stages = 2))
})

test_that("a lower register that contradicts a copied variable is rejected", {
  classes <- mf_classes()
  classes$school_type <- "Wrong"

  expect_error(
    validate_frame(mf_design(), list(mf_schools(), classes, mf_students())),
    class = "samplyr_error_frame_parent_conflict"
  )
  expect_error(
    execute(mf_design(), mf_schools(), classes, mf_students(), seed = 7),
    class = "samplyr_error_frame_parent_conflict"
  )
})

test_that("a phase-2 unit spanning phase-1 PSUs is also rejected by validation", {
  frame <- data.frame(
    psu = rep(1:10, each = 20),
    hh = rep(1:100, each = 2),
    id = seq_len(200),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    execute(frame, seed = 1)
  phase1$psu[seq_len(nrow(phase1)) %% 2 == 1] <- 999L

  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 1)
  lower <- frame[, c("hh", "id", "y")]

  expect_error(
    validate_frame(design2, list(phase1, lower)),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
  # And through the single-frame spelling, where the phase is the frame.
  expect_error(
    validate_frame(design2, phase1),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
  expect_error(
    suppressWarnings(
      execute(design2, phase1, lower, seed = 2),
      classes = "samplyr_warning_modified_sample"
    ),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
})

## A phase 2 clustered above the units phase 1 declared

follow_up_frame <- function() {
  data.frame(
    district = rep(1:5, each = 40),
    village = rep(sprintf("v%02d", 1:20), each = 10),
    hh = rep(1:10, 20),
    y = (1:200) %% 7
  )
}

# Phase 1 declares villages and households.
follow_up_phase1 <- function(seed = 1, ...) {
  sampling_design() |>
    add_stage() |>
    cluster_by(village) |>
    draw(n = 8) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    execute(follow_up_frame(), seed = seed, ...)
}

test_that("a phase 2 of whole phase-1 villages, or villages then households, links by row", {
  skip_if_not_installed("survey")
  phase1 <- follow_up_phase1()
  designs <- list(
    whole = sampling_design() |> cluster_by(village) |> draw(n = 4),
    nested = sampling_design() |>
      add_stage() |>
      cluster_by(village) |>
      draw(n = 4) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 2)
  )
  checked <- character(0)
  for (label in names(designs)) {
    expect_true(validate_frame(designs[[label]], phase1))
    phase2 <- execute(designs[[label]], phase1, seed = 2)
    expect_identical(phase1$village[phase2$.phase1_row], phase2$village)
    expect_identical(phase1$hh[phase2$.phase1_row], phase2$hh)
    expect_s3_class(as_svydesign(phase2), "twophase2")
    checked <- c(checked, label)
  }
  # A continuation reads the phase-1 sample again and keeps the positions.
  part <- execute(designs$nested, phase1, seed = 2, stages = 1)
  rest <- execute(part, phase1, seed = 3)
  expect_identical(phase1$hh[rest$.phase1_row], rest$hh)
  expect_identical(phase1$village[rest$.phase1_row], rest$village)
  # Replicated phase 1, each replicate its own phase-1 sample.
  replicated <- follow_up_phase1(reps = 2)
  phase2 <- execute(designs$whole, replicated, seed = 2)
  expect_setequal(unique(phase2$.replicate), 1:2)
  expect_setequal(checked, c("whole", "nested"))
})

test_that("a phase-2 unit spanning phase-1 villages is rejected, and the error names them", {
  phase1 <- follow_up_phase1()
  districts <- sampling_design() |> cluster_by(district) |> draw(n = 2)
  expect_error(
    validate_frame(districts, phase1),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
  expect_error(
    execute(districts, phase1, seed = 2),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
})

test_that("each hit of a phase 1 with repeated selections is a separate primary unit", {
  frame <- follow_up_frame()
  frame$mos <- rep(c(30, rep(1, 19)), each = 10)
  design1 <- sampling_design() |>
    add_stage() |>
    cluster_by(village) |>
    draw(n = 6, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 3)
  phase1 <- execute(design1, frame, seed = 1)
  hits <- unique(phase1[c("village", ".draw_1")])
  expect_true(anyDuplicated(hits$village) > 0)
  # A village hit twice spans two primary units.
  whole <- sampling_design() |> cluster_by(village) |> draw(n = 2)
  err <- expect_error(
    execute(whole, phase1, seed = 2),
    class = "samplyr_error_phase_cluster_spans_psu"
  )
  expect_match(conditionMessage(err), ".phase1_draw_1", fixed = TRUE)
  # Households drawn within each hit are nested in it.
  within <- sampling_design() |>
    stratify_by(village, .phase1_draw_1) |>
    cluster_by(hh) |>
    draw(n = 2)
  phase2 <- execute(within, phase1, seed = 2)
  expect_identical(phase1$.draw_1[phase2$.phase1_row], phase2$.phase1_draw_1)
})

test_that("a register stage requires the phase keys to be constant within its units", {
  phase1 <- follow_up_phase1()
  # A dwelling of the register contains two households of phase 1.
  register <- data.frame(
    village = rep(sprintf("v%02d", 1:20), each = 10),
    hh = rep(1:10, 20),
    dwelling = rep(1:5, each = 2, times = 20),
    person = seq_len(200)
  )
  design2 <- sampling_design() |>
    add_stage() |>
    cluster_by(village) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(dwelling) |>
    draw(n = 1)
  expect_error(
    execute(design2, phase1, register, seed = 2),
    class = "samplyr_error_phase_key_ambiguous"
  )
})

test_that("a continuation reports gaps only among units it can reach", {
  # Candidacy for a continuation is bounded by what the earlier call selected.
  stage1 <- execute(mf_design(), mf_schools(), stages = 1, seed = 2)
  selected <- unique(stage1$school_id)
  students <- mf_students()
  reachable <- students[students$school_id %in% selected, , drop = FALSE]

  expect_lt(nrow(reachable), nrow(students))
  expect_no_warning(
    execute(stage1, mf_classes(), reachable, stages = 2:3, seed = 3)
  )
  expect_true(validate_frame(stage1, list(mf_classes(), reachable)))

  # Seed 3 takes S1/C1 and S3/C2, so dropping S1/C2 is a gap it never needs.
  short <- reachable[
    !(reachable$school_id == "S1" & reachable$class_id == "C2"),
    ,
    drop = FALSE
  ]
  expect_warning(
    execute(stage1, mf_classes(), short, stages = 2:3, seed = 3),
    class = "samplyr_warning_frame_incomplete_register"
  )
  expect_error(
    validate_frame(stage1, list(mf_classes(), short)),
    class = "samplyr_error_frame_incomplete_register"
  )
})

test_that("a separate listing is rejected when the rows of a phase-1 parent have unequal weights", {
  frame <- expand.grid(ea = 1:10, hh = 1:10)
  frame$grp <- ifelse(frame$hh <= 5, "A", "B")
  phase1 <- sampling_design() |>
    stratify_by(grp) |>
    draw(n = c(A = 50, B = 20)) |>
    execute(frame, seed = 1)
  design <- sampling_design() |>
    add_stage("ea") |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage("hh") |>
    draw(n = 3)
  # The listing contains households not drawn in phase 1, and an EA's drawn
  # households weigh 1 or 2.5, so a listed household has no phase weight.
  expect_error(
    execute(design, phase1, frame, seed = 7),
    class = "samplyr_error_phase_key_ambiguous"
  )
  staged <- execute(design, phase1, stages = 1, seed = 7)
  expect_error(
    execute(staged, frame, seed = 8),
    class = "samplyr_error_phase_key_ambiguous"
  )
  # Phase 1 drew whole EAs, so every listed household has its EA's
  # weight: 10 / 5, then 5 / 2, then 10 / 3.
  eas <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 5) |>
    execute(frame, seed = 1)
  design2 <- sampling_design() |>
    add_stage("ea") |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage("hh") |>
    draw(n = 3)
  for (sample in list(
    execute(design2, eas, frame, seed = 7),
    execute(execute(design2, eas, stages = 1, seed = 7), frame, seed = 8)
  )) {
    expect_identical(nrow(sample), 6L)
    expect_equal(
      sample$.weight,
      rep(10 / 5 * 5 / 2 * 10 / 3, 6),
      tolerance = 1e-12
    )
  }
})

## execute() accepts the frames as one list

test_that("a single unnamed list is the same call as separate frames", {
  design <- mf_design()
  dots <- execute(design, mf_schools(), mf_classes(), mf_students(), seed = 7)
  listed <- execute(
    design,
    list(mf_schools(), mf_classes(), mf_students()),
    seed = 7
  )

  expect_identical(mf_keys(dots), mf_keys(listed))
  expect_identical(dots$.weight, listed$.weight)

  # The recorded mapping cannot distinguish the spellings either.
  expect_identical(
    attr(dots, "metadata")$frame_schedule,
    attr(listed, "metadata")$frame_schedule
  )

  # One hierarchy in a one-element list is still one frame.
  expect_identical(
    mf_keys(execute(design, list(mf_hierarchy()), seed = 7)),
    mf_keys(execute(design, mf_hierarchy(), seed = 7))
  )
})

test_that("the list form works for a continuation", {
  design <- mf_design()
  stage1 <- execute(design, mf_schools(), stages = 1, seed = 2)
  dots <- execute(stage1, mf_classes(), mf_students(), stages = 2:3, seed = 3)
  listed <- execute(
    stage1,
    list(mf_classes(), mf_students()),
    stages = 2:3,
    seed = 3
  )
  expect_identical(mf_keys(dots), mf_keys(listed))
})

test_that("inner names label frames and outer names stay arguments", {
  design <- mf_design()
  labelled <- execute(
    design,
    list(
      schools = mf_schools(),
      classes = mf_classes(),
      students = mf_students()
    ),
    seed = 7
  )
  expect_identical(
    unlist(attr(labelled, "metadata")$frame_schedule$labels),
    c("schools", "classes", "students")
  )

  # A misspelled reserved argument is still an argument, not a frame label.
  expect_error(
    execute(design, mf_hierarchy(), seedd = 1),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    execute(design, mf_hierarchy(), stage = 1),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("a list combined with separate frames is rejected", {
  design <- mf_design()
  expect_error(
    execute(design, list(mf_schools(), mf_classes()), mf_students(), seed = 7),
    class = "samplyr_error_frame_count"
  )
  expect_error(
    execute(design, mf_schools(), list(mf_classes(), mf_students()), seed = 7),
    class = "samplyr_error_frame_count"
  )
  expect_error(
    execute(design, list(), seed = 7),
    "At least one frame",
    class = "samplyr_error_frame_count"
  )
})

## The list form reaches every preflight the dots form does

test_that("the two-phase preflight runs for the list form too", {
  frame <- data.frame(psu = rep(1:10, each = 5), id = 1:50, x = 1)

  non_unique <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 2)
  design <- sampling_design() |> cluster_by(psu) |> draw(n = 2)
  # Drawn from phase 1 alone, the rows link by position in both spellings.
  expect_no_warning(validate_frame(design, non_unique))
  expect_no_warning(validate_frame(design, list(non_unique)))

  elements <- data.frame(id = 1:100, x = 1)
  no_bridge <- sampling_design() |> draw(n = 40) |> execute(elements, seed = 1)
  unlinked <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = x)
  expect_no_warning(validate_frame(unlinked, no_bridge))
  expect_no_warning(validate_frame(unlinked, list(no_bridge)))

  # A later stage drawn from a separate register links by declared keys,
  # which the list form checks too.
  persons <- data.frame(psu = rep(1:10, each = 6), person = 1:60)
  two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  expect_warning(
    validate_frame(two_stage, list(non_unique, persons)),
    class = "samplyr_warning_phase_linkage"
  )

  # And the linkable design stays quiet in both spellings.
  linkable_phase <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 40) |>
    execute(elements, seed = 1)
  linkable <- sampling_design() |> cluster_by(id) |> draw(n = 10)
  expect_no_warning(validate_frame(linkable, linkable_phase))
  expect_no_warning(validate_frame(linkable, list(linkable_phase)))
})

test_that("a name inside the frame list is a label, not an argument", {
  design <- sampling_design() |> draw(n = 1)

  err <- expect_error(
    execute(design, list(ok = data.frame(x = 1), bad = 42)),
    class = "samplyr_error_frame_not_data_frame"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), 'frame 2 "bad"')

  expect_error(
    execute(design, list(data.frame(x = 1), 42)),
    class = "samplyr_error_frame_not_data_frame"
  )

  # On the call's own arguments a name can still be a misspelled argument.
  expect_error(
    execute(design, data.frame(x = 1), bad = 42),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    execute(design, data.frame(x = 1), seedd = 42),
    class = "samplyr_error_unknown_argument"
  )
})

## Stage arguments are named exactly, never prefix-matched

test_that("the singular stage is rejected, and the error names the plural", {
  sample <- execute(
    mf_design(),
    mf_hierarchy(),
    seed = 7,
    frame_digest = "full"
  )
  design <- mf_design()
  frame <- mf_hierarchy()

  for (call in list(
    function() validate_frame(design, frame, stage = 1),
    function() joint_expectation(sample, stage = 1),
    function() frame_summary(sample, stage = 1),
    function() execute(design, frame, stage = 1)
  )) {
    err <- expect_error(call(), class = "samplyr_error_unknown_argument")
    expect_match(cli::ansi_strip(conditionMessage(err)), "Did you mean .stages")
  }

  # Partial matching would have accepted any prefix, teaching nothing.
  expect_error(
    frame_summary(sample, st = 1),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    joint_expectation(sample, stag = 1),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("arguments after the dots must be named", {
  sample <- execute(
    mf_design(),
    mf_hierarchy(),
    seed = 7,
    frame_digest = "full"
  )
  design <- mf_design()
  frame <- mf_hierarchy()

  expect_error(
    validate_frame(design, frame, 1),
    class = "samplyr_error_unnamed_argument"
  )
  expect_error(
    joint_expectation(sample, frame, 1),
    class = "samplyr_error_unnamed_argument"
  )
  expect_error(
    frame_summary(sample, frame, 1),
    class = "samplyr_error_unnamed_argument"
  )
  # `frame_summary()` takes `frame` second, so a bare value is read as one.
  expect_error(
    frame_summary(sample, 1),
    class = "samplyr_error_frame_not_data_frame"
  )

  # Named, the same calls succeed.
  expect_true(validate_frame(design, frame, stages = 1))
  expect_identical(nrow(frame_summary(sample, stages = 1)), 1L)
})

test_that("a stray argument is diagnosed without being evaluated", {
  # Reading the names of the dots must not force a stray expression.
  sample <- execute(
    mf_design(),
    mf_hierarchy(),
    seed = 7,
    frame_digest = "full"
  )
  design <- mf_design()
  frame <- mf_hierarchy()

  for (call in list(
    function() validate_frame(design, frame, stage = stop("forced")),
    function() joint_expectation(sample, stage = stop("forced")),
    function() frame_summary(sample, stage = stop("forced")),
    function() execute(design, frame, stage = stop("forced"))
  )) {
    err <- expect_error(call(), class = "samplyr_error_unknown_argument")
    expect_match(cli::ansi_strip(conditionMessage(err)), "Did you mean .stages")
  }

  # The helper's own formals are not reserved names a caller can collide with.
  expect_error(
    validate_frame(design, frame, candidates = 5),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    frame_summary(sample, call = 5),
    class = "samplyr_error_unknown_argument"
  )
})

## Fingerprint extraction is exact, and a shape mismatch is a difference

test_that("a multi-frame file does not answer a request for one fingerprint", {
  # `fingerprint` is a prefix of `fingerprints`, so `$` would return them all.
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = list(schools, classes, students))
  restored <- read_design(path)

  info <- attr(restored, "frame_info")
  expect_null(info[["fingerprint"]])
  expect_length(info[["fingerprints"]], 3L)

  # The registers as recorded compare clean.
  expect_no_message(
    validate_frame(restored, list(schools, classes, students))
  )

  # One register against a three-register file is a shape difference.
  msg <- cli::ansi_strip(paste(
    testthat::capture_messages(validate_frame(restored, schools, stages = 1)),
    collapse = ""
  ))
  expect_match(msg, "1 frame supplied; 3 recorded")
  expect_no_match(msg, "new column")
})

test_that("a fingerprint count that cannot match is reported, not skipped", {
  # samplyr cannot write such a file, so the artifacts are doctored here.
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  redo <- function(json, edit) {
    payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
    jsonlite::toJSON(edit(payload), auto_unbox = TRUE, null = "null")
  }

  # No digest, since a jsonlite round trip cannot preserve it exactly.
  multi <- execute(
    mf_design(),
    schools,
    classes,
    students,
    seed = 7,
    frame_digest = "none"
  )
  doctored <- redo(
    design_json(multi, frame = list(schools, classes, students)),
    function(p) {
      p$frame$fingerprint <- p$frame$fingerprints[[1]]
      p$frame$fingerprints <- NULL
      p
    }
  )
  err <- expect_error(
    replay_design(read_design(doctored), list(schools, classes, students)),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "3 frames supplied; 1 recorded"
  )

  # And the mirror case: one frame recorded as several.
  one <- execute(mf_design(), mf_hierarchy(), seed = 7, frame_digest = "none")
  doctored2 <- redo(
    design_json(one, frame = mf_hierarchy()),
    function(p) {
      p$frame$fingerprints <- list(p$frame$fingerprint, p$frame$fingerprint)
      p$frame$fingerprint <- NULL
      p
    }
  )
  err2 <- expect_error(
    replay_design(read_design(doctored2), mf_hierarchy()),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err2)),
    "1 frame supplied; 2 recorded"
  )

  # The write side stops with an error before creating either artifact.
  path <- withr::local_tempfile(fileext = ".json")
  expect_error(
    write_design(multi, path, frame = schools),
    class = "samplyr_error_serialize_frame_count"
  )
  expect_error(
    write_design(one, path, frame = list(schools, classes)),
    class = "samplyr_error_serialize_frame_count"
  )
})

test_that("recorded fingerprints normalize to one shape", {
  schools <- mf_schools()
  one <- list(fingerprint = list(nrow = 4L))
  many <- list(fingerprints = list(list(nrow = 4L), list(nrow = 8L)))

  expect_length(samplyr:::recorded_fingerprints(one), 1L)
  expect_length(samplyr:::recorded_fingerprints(many), 2L)
  expect_null(samplyr:::recorded_fingerprints(list()))
  expect_null(samplyr:::recorded_fingerprints(NULL))

  # A file with no fingerprint at all compares clean.
  expect_identical(
    samplyr:::fingerprint_diffs(list(), list(schools)),
    character(0)
  )
})

test_that("saving without a frame warns only when none was ever recorded", {
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()
  sample <- execute(mf_design(), schools, classes, students, seed = 7)

  # The warning reads the portable record, where the plural spelling lives.
  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = list(schools, classes, students))
  restored <- read_design(path)

  path2 <- withr::local_tempfile(fileext = ".json")
  expect_no_warning(write_design(restored, path2))

  bare <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(sample, bare),
    "without a frame fingerprint",
    class = "samplyr_warning_no_fingerprint"
  )
})

test_that("an optional field is never shadowed by a longer sibling", {
  skip_if_slow()
  # `$` resolves an absent name to its only longer sibling, so read with `[[`.
  schools <- mf_schools()
  classes <- mf_classes()
  students <- mf_students()

  multi <- execute(
    mf_design(),
    schools,
    classes,
    students,
    seed = 7,
    frame_digest = "full"
  )
  one <- execute(mf_design(), mf_hierarchy(), seed = 7)
  replicated <- execute(mf_design(), mf_hierarchy(), seed = 7, reps = 2)
  partial <- execute(mf_design(), schools, stages = 1, seed = 2)
  continued <- execute(partial, classes, students, stages = 2:3, seed = 3)

  path_multi <- withr::local_tempfile(fileext = ".json")
  write_design(multi, path_multi, frame = list(schools, classes, students))
  path_one <- withr::local_tempfile(fileext = ".json")
  write_design(one, path_one, frame = mf_hierarchy())
  restored_multi <- read_design(path_multi)
  restored_one <- read_design(path_one)

  # A field absent from any one shape counts as optional.
  variants <- list(
    metadata = list(
      attr(multi, "metadata"),
      attr(one, "metadata"),
      attr(replicated, "metadata"),
      attr(continued, "metadata")
    ),
    receipt = list(
      samplyr:::encode_execution(multi),
      samplyr:::encode_execution(replicated),
      samplyr:::encode_execution(continued)
    ),
    frame_info = list(
      attr(restored_multi, "frame_info"),
      attr(restored_one, "frame_info")
    ),
    portable_frame_info = list(
      attr(restored_multi, "portable_frame_info"),
      attr(restored_one, "portable_frame_info")
    ),
    digest = list(get_frame_digest(multi), get_frame_digest(one)),
    digest_frame = list(
      get_frame_digest(multi)$frames[[1]],
      get_frame_digest(one)$frames[[1]]
    ),
    digest_stage = list(
      get_frame_digest(multi)$stages[[1]],
      get_frame_digest(one)$stages[[1]]
    ),
    frame_schedule = list(
      attr(multi, "metadata")$frame_schedule,
      attr(one, "metadata")$frame_schedule
    )
  )

  shadowed <- character(0)
  for (nm in names(variants)) {
    shapes <- Filter(is.list, variants[[nm]])
    every <- unique(unlist(lapply(shapes, names)))
    always <- Reduce(intersect, lapply(shapes, names))
    for (field in setdiff(every, always)) {
      longer <- setdiff(every[startsWith(every, field)], field)
      if (length(longer) > 0) {
        shadowed <- c(shadowed, paste0(nm, ":", field))
      }
    }
  }

  expect_identical(
    sort(shadowed),
    c("frame_info:fingerprint", "portable_frame_info:fingerprint")
  )
})

## A parent id its class declares missing names no parent

# haven's labelled_spss reads NA under is.na() and its code under vctrs and
# dplyr. Linking used the code, so a listing row under a declared-missing code
# equal to a selected id was drawn as that parent's row. The oracle of every
# test is the same listing with those rows removed, under the same seed.

dm_psu <- function() data.frame(psu_id = c(1, 2, 3, 4))

dm_listing <- function(psu_id) {
  data.frame(psu_id = psu_id, hh_id = seq_along(psu_id))
}

dm_design <- function(on_empty = "error", n1 = 4, method1 = "srswor") {
  sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu_id) |>
    draw(n = n1, method = method1) |>
    add_stage("hh") |>
    draw(n = 2, on_empty = on_empty)
}

# Every declared-missing form, with the rows of PSU 1 missing.
dm_codes <- function() {
  ids <- rep(c(1, 2, 3, 4), each = 5)
  list(
    na_values = haven::labelled_spss(ids, na_values = 1),
    na_range = haven::labelled_spss(ids, na_range = c(0.5, 1.5)),
    plain_na = replace(ids, ids == 1, NA)
  )
}

dm_run <- function(design, frames, seed = 1) {
  warnings <- character(0)
  out <- withCallingHandlers(
    tryCatch(
      execute(design, frames, seed = seed, frame_digest = "full"),
      error = identity
    ),
    warning = function(w) {
      warnings <<- c(warnings, cli::ansi_strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  list(out = out, warnings = warnings)
}

dm_rows <- function(s) {
  data.frame(
    psu_id = as.double(vctrs::vec_data(s$psu_id)),
    hh_id = s$hh_id,
    weight = s$.weight
  )
}

test_that("a declared-missing parent code leaves its parent without rows", {
  skip_if_slow()
  skip_if_not_installed("haven")
  checked <- character(0)
  for (form in names(dm_codes())) {
    listing <- dm_listing(dm_codes()[[form]])
    removed <- listing[!is.na(listing$psu_id), , drop = FALSE]

    err <- dm_run(dm_design("error"), list(dm_psu(), listing))$out
    expect_s3_class(err, "samplyr_error_frame_missing_parent")

    for (mode in c("warn", "silent")) {
      got <- dm_run(dm_design(mode), list(dm_psu(), listing))
      want <- dm_run(dm_design(mode), list(dm_psu(), removed))
      expect_s3_class(got$out, "tbl_sample")
      expect_identical(dm_rows(got$out), dm_rows(want$out), info = form)
      expect_identical(got$warnings, want$warnings, info = form)
      expect_identical(
        attr(got$out, "metadata")$empty_parents,
        attr(want$out, "metadata")$empty_parents,
        info = form
      )
      expect_false(is.null(get_frame_digest(got$out)), info = form)
      checked <- c(checked, paste(form, mode))
    }
    # Written out: PSU 1 contributes nothing, the others 2 of 5 rows each.
    silent <- dm_run(dm_design("silent"), list(dm_psu(), listing))$out
    expect_identical(sort(unique(dm_rows(silent)$psu_id)), c(2, 3, 4))
    expect_equal(silent$.weight, rep(5 / 2, 6))
  }
  expect_setequal(
    checked,
    c(
      "na_values warn",
      "na_values silent",
      "na_range warn",
      "na_range silent",
      "plain_na warn",
      "plain_na silent"
    )
  )
})

test_that("a character id declared missing is filtered as a numeric one is", {
  skip_if_not_installed("haven")
  psu <- data.frame(psu_id = c("P1", "P2", "P3", "P4"))
  ids <- rep(psu$psu_id, each = 5)
  listing <- dm_listing(haven::labelled_spss(ids, na_values = "P1"))
  removed <- listing[!is.na(listing$psu_id), , drop = FALSE]

  err <- dm_run(dm_design("error"), list(psu, listing))$out
  expect_s3_class(err, "samplyr_error_frame_missing_parent")

  got <- dm_run(dm_design("silent"), list(psu, listing))$out
  want <- dm_run(dm_design("silent"), list(psu, removed))$out
  expect_identical(
    as.character(vctrs::vec_data(got$psu_id)),
    as.character(vctrs::vec_data(want$psu_id))
  )
  expect_identical(got$hh_id, want$hh_id)
  expect_false(anyNA(got$psu_id))
})

test_that("labelled ids with no missing code, or a code no parent uses, link", {
  skip_if_not_installed("haven")
  ids <- rep(c(1, 2, 3, 4), each = 5)
  plain <- dm_run(dm_design(), list(dm_psu(), dm_listing(ids)))
  labelled <- dm_run(
    dm_design(),
    list(dm_psu(), dm_listing(haven::labelled_spss(ids)))
  )
  expect_identical(dm_rows(labelled$out), dm_rows(plain$out))
  expect_identical(nrow(plain$out), 8L)

  # Rows under a declared-missing code that is no parent's id.
  extra <- dm_listing(haven::labelled_spss(c(ids, 99, 99), na_values = 99))
  got <- dm_run(dm_design(), list(dm_psu(), extra))
  expect_identical(got$warnings, character(0))
  expect_identical(dm_rows(got$out), dm_rows(plain$out))
  expect_false(is.null(get_frame_digest(got$out)))
})

test_that("a continuation filters a declared-missing parent code too", {
  skip_if_not_installed("haven")
  listing <- dm_listing(dm_codes()$na_values)
  removed <- listing[!is.na(listing$psu_id), , drop = FALSE]
  for (mode in c("error", "silent")) {
    design <- dm_design(mode)
    first <- execute(design, dm_psu(), stages = 1, seed = 1)
    got <- tryCatch(execute(first, listing, seed = 2), error = identity)
    if (identical(mode, "error")) {
      expect_s3_class(got, "samplyr_error_frame_missing_parent")
    } else {
      want <- execute(first, removed, seed = 2)
      expect_identical(dm_rows(got), dm_rows(want))
    }
  }
})

test_that("a continued scan reaches no unit under a declared-missing code", {
  skip_if_not_installed("haven")
  # The households listed under the missing code have no persons, so a scan
  # that reached them would report a register gap the control does not have.
  hh <- data.frame(
    psu_id = haven::labelled_spss(rep(c(1, 2, 3, 4), each = 3), na_values = 1),
    hh_id = 1:12
  )
  person <- data.frame(
    psu_id = rep(rep(c(2, 3, 4), each = 3), each = 2),
    hh_id = rep(4:12, each = 2),
    person_id = 1:18
  )
  removed <- hh[!is.na(hh$psu_id), , drop = FALSE]
  design <- sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu_id) |>
    draw(n = 2) |>
    add_stage("hh") |>
    cluster_by(hh_id) |>
    draw(n = 2, on_empty = "silent") |>
    add_stage("person") |>
    draw(n = 1)
  first <- execute(design, dm_psu(), stages = 1, seed = 3)
  collect <- function(listing) {
    warnings <- character(0)
    withCallingHandlers(
      execute(first, listing, person, seed = 4),
      warning = function(w) {
        warnings <<- c(warnings, cli::ansi_strip(conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    )
    warnings
  }
  expect_identical(collect(hh), collect(removed))
})

test_that("a parent drawn twice with replacement keeps its rows separate from a missing code", {
  skip_if_not_installed("haven")
  listing <- dm_listing(dm_codes()$na_values)
  removed <- listing[!is.na(listing$psu_id), , drop = FALSE]
  design <- dm_design("silent", n1 = 4, method1 = "srswr")
  twice <- FALSE
  for (seed in 1:5) {
    got <- dm_run(design, list(dm_psu(), listing), seed = seed)$out
    want <- dm_run(design, list(dm_psu(), removed), seed = seed)$out
    expect_identical(dm_rows(got), dm_rows(want), info = paste("seed", seed))
    first <- execute(design, dm_psu(), stages = 1, seed = seed)
    twice <- twice || anyDuplicated(first$psu_id) > 0L
  }
  expect_true(twice)
})

test_that("a compound ancestry with one component declared missing is incomplete", {
  skip_if_not_installed("haven")
  hh <- data.frame(psu_id = rep(c(1, 2), each = 3), hh_id = rep(1:3, 2))
  person <- data.frame(
    psu_id = rep(hh$psu_id, each = 2),
    hh_id = haven::labelled_spss(rep(hh$hh_id, each = 2), na_values = 2),
    person_id = seq_len(12)
  )
  removed <- person[!is.na(person$hh_id), , drop = FALSE]
  three_stages <- function(on_empty) {
    sampling_design() |>
      add_stage("psu") |>
      cluster_by(psu_id) |>
      draw(n = 2) |>
      add_stage("hh") |>
      cluster_by(hh_id) |>
      draw(n = 3) |>
      add_stage("person") |>
      draw(n = 1, on_empty = on_empty)
  }
  design <- three_stages("silent")
  frames <- list(data.frame(psu_id = c(1, 2)), hh)
  got <- execute(design, c(frames, list(person)), seed = 1)
  want <- execute(design, c(frames, list(removed)), seed = 1)
  expect_identical(got$person_id, want$person_id)
  expect_identical(got$.weight, want$.weight)
  expect_false(any(as.double(vctrs::vec_data(got$hh_id)) == 2))

  # The scan names the households whose only persons have the missing code.
  refused <- dm_run(three_stages("error"), c(frames, list(person)))
  expect_s3_class(refused$out, "samplyr_error_frame_missing_parent")
  expect_length(refused$warnings, 1L)
  expect_match(refused$warnings, "2 candidate units of stage 3", fixed = TRUE)
  expect_match(refused$warnings, "1/2, 2/2.", fixed = TRUE)
})

test_that("a register gap under a declared-missing code is reported as one", {
  skip_if_slow()
  skip_if_not_installed("haven")
  listing <- dm_listing(dm_codes()$na_values)
  removed <- listing[!is.na(listing$psu_id), , drop = FALSE]
  # Two of four PSUs, so some seed leaves PSU 1 out and only the scan finds it.
  design <- dm_design("error", n1 = 2)
  seen <- FALSE
  for (seed in 1:6) {
    got <- dm_run(design, list(dm_psu(), listing), seed = seed)
    want <- dm_run(design, list(dm_psu(), removed), seed = seed)
    expect_identical(got$warnings, want$warnings, info = paste("seed", seed))
    expect_identical(
      class(got$out),
      class(want$out),
      info = paste("seed", seed)
    )
    seen <- seen ||
      any(grepl("Some candidate units have no rows", got$warnings))
  }
  expect_true(seen)
  expect_error(
    validate_frame(design, list(dm_psu(), listing)),
    class = "samplyr_error_frame_ancestry_na"
  )
})

test_that("a copied variable declared missing below does not match its parent", {
  skip_if_not_installed("haven")
  psu <- data.frame(psu_id = 1:4, region = c(1, 1, 2, 2))
  design <- sampling_design() |>
    add_stage("psu") |>
    stratify_by(region) |>
    cluster_by(psu_id) |>
    draw(n = 2) |>
    add_stage("hh") |>
    draw(n = 2)
  region <- rep(psu$region, each = 5)
  for (form in c("labelled", "plain")) {
    below <- if (identical(form, "labelled")) {
      haven::labelled_spss(region, na_values = 1)
    } else {
      replace(region, region == 1, NA)
    }
    listing <- data.frame(
      psu_id = rep(1:4, each = 5),
      hh_id = 1:20,
      region = below
    )
    expect_error(
      execute(design, list(psu, listing), seed = 1),
      class = "samplyr_error_frame_parent_conflict",
      info = form
    )
  }
})

test_that("the copied columns are checked on every unit of the register", {
  # `tenure` varies inside EAs 1 to 3 only, so whether it held one value on
  # the selected EAs depended on the seed.
  eas <- data.frame(
    ea = rep(1:6, each = 2),
    block = 1:12,
    district = rep(c("N", "S"), each = 6),
    tenure = c(rep(c("own", "rent"), 3), rep("own", 6))
  )
  households <- data.frame(ea = rep(1:6, each = 4), hh = 1:24)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  columns <- function(s) paste(sort(names(s)), collapse = ",")
  one_call <- vapply(
    1:200,
    function(seed) columns(execute(design, eas, households, seed = seed)),
    ""
  )
  continued <- vapply(
    1:50,
    function(seed) {
      s1 <- execute(design, eas, stages = 1, seed = seed)
      columns(execute(s1, households, seed = seed + 1))
    },
    ""
  )
  expect_identical(unique(c(one_call, continued)), one_call[1])
  s <- execute(design, eas, households, seed = 1)
  expect_true("district" %in% names(s))
  expect_false("tenure" %in% names(s))
  # Six replicates of 2 EAs and 2 households.
  expect_identical(
    nrow(execute(design, eas, households, seed = 1, reps = 6)),
    24L
  )
})

test_that("cohort draws copy the same unit columns for every panel", {
  blocks <- data.frame(ea = rep(1:60, each = 2), block = 1:120)
  blocks$h <- rep(c("a", "b"), each = 60)
  blocks$zone <- rep(1:12, each = 10)
  # Varies inside the first ten EAs only.
  blocks$part <- ifelse(blocks$ea <= 10, blocks$block %% 2, 7)
  schedule <- expand.grid(panel = 1:3, period = 1:3)
  schedule$active <- schedule$panel == schedule$period
  schedule$visit <- ifelse(schedule$active, 1L, NA)
  master <- execute(
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = 9) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 4),
    blocks,
    stages = 1,
    seed = 1,
    panels = schedule
  )
  # Columns added to the master are judged on all its units.
  master$crew <- master$ea %% 3
  master$tag <- ifelse(master$ea == min(master$ea), master$block, 0L)
  households <- data.frame(ea = rep(1:60, each = 20))
  households$hh <- seq_len(nrow(households))
  for (period in 1:3) {
    master <- execute(master, households, period = period, seed = 10 + period)
  }
  for (period in 1:3) {
    occasion <- execute(master, period = period)
    expect_identical(
      occasion$zone,
      blocks$zone[match(occasion$ea, blocks$ea)],
      info = paste("period", period)
    )
    expect_identical(
      occasion$crew,
      occasion$ea %% 3,
      info = paste("period", period)
    )
    expect_false(
      any(c("part", "tag") %in% names(occasion)),
      info = paste("period", period)
    )
  }
})

test_that("a sample saved before the unit columns were recorded copies none", {
  eas <- data.frame(
    ea = rep(1:6, each = 2),
    district = rep(c("N", "S"), each = 6)
  )
  households <- data.frame(ea = rep(1:6, each = 4), hh = 1:24)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  s1 <- execute(design, eas, stages = 1, seed = 1)
  expect_true("district" %in% names(execute(s1, households, seed = 2)))
  meta <- attr(s1, "metadata")
  meta$unit_columns <- NULL
  attr(s1, "metadata") <- meta
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(s1, path)
  s2 <- execute(readRDS(path), households, seed = 2)
  expect_false("district" %in% names(s2))
  expect_identical(nrow(s2), 4L)
})
