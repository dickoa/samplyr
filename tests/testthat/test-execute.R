test_frame <- function() {
  set.seed(123)
  data.frame(
    id = 1:1000,
    region = rep(c("North", "South", "East", "West"), each = 250),
    urban_rural = rep(c("Urban", "Rural"), 500),
    school_id = rep(1:100, each = 10),
    enrollment = rep(sample(100:500, 100, replace = TRUE), each = 10),
    value = rnorm(1000)
  )
}

test_that("execute() returns a tbl_sample", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_s3_class(result, "tbl_sample")
  expect_true(is_tbl_sample(result))
})

test_that("execute() selects the requested number of units", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 100)
})

test_that("execute() adds weight columns", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_true(".weight" %in% names(result))
  expect_true(".sample_id" %in% names(result))
})

test_that("execute() keeps .sample_id unique in a clustered sample", {
  frame <- data.frame(
    psu = rep(1:4, each = 3),
    ssu = 1:12
  )

  result <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    execute(frame, seed = 1)

  expect_equal(length(unique(result$.sample_id)), nrow(result))
})

test_that(".sample_id is unique in a partial clustered sample", {
  frame <- data.frame(
    psu = rep(1:4, each = 3),
    ssu = 1:12
  )

  # fmt: skip
  design <- sampling_design() |>
    add_stage("PSU") |>
      cluster_by(psu) |>
      draw(n = 2) |>
    add_stage("SSU") |>
      draw(n = 1)

  stage1 <- execute(design, frame, stages = 1, seed = 1)

  expect_equal(length(unique(stage1$.sample_id)), nrow(stage1))
})

test_that("the weights of execute() sum to the population size", {
  frame <- test_frame()
  N <- nrow(frame)

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_equal(sum(result$.weight), N)
})

test_that("execute() requires at least one frame", {
  d <- sampling_design() |> draw(n = 100)

  expect_error(
    execute(d),
    "At least one frame",
    class = "samplyr_error_frame_count"
  )
})

test_that("execute() rejects a stage without draw()", {
  d <- sampling_design() |>
    stratify_by(region)

  frame <- test_frame()

  expect_error(
    execute(d, frame, seed = 42),
    "has no `draw\\(\\)`",
    class = "samplyr_error_stage_incomplete"
  )
})

test_that("execute() requires the design variables in the frame", {
  frame <- data.frame(id = 1:100, x = rnorm(100))

  # A missing column is detected before selection.
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 10) |>
      execute(frame, seed = 42),
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("execute() selects units in every stratum", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 25) |>
    execute(frame, seed = 42)

  expect_equal(length(unique(result$region)), 4)

  counts <- table(result$region)
  expect_true(all(counts == 25))
})

test_that("execute() allocates in proportion to stratum size", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 200) |>
    execute(frame, seed = 42)

  # Each region is 25% of the population, so about 50 of 200.
  counts <- table(result$region)
  expect_true(all(counts >= 45 & counts <= 55))
})

test_that("execute() with the same seed returns the same sample", {
  frame <- test_frame()
  design <- sampling_design() |> draw(n = 100)

  result1 <- execute(design, frame, seed = 42)
  result2 <- execute(design, frame, seed = 42)

  expect_equal(result1$id, result2$id)
})

test_that("execute() requires seed to be a single integer", {
  frame <- test_frame()
  design <- sampling_design() |> draw(n = 100)

  expect_error(
    execute(design, frame, seed = 1.5),
    "single integer",
    class = "samplyr_error_seed_range"
  )

  expect_error(
    execute(design, frame, seed = NA_real_),
    "single integer",
    class = "samplyr_error_seed_range"
  )
})

test_that("execute() without seed returns different samples", {
  frame <- test_frame()
  design <- sampling_design() |> draw(n = 100)

  result1 <- execute(design, frame)
  result2 <- execute(design, frame)

  expect_false(identical(result1$id, result2$id))
})

test_that("execute() with frac selects the requested fraction", {
  frame <- test_frame()
  N <- nrow(frame)

  result <- sampling_design() |>
    draw(frac = 0.1) |>
    execute(frame, seed = 42)

  n_expected <- ceiling(N * 0.1)
  expect_equal(nrow(result), n_expected)
})

test_that("execute() with cluster_by selects whole clusters", {
  frame <- test_frame()

  result <- sampling_design() |>
    cluster_by(school_id) |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  n_schools <- length(unique(result$school_id))
  expect_equal(n_schools, 20)

  # Each selected school has its 10 students in the sample.
  school_counts <- table(result$school_id)
  expect_true(all(school_counts == 10))
})

test_that("execute() stores the design in the sample", {
  frame <- test_frame()
  design <- sampling_design(title = "Test Survey") |>
    draw(n = 100)

  result <- execute(design, frame, seed = 42)

  stored_design <- get_design(result)
  expect_equal(stored_design$title, "Test Survey")
})

test_that("execute() with stages returns a partial sample", {
  frame <- test_frame()

  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 20) |>
    add_stage(label = "Students") |>
      draw(n = 5)

  result <- execute(design, frame, stages = 1, seed = 42)

  stages_exec <- get_stages_executed(result)
  expect_equal(stages_exec, 1)
})

test_that("a partial sample is continued at its next stage", {
  frame <- test_frame()

  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 20) |>
    add_stage(label = "Students") |>
      draw(n = 5)

  stage1_result <- execute(design, frame, stages = 1, seed = 42)

  stage2_result <- stage1_result |> execute(frame, seed = 43)

  stages_exec <- get_stages_executed(stage2_result)
  expect_equal(stages_exec, c(1, 2))

  # 20 schools * 5 students.
  expect_equal(nrow(stage2_result), 100)
})

test_that("execute() with round='up' uses ceiling", {
  frame <- data.frame(id = 1:105, x = rnorm(105))

  result <- sampling_design() |>
    draw(frac = 0.1, round = "up") |>
    execute(frame, seed = 42)

  # 105 * 0.1 = 10.5, ceiling = 11
  expect_equal(nrow(result), 11)
})

test_that("execute() with round='down' uses floor", {
  frame <- data.frame(id = 1:105, x = rnorm(105))

  result <- sampling_design() |>
    draw(frac = 0.1, round = "down") |>
    execute(frame, seed = 42)

  # 105 * 0.1 = 10.5, floor = 10
  expect_equal(nrow(result), 10)
})

test_that("execute() with round='nearest' uses standard rounding", {
  frame1 <- data.frame(id = 1:102, x = rnorm(102))

  result1 <- sampling_design() |>
    draw(frac = 0.1, round = "nearest") |>
    execute(frame1, seed = 42)

  # 102 * 0.1 = 10.2, round = 10
  expect_equal(nrow(result1), 10)

  frame2 <- data.frame(id = 1:108, x = rnorm(108))

  result2 <- sampling_design() |>
    draw(frac = 0.1, round = "nearest") |>
    execute(frame2, seed = 42)

  # 108 * 0.1 = 10.8, round = 11
  expect_equal(nrow(result2), 11)
})

test_that("execute() with stratified sampling respects round parameter", {
  frame <- data.frame(
    id = 1:100,
    region = c(rep("A", 33), rep("B", 67))
  )

  result_up <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = 0.1, round = "up") |>
    execute(frame, seed = 42)

  # ceiling(3.3) + ceiling(6.7) = 4 + 7.
  expect_equal(nrow(result_up), 11)

  result_nearest <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = 0.1, round = "nearest") |>
    execute(frame, seed = 42)

  # round(3.3) + round(6.7) = 3 + 7.
  expect_equal(nrow(result_nearest), 10)
})

test_that("execute() with round='down' gives at least 1 unit per stratum", {
  frame <- data.frame(
    id = 1:110,
    region = c(rep("A", 5), rep("B", 105))
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = 0.1, round = "down") |>
    execute(frame, seed = 42)

  counts <- table(result$region)

  # floor(0.5) would be 0, but the minimum is 1.
  expect_true(counts["A"] >= 1)

  # B: 105 * 0.1 = 10.5, floor = 10
  expect_equal(as.integer(counts["B"]), 10)
})

test_that("in a single-stage sample, .weight_1 equals .weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_true(".weight_1" %in% names(result))

  expect_equal(result$.weight_1, result$.weight)
})

test_that("the weight of a multi-stage sample is the product of its stage weights", {
  frame <- test_frame()

  # fmt: skip
  result <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 20) |>
    add_stage(label = "Students") |>
      draw(n = 5) |>
    execute(frame, seed = 42)

  expect_true(".weight_1" %in% names(result))
  expect_true(".weight_2" %in% names(result))

  expect_equal(result$.weight, result$.weight_1 * result$.weight_2)
})

test_that("the weights multiply across stages executed in separate calls", {
  frame <- test_frame()

  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 20) |>
    add_stage(label = "Students") |>
      draw(n = 5)

  stage1_result <- execute(design, frame, stages = 1, seed = 42)

  expect_true(".weight_1" %in% names(stage1_result))
  expect_true(all(stage1_result$.weight > 0))

  final_result <- stage1_result |> execute(frame, seed = 43)

  expect_true(".weight_1" %in% names(final_result))
  expect_true(".weight_2" %in% names(final_result))

  expect_equal(
    final_result$.weight,
    final_result$.weight_1 * final_result$.weight_2
  )
})

test_that("a stratified sample has a positive stage weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 200) |>
    execute(frame, seed = 42)

  expect_true(all(result$.weight > 0))

  expect_true(".weight_1" %in% names(result))
})

test_that("a cluster sample has a positive stage weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    cluster_by(school_id) |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  expect_true(all(result$.weight > 0))

  expect_true(".weight_1" %in% names(result))
})

test_that("units are selected within stage-1 clusters when both stages have cluster_by", {
  frame <- test_frame()

  # fmt: skip
  result <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 10) |>
    add_stage(label = "Students") |>
      cluster_by(id) |>
      draw(n = 3) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 30)
  expect_equal(length(unique(result$school_id)), 10)

  students_per_school <- table(result$school_id)
  expect_true(all(students_per_school == 3))
})

test_that("cluster_by(id) at stage 2 gives the sample sizes of no cluster_by", {
  frame <- test_frame()

  # fmt: skip
  result_with <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 10) |>
    add_stage(label = "Students") |>
      cluster_by(id) |>
      draw(n = 3) |>
    execute(frame, seed = 42)

  # fmt: skip
  result_without <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 10) |>
    add_stage(label = "Students") |>
      draw(n = 3) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result_with), nrow(result_without))

  expect_equal(
    sort(unique(result_with$school_id)),
    sort(unique(result_without$school_id))
  )
  expect_true(all(table(result_with$school_id) == 3))
  expect_true(all(table(result_without$school_id) == 3))
})

test_that("with cluster_by at both stages, the weight is the product of the stage weights", {
  frame <- test_frame()

  # fmt: skip
  result <- sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 20) |>
    add_stage(label = "Students") |>
      cluster_by(id) |>
      draw(n = 5) |>
    execute(frame, seed = 42)

  expect_true(".weight_1" %in% names(result))
  expect_true(".weight_2" %in% names(result))
  expect_equal(result$.weight, result$.weight_1 * result$.weight_2)
})

test_that("with cluster_by at three stages, units are selected within their parents", {
  # Region (4) -> School (25 per region) -> Student (10 per school)
  set.seed(99)
  frame <- data.frame(
    region = rep(c("N", "S", "E", "W"), each = 250),
    school_id = rep(1:100, each = 10),
    student_id = 1:1000,
    score = rnorm(1000)
  )

  # fmt: skip
  result <- sampling_design() |>
    add_stage(label = "Regions") |>
      cluster_by(region) |>
      draw(n = 2) |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 3) |>
    add_stage(label = "Students") |>
      draw(n = 4) |>
    execute(frame, seed = 42)

  # 2 regions * 3 schools * 4 students.
  expect_equal(nrow(result), 24)
  expect_equal(length(unique(result$region)), 2)
  expect_equal(length(unique(result$school_id)), 6)

  expect_true(all(table(result$school_id) == 4))

  schools_per_region <- tapply(
    result$school_id,
    result$region,
    function(x) length(unique(x))
  )
  expect_true(all(schools_per_region == 3))

  expect_equal(
    result$.weight,
    result$.weight_1 * result$.weight_2 * result$.weight_3
  )
})

three_stage_design <- function() {
  # fmt: skip
  sampling_design() |>
    add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 5) |>
    add_stage(label = "Classes") |>
      cluster_by(class_id) |>
      draw(n = 3) |>
    add_stage(label = "Students") |>
      draw(n = 2)
}

three_stage_frame <- function() {
  data.frame(
    school_id = rep(1:10, each = 20),
    class_id = rep(1:40, each = 5),
    student_id = 1:200,
    score = rnorm(200)
  )
}

test_that("execute(design) with stages = 2 errors (must start at 1)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 2, seed = 1),
    "must start at stage 1",
    class = "samplyr_error_stage_selector"
  )
})

test_that("execute(design) with stages = c(2, 3) errors (must start at 1)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = c(2, 3), seed = 1),
    "must start at stage 1",
    class = "samplyr_error_stage_selector"
  )
})

test_that("execute(design) with stages = 3 errors (must start at 1)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 3, seed = 1),
    "must start at stage 1",
    class = "samplyr_error_stage_selector"
  )
})

test_that("stages = c(1, 3) is rejected because stages must be consecutive", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = c(1, 3), seed = 1),
    "must be consecutive stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("stages = 1 executes the first of three stages", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, stages = 1, seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), 1L)
})

test_that("stages = c(1, 2) executes the first two stages", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, stages = c(1, 2), seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), c(1L, 2L))
})

test_that("stages = NULL executes every stage", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), 1:3)
})

test_that("stages = 0 is rejected", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 0, seed = 1),
    "stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("stages that are not whole numbers are rejected", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 1.5, seed = 1),
    "stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("execute(design) with stages = 4 errors (exceeds n_stages)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 4, seed = 1),
    "stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("continuation with stages = 3 after stage 1 errors (skips stage 2)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)

  expect_error(
    execute(s1, frame, stages = 3, seed = 2),
    "must continue from stage 2",
    class = "samplyr_error_stage_selector"
  )
})

test_that("continuation with stages = c(2, 3) after stages c(1, 2) errors (already done)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s12 <- execute(design, frame, stages = c(1, 2), seed = 42)

  expect_error(
    execute(s12, frame, stages = c(2, 3), seed = 2),
    "already executed",
    class = "samplyr_error_stage_selector"
  )
})

test_that("continuation with stages = c(2, 4) errors on out-of-bounds", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)

  expect_error(
    execute(s1, frame, stages = c(2, 4), seed = 2),
    "stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("continuation with stages = 2 after stage 1 works", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)
  s2 <- execute(s1, frame, stages = 2, seed = 2)

  expect_s3_class(s2, "tbl_sample")
  expect_equal(get_stages_executed(s2), c(1L, 2L))
})

test_that("continuation with stages = c(2, 3) after stage 1 works", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)
  s23 <- execute(s1, frame, stages = c(2, 3), seed = 2)

  expect_s3_class(s23, "tbl_sample")
  expect_equal(get_stages_executed(s23), 1:3)
})

test_that("continuation with stages = 2:3 picks up the remaining stages", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)
  s_rest <- execute(s1, frame, stages = 2:3, seed = 2)

  expect_s3_class(s_rest, "tbl_sample")
  expect_equal(get_stages_executed(s_rest), 1:3)
})

test_that("continuing several stages with one frame requires stages", {
  # One frame can be the next register or the full hierarchy.
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)

  expect_error(
    execute(s1, frame, seed = 2),
    class = "samplyr_error_ambiguous_continuation"
  )

  s2 <- execute(s1, frame, stages = 2, seed = 2)
  expect_s3_class(execute(s2, frame, seed = 3), "tbl_sample")
})

test_that("chained continuation 1 -> 2 -> 3 works", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  s1 <- execute(design, frame, stages = 1, seed = 42)
  s2 <- execute(s1, frame, stages = 2, seed = 2)
  s3 <- execute(s2, frame, stages = 3, seed = 3)

  expect_s3_class(s3, "tbl_sample")
  expect_equal(get_stages_executed(s3), 1:3)
})

test_that("execute(design) with stages = c(2, 1) is sorted to c(1, 2) and works", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, stages = c(2, 1), seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), c(1L, 2L))
})

test_that("stage 2 requires a parent identifier from stage 1", {
  frame <- data.frame(id = 1:100)

  # fmt: skip
  design <- sampling_design() |>
    draw(n = 50) |>
    add_stage() |>
      draw(n = 10)

  # No stage has cluster_by(), so stage 2 has no parent unit to sample within.
  expect_error(
    execute(design, frame, seed = 123),
    class = "samplyr_error_stage_parent_id"
  )
})

test_that("a stage with replacement above a clustered stage does not duplicate rows across draws", {
  frame <- data.frame(
    district = rep(1:3, each = 6),
    ea = rep(1:6, each = 3),
    unit = 1:18
  )

  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(district) |>
      draw(n = 4, method = "srswr") |>
    add_stage() |>
      cluster_by(ea) |>
      draw(n = 1)

  result <- execute(design, frame, seed = 1)

  # 4 draws, 1 EA per draw, 3 units per EA.
  expect_equal(nrow(result), 12L)

  draw_counts <- table(result$.draw_1)
  expect_true(all(draw_counts == 3L))

  expect_equal(sum(result$.weight), 18)
})

test_that("two phases of simple random sampling: the weights multiply", {
  frame <- data.frame(id = 1:1000, x = rnorm(1000))

  phase1 <- sampling_design() |>
    draw(n = 200) |>
    execute(frame, seed = 42)

  expect_equal(nrow(phase1), 200)
  expect_equal(unique(phase1$.weight), 5) # 1000/200

  phase2 <- sampling_design() |>
    draw(n = 50) |>
    execute(phase1, seed = 123)

  expect_s3_class(phase2, "tbl_sample")
  expect_equal(nrow(phase2), 50)

  # w1 * w2 = (1000/200) * (200/50) = 5 * 4 = 20
  expect_equal(unique(phase2$.weight), 20)
  expect_equal(sum(phase2$.weight), 1000)
})

test_that("stratified phase 1, then SRS phase 2: unequal phase-1 weights multiply", {
  frame <- data.frame(
    id = 1:200,
    region = c(rep("A", 80), rep("B", 120)),
    x = rnorm(200)
  )

  phase1 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  w_A <- unique(phase1$.weight[phase1$region == "A"])
  w_B <- unique(phase1$.weight[phase1$region == "B"])
  expect_equal(w_A, 4)
  expect_equal(w_B, 6)

  phase2 <- sampling_design() |>
    draw(n = 10) |>
    execute(phase1, seed = 123)

  expect_equal(nrow(phase2), 10)

  # Phase 2 SRS weight = 40/10 = 4
  for (i in seq_len(nrow(phase2))) {
    expected_w <- ifelse(phase2$region[i] == "A", 4 * 4, 6 * 4)
    expect_equal(phase2$.weight[i], expected_w)
  }

  # The phase 2 total is random. Its mean over draws is the phase 1 total.
  expect_equal(sum(phase1$.weight), 200)
})

test_that("SRS phase 1, then stratified phase 2", {
  frame <- data.frame(
    id = 1:500,
    region = rep(c("A", "B"), each = 250),
    x = rnorm(500)
  )

  phase1 <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  phase2 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10) |>
    execute(phase1, seed = 123)

  expect_equal(nrow(phase2), 20)

  # Phase 1 weight is 500/100 = 5.
  expect_true(all(phase2$.weight >= 5))
  expect_equal(phase2$.weight, phase2$.weight_1 * 5)
})

test_that("phase 1, then a two-stage phase 2: the weights multiply over three levels", {
  frame <- data.frame(
    cluster_id = rep(1:20, each = 50),
    id = 1:1000,
    x = rnorm(1000)
  )

  phase1 <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(nrow(phase1), 500)
  phase1_weight <- unique(phase1$.weight)
  expect_equal(phase1_weight, 2) # 20/10

  # fmt: skip
  phase2 <- sampling_design() |>
    add_stage(label = "Clusters") |>
      cluster_by(cluster_id) |>
      draw(n = 5) |>
    add_stage(label = "Units") |>
      draw(n = 3) |>
    execute(phase1, seed = 123)

  expect_s3_class(phase2, "tbl_sample")
  expect_equal(nrow(phase2), 15)

  expect_equal(
    phase2$.weight,
    phase2$.weight_1 * phase2$.weight_2 * phase1_weight
  )
  expect_equal(sum(phase2$.weight), 1000)
})

test_that("clustered phase 1, then phase 2: unequal cluster weights multiply", {
  frame <- data.frame(
    cluster_id = rep(1:50, each = 20),
    id = 1:1000,
    x = rnorm(1000)
  )

  phase1 <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(unique(phase1$.weight), 5) # 50/10

  phase2 <- sampling_design() |>
    draw(n = 50) |>
    execute(phase1, seed = 123)

  expect_equal(nrow(phase2), 50)
  expect_equal(unique(phase2$.weight), 20) # 5 * (200/50)
  expect_equal(sum(phase2$.weight), 1000)
})

test_that("a phase-1 sample with a column added by dplyr::mutate() is accepted as a phase-2 frame", {
  frame <- data.frame(id = 1:200, x = rnorm(200))

  phase1 <- sampling_design() |>
    draw(n = 50) |>
    execute(frame, seed = 42)

  phase1_updated <- phase1 |>
    dplyr::mutate(screening_score = rnorm(50))

  expect_s3_class(phase1_updated, "tbl_sample")

  phase2 <- sampling_design() |>
    draw(n = 20) |>
    execute(phase1_updated, seed = 123)

  expect_s3_class(phase2, "tbl_sample")
  expect_equal(nrow(phase2), 20)
  expect_true("screening_score" %in% names(phase2))

  # 200/50 = 4, 50/20 = 2.5, compound = 10
  expect_equal(unique(phase2$.weight), 10)
})

test_that("the generated columns of phase 1 and phase 2 have distinct names", {
  frame <- data.frame(id = 1:200, x = rnorm(200))

  phase1 <- sampling_design() |>
    draw(n = 50) |>
    execute(frame, seed = 42)

  expect_true(".weight_1" %in% names(phase1))
  expect_true(".fpc_1" %in% names(phase1))

  phase2 <- sampling_design() |>
    draw(n = 20) |>
    execute(phase1, seed = 123)

  # No suffixed duplicates such as .weight_1.x / .weight_1.y.
  expect_equal(sum(grepl("^\\.weight_1", names(phase2))), 1)
  expect_equal(sum(grepl("^\\.fpc_1", names(phase2))), 1)
})

test_that("a phase-1 sample without its class is rejected until its sampling data are removed", {
  frame <- data.frame(id = 1:200, x = rnorm(200))

  phase1 <- sampling_design() |>
    draw(n = 50) |>
    execute(frame, seed = 42)

  phase1_plain <- as.data.frame(phase1)
  expect_false(is_tbl_sample(phase1_plain))

  phase2_design <- sampling_design() |> draw(n = 20)
  expect_error(
    execute(phase2_design, phase1_plain, seed = 123),
    class = "samplyr_error_stripped_sample_frame"
  )

  # Without sampling attributes and generated columns, the frame is ordinary.
  ordinary_frame <- phase1_plain
  attr(ordinary_frame, "design") <- NULL
  attr(ordinary_frame, "stages_executed") <- NULL
  attr(ordinary_frame, "seed") <- NULL
  attr(ordinary_frame, "metadata") <- NULL
  internal <- samplyr:::samplyr_internal_cols(ordinary_frame)
  ordinary_frame[internal] <- NULL

  phase2 <- execute(phase2_design, ordinary_frame, seed = 123)

  # No phase-1 weight, only the phase-2 weight 50/20.
  expect_equal(unique(phase2$.weight), 2.5)
})

test_that("the previous phase is recorded in the metadata of phase 2", {
  frame <- data.frame(id = 1:200, x = rnorm(200))

  phase1 <- sampling_design() |>
    draw(n = 50) |>
    execute(frame, seed = 42)

  phase2 <- sampling_design() |>
    draw(n = 20) |>
    execute(phase1, seed = 123)

  meta <- attr(phase2, "metadata")
  expect_false(is.null(meta$prev_phase))
  expect_true(is_sampling_design(meta$prev_phase$design))
})

test_that("with a plain data frame as frame, execute() does not start a new phase", {
  frame <- data.frame(id = 1:100, x = rnorm(100))

  result <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  expect_null(attr(result, "metadata")$prev_phase)
})

## Seeds reused across linked calls

test_that("linked random draws cannot reuse the preceding seed", {
  areas <- data.frame(area = 1:2)
  listing <- data.frame(
    area = rep(1:2, each = 2),
    household = rep(1:2, 2),
    y = c(1, 100, 100, 1)
  )
  # fmt: skip
  linked <- sampling_design() |>
    add_stage(label = "Areas") |>
      cluster_by(area) |>
      draw(n = 1, method = "systematic") |>
    add_stage(label = "Households") |>
      draw(n = 1, method = "systematic")
  # Oracle: enumeration. With systematic selection, each start gives one of
  # two units, so distinct seeds give all four households.
  pick <- function(seed1, seed2) {
    first <- execute(linked, areas, stages = 1, seed = seed1)
    s <- execute(first, listing, seed = seed2)
    paste(s$area, s$household)
  }
  distinct <- vapply(1:40, function(s) pick(s, s + 1000L), "")
  expect_setequal(unique(distinct), c("1 1", "1 2", "2 1", "2 2"))

  first <- execute(linked, areas, stages = 1, seed = 3)
  expect_error(
    execute(first, listing, seed = 3),
    "Seed 3 was used by an earlier call of this sample",
    fixed = TRUE,
    class = "samplyr_error_stage_seed_reused"
  )
  expect_no_condition(execute(first, listing, seed = 4))
  # A new phase drawn from a sample with that sample's seed.
  phase1 <- execute(sampling_design() |> draw(n = 3), listing, seed = 9)
  expect_error(
    execute(sampling_design() |> draw(n = 2), phase1, seed = 9),
    class = "samplyr_error_stage_seed_reused"
  )
  # A census drawn without random numbers and a PRN draw are exempt from the
  # seed-reuse check.
  bernoulli_census <- sampling_design() |> draw(frac = 1, method = "bernoulli")
  expect_no_condition(execute(bernoulli_census, phase1, seed = 9))
  census <- execute(bernoulli_census, listing, seed = 9)
  expect_no_condition(
    execute(sampling_design() |> draw(n = 2), census, seed = 9)
  )
  numbered <- transform(listing, u = c(.1, .6, .3, .8))
  # fmt: skip
  on_prn <- sampling_design() |>
    add_stage(label = "Areas") |>
      cluster_by(area) |>
      draw(n = 1, method = "systematic") |>
    add_stage(label = "Households") |>
      draw(n = 1, prn = u)
  expect_no_condition(execute(
    execute(on_prn, areas, stages = 1, seed = 3),
    numbered,
    seed = 3
  ))
  unseeded <- execute(linked, areas, stages = 1)
  expect_no_condition(execute(unseeded, listing))
  # The replicate seeds are drawn from the same seed in both calls.
  replicated <- execute(linked, areas, stages = 1, seed = 3, reps = 3)
  expect_error(
    execute(replicated, listing, seed = 3),
    class = "samplyr_error_stage_seed_reused"
  )
})

test_that("the seed-reuse check includes earlier linked draws", {
  areas <- data.frame(ea = 1:2)
  segments <- data.frame(ea = 1:2, segment = 1L)
  listing <- data.frame(
    ea = rep(1:2, each = 2),
    segment = 1L,
    hh = rep(1:2, 2),
    y = c(1, 100, 100, 1)
  )
  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "Areas") |>
      cluster_by(ea) |>
      draw(n = 1, method = "systematic") |>
    add_stage(label = "Segments") |>
      cluster_by(segment) |>
      draw(frac = 1) |>
    add_stage(label = "Households") |>
      draw(n = 1, method = "systematic")
  # Oracle: enumeration. Distinct starts give the totals 4 and 400, whose
  # mean is the population total 202.
  total <- function(seed, last) {
    first <- execute(design, areas, stages = 1, seed = seed)
    second <- execute(first, segments, stages = 2, seed = seed + 1L)
    third <- execute(second, listing, seed = last)
    sum(third$y * third$.weight)
  }
  expect_setequal(
    unique(vapply(1:12, function(s) total(s, s + 7L), 0)),
    c(4, 400)
  )

  first <- execute(design, areas, stages = 1, seed = 1)
  second <- execute(first, segments, stages = 2, seed = 2)
  expect_error(
    execute(second, listing, seed = 1),
    class = "samplyr_error_stage_seed_reused"
  )
  expect_no_condition(execute(second, listing, seed = 8))
  # All segments are selected in the middle call, but the SRS census orders
  # its rows from the random number stream, so the middle call counts.
  expect_error(
    execute(first, segments, stages = 2, seed = 1),
    class = "samplyr_error_stage_seed_reused"
  )

  # An earlier phase's first call counts too.
  big <- data.frame(ea = rep(1:20, each = 5), hh = 1:100)
  # fmt: skip
  two <- sampling_design() |>
    add_stage() |>
      cluster_by(ea) |>
      draw(n = 10) |>
    add_stage() |>
      draw(frac = 1)
  phase1 <- execute(execute(two, big, stages = 1, seed = 9), big, seed = 10)
  expect_error(
    execute(sampling_design() |> draw(n = 10), phase1, seed = 9),
    class = "samplyr_error_stage_seed_reused"
  )

  # The replicate seeds of a replicated call are drawn from its seed, so the
  # seed restarts the stream of another replicated call only.
  single <- execute(design, areas, stages = 1, seed = 3)
  expect_no_condition(execute(
    single,
    segments,
    stages = 2:3,
    seed = 3,
    reps = 3,
    listing
  ))
  replicated <- execute(design, areas, stages = 1, seed = 4, reps = 3)
  continued <- execute(replicated, segments, stages = 2, seed = 5)
  expect_error(
    execute(continued, listing, seed = 4),
    class = "samplyr_error_stage_seed_reused"
  )
})

test_that("the seed-reuse check counts every stage that drew random numbers", {
  # Oracle: enumeration of the four ordered pairs. A same-seed phase 2 selects
  # the position of the first hit, so the mean estimated total is 1.5, not 1.
  frame <- data.frame(id = 1:2, y = c(1, 0))
  first <- execute(
    sampling_design() |> draw(n = 2, method = "srswr"),
    frame,
    seed = 2
  )
  expect_true(all(first$.weight_1 == 1))
  expect_error(
    execute(sampling_design() |> draw(n = 1), first, seed = 2),
    class = "samplyr_error_stage_seed_reused"
  )

  # Probabilities 1, 1 and four of 0.01: with seed 1 the small units all fail,
  # so every weight is 1 but the selection used the stream.
  sizes <- data.frame(id = 1:6, size = c(100, 100, 1, 1, 1, 1))
  poisson <- execute(
    sampling_design() |> draw(n = 2.04, method = "pps_poisson", mos = size),
    sizes,
    seed = 1
  )
  expect_identical(poisson$id, 1:2)
  expect_true(all(poisson$.weight_1 == 1))
  expect_error(
    execute(sampling_design() |> draw(n = 1), poisson, seed = 1),
    class = "samplyr_error_stage_seed_reused"
  )

  # Oracle: enumeration. An SRS census returns a random permutation p, and the
  # same-seed row is unit p[p[1]], unit 1 in 4 of the 6 permutations, not 2.
  units <- data.frame(id = 1:3)
  census <- execute(sampling_design() |> draw(frac = 1), units, seed = 4)
  expect_error(
    execute(sampling_design() |> draw(n = 1), census, seed = 4),
    class = "samplyr_error_stage_seed_reused"
  )
  expect_identical(
    attr(census, "metadata")$stream_stages,
    1L
  )
  expect_identical(
    attr(
      execute(
        sampling_design() |> draw(frac = 1, method = "bernoulli"),
        units,
        seed = 4
      ),
      "metadata"
    )$stream_stages,
    integer(0)
  )
})

test_that("a sample without a record of stream use counts every stage", {
  units <- data.frame(id = 1:3)
  census <- execute(
    sampling_design() |> draw(frac = 1, method = "bernoulli"),
    units,
    seed = 4
  )
  expect_no_condition(
    execute(sampling_design() |> draw(n = 1), census, seed = 4)
  )
  attr(census, "metadata")$stream_stages <- NULL
  expect_error(
    execute(sampling_design() |> draw(n = 1), census, seed = 4),
    class = "samplyr_error_stage_seed_reused"
  )
})

test_that("a replicate filtered from a stack is checked against its own seed", {
  units <- data.frame(id = 1:2, y = c(1, 0))
  first <- sampling_design() |> draw(n = 2, method = "srswr")
  second <- sampling_design() |> draw(n = 1)
  stack <- execute(first, units, seed = 1, reps = 4)
  seeds <- attr(stack, "metadata")$replicate_seeds
  one <- dplyr::filter(stack, .replicate == 3)
  direct <- execute(first, units, seed = seeds[3])
  expect_identical(one$id, direct$id)
  # The replicate drew from seeds[3], as the direct sample did.
  for (x in list(one, direct)) {
    expect_error(
      execute(second, x, seed = seeds[3]),
      class = "samplyr_error_stage_seed_reused"
    )
  }
  expect_s3_class(execute(second, one, seed = 99), "tbl_sample")
  # The stack's seed gives the replicate seeds and selects no unit.
  expect_s3_class(execute(second, one, seed = 1), "tbl_sample")
  expect_error(
    execute(second, one, seed = 1, reps = 4),
    class = "samplyr_error_stage_seed_reused"
  )
  expect_s3_class(execute(second, one, seed = 99, reps = 4), "tbl_sample")
  expect_error(
    execute(second, stack, seed = 1),
    class = "samplyr_error_stage_seed_reused"
  )
  # A later phase of the filtered replicate still records its seed.
  later <- execute(second, one, seed = 99)
  expect_error(
    execute(second, later, seed = seeds[3]),
    class = "samplyr_error_stage_seed_reused"
  )
})

# A stack continued in one call ran each replicate with the stacked phase 1,
# and the phase 1 given again as a frame was not cut to the replicate, also
# for a single filtered replicate. Households outside the replicate's phase
# 1 were drawn, some twice, with weights of 49.5 for 16.5, and with a
# listing as frame the stack stopped on ambiguous phase keys.
test_that("a replicated second phase is continued replicate by replicate", {
  ea_size <- c(4, 6, 8, 10, 5, 7, 9, 12, 6, 8, 10, 14)
  frame <- data.frame(ea = rep(seq_along(ea_size), ea_size))
  frame$hh <- seq_len(nrow(frame))
  frame$mos <- ea_size[frame$ea]
  # fmt: skip
  phase2 <- sampling_design() |>
    add_stage() |>
      cluster_by(ea) |>
      draw(n = 3) |>
    add_stage() |>
      draw(n = 2)
  for (second in c("srswor", "bernoulli")) {
    # fmt: skip
    phase1 <- sampling_design() |>
      add_stage() |>
        cluster_by(ea) |>
        draw(n = 6, method = "pps_brewer", mos = mos) |>
      add_stage() |>
        draw(
          n = if (second == "srswor") 3,
          frac = if (second == "bernoulli") 0.5,
          method = second
        )
    p1 <- execute(phase1, frame, seed = 10, reps = 3)
    first <- execute(phase2, p1, stages = 1, seed = 20)
    for (f in list(p1, frame)) {
      stacked <- execute(first, f, seed = 30)
      seeds <- attr(stacked, "metadata")$replicate_seeds
      for (r in 1:3) {
        rows <- stacked[stacked$.replicate == r, ]
        own <- dplyr::filter(p1, .replicate == r)
        frames <- if (is_tbl_sample(f)) list(f, own) else list(f)
        for (g in frames) {
          one <- execute(
            dplyr::filter(first, .replicate == r),
            g,
            seed = seeds[r]
          )
          expect_identical(sort(rows$hh), sort(one$hh))
          expect_equal(rows$.weight[order(rows$hh)], one$.weight[order(one$hh)])
        }
        if (is_tbl_sample(f)) {
          # Phase 2 keeps 3 of the replicate's EAs and 2 of its households.
          at <- match(rows$hh, own$hh)
          expect_false(anyNA(at))
          m <- as.vector(table(own$ea)[as.character(rows$ea)])
          expect_equal(
            rows$.weight,
            own$.weight[at] * (length(unique(own$ea)) / 3) * (m / 2)
          )
        }
      }
    }
  }
})

# The record of a continuation keeps the earlier stack whole, and the check
# compared only the stack's seed. A replicate filtered after the
# continuation was accepted with the seed of its first stage, which
# restarted the systematic draw: every start gave a total of 4 for a
# population total of 202.
test_that("a replicate filtered after a continuation is checked against its seed", {
  frame <- data.frame(psu = rep(1:2, each = 2), id = 1:4, y = c(1, 100, 100, 1))
  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(psu) |>
      draw(n = 1, method = "systematic") |>
    add_stage() |>
      draw(frac = 1, method = "bernoulli")
  stack <- execute(design, frame, stages = 1, reps = 8, seed = 1)
  seeds <- attr(stack, "metadata")$replicate_seeds
  continued <- execute(stack, frame, seed = 2)
  phase <- sampling_design() |> draw(n = 1, method = "systematic")
  for (i in c(1L, 4L, 8L)) {
    early <- execute(dplyr::filter(stack, .replicate == i), frame, seed = 2)
    late <- dplyr::filter(continued, .replicate == i)
    expect_identical(late$id, early$id)
    for (x in list(early, late)) {
      expect_error(
        execute(phase, x, seed = seeds[i]),
        class = "samplyr_error_stage_seed_reused"
      )
      expect_error(
        execute(phase, x, seed = 1, reps = max(i, 2L)),
        class = "samplyr_error_stage_seed_reused"
      )
    }
    fresh <- execute(phase, late, seed = 100L + i)
    expect_identical(nrow(fresh), 1L)
  }
})

# A replicated call was compared by its seed alone, so a call that does
# not draw the replicate seed of the input was an error, and a single
# sample drawn from one of the call's replicate seeds was not checked.
test_that("a replicated call is checked through the replicate seeds it draws", {
  units <- data.frame(id = 1:20)
  first <- sampling_design() |> draw(n = 10)
  second <- sampling_design() |> draw(n = 3)
  stack <- execute(first, units, seed = 1, reps = 8)
  eighth <- dplyr::filter(stack, .replicate == 8)
  expect_s3_class(execute(second, eighth, seed = 1, reps = 2), "tbl_sample")
  expect_error(
    execute(second, eighth, seed = 1, reps = 8),
    "A replicate seed drawn from seed",
    class = "samplyr_error_stage_seed_reused"
  )
  seeds <- attr(stack, "metadata")$replicate_seeds
  single <- execute(first, units, seed = seeds[3])
  expect_s3_class(execute(second, single, seed = 1, reps = 2), "tbl_sample")
  expect_error(
    execute(second, single, seed = 1, reps = 3),
    class = "samplyr_error_stage_seed_reused"
  )
})

# The replicate index was read from the last call only. After a phase
# drawn on an extracted replicate, the first stack was compared as a whole
# stack: its replicate seed restarted the systematic draw and gave a total
# of 4 for 202. A second extraction compared the first stack at the index
# of the second.
test_that("each extracted replicate of a chain is checked at its own index", {
  frame <- data.frame(psu = rep(1:2, each = 2), id = 1:4, y = c(1, 100, 100, 1))
  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(psu) |>
      draw(n = 1, method = "systematic") |>
    add_stage() |>
      draw(frac = 1, method = "bernoulli")
  stack <- execute(design, frame, stages = 1, reps = 8, seed = 1)
  seeds <- attr(stack, "metadata")$replicate_seeds
  continued <- execute(stack, frame, seed = 2)
  census <- sampling_design() |> draw(frac = 1, method = "bernoulli")
  phase <- sampling_design() |> draw(n = 1, method = "systematic")
  for (i in c(1L, 3L, 8L)) {
    picked <- dplyr::filter(continued, .replicate == i)
    middle <- execute(census, picked, seed = 12)
    expect_identical(middle$id, picked$id)
    expect_error(
      execute(phase, middle, seed = seeds[i]),
      class = "samplyr_error_stage_seed_reused"
    )
    other <- seeds[if (i == 1L) 2L else 1L]
    expect_identical(nrow(execute(phase, middle, seed = other)), 1L)
  }
  picked <- dplyr::filter(continued, .replicate == 3)
  more <- execute(census, picked, seed = 12, reps = 4)
  twice <- dplyr::filter(more, .replicate == 2)
  reused <- vapply(
    seeds,
    function(s) {
      inherits(
        tryCatch(execute(phase, twice, seed = s), error = identity),
        "samplyr_error_stage_seed_reused"
      )
    },
    logical(1)
  )
  expect_identical(which(reused), 3L)
})

# A whole stack was compared by its seed alone. Under the default
# generator, seeds 910 and 36033 draw the same first replicate seed, so a
# continuation with 36033 restarted replicate 1 of a stack drawn with 910.
test_that("a whole stack is checked through its replicate seeds", {
  withr::local_seed(
    1L,
    .rng_kind = "Mersenne-Twister",
    .rng_sample_kind = "Rejection"
  )

  expect_identical(
    replicate_seed_values(910L, 2L)[1],
    replicate_seed_values(36033L, 2L)[1]
  )
  frame <- data.frame(psu = rep(1:2, each = 2), id = 1:4, y = c(1, 100, 100, 1))
  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(psu) |>
      draw(n = 1, method = "systematic") |>
    add_stage() |>
      draw(n = 1, method = "systematic")
  stack <- execute(design, frame, stages = 1, reps = 2, seed = 910)
  expect_error(
    execute(stack, frame, seed = 36033),
    class = "samplyr_error_stage_seed_reused"
  )
  expect_identical(nrow(execute(stack, frame, seed = 36034)), 2L)
})

test_that("an empty result is checked for a reused seed", {
  units <- execute(
    draw(sampling_design(), n = 2),
    data.frame(id = 1:4),
    seed = 1
  )
  bern <- sampling_design() |>
    draw(frac = 0.15, method = "bernoulli", on_empty = "silent")
  expect_identical(nrow(execute(bern, units, seed = 101)), 0L)
  expect_error(
    execute(bern, units, seed = 1),
    class = "samplyr_error_stage_seed_reused"
  )
  # No random number is drawn at a stage with no parent unit.
  frame <- data.frame(psu = rep(1:4, each = 2), id = 1:8)
  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(psu) |>
      draw(frac = 0.01, method = "bernoulli", on_empty = "silent") |>
    add_stage() |>
      draw(n = 1)
  stage1 <- execute(design, frame, stages = 1, seed = 3)
  expect_identical(nrow(stage1), 0L)
  stage2 <- suppressWarnings(execute(stage1, frame, seed = 3))
  expect_identical(attr(stage2, "metadata")$stream_stages, 1L)
})

## The caller's random number stream

test_that("execute() with an explicit seed leaves the caller's random number stream unchanged", {
  design <- sampling_design() |> draw(n = 5)
  frame <- data.frame(id = 1:20)

  set.seed(123)
  runif(1)
  val_control <- runif(1)

  set.seed(123)
  runif(1)

  invisible(execute(design, frame, seed = 9999))

  val_test <- runif(1)

  expect_equal(
    val_test,
    val_control,
    info = "RNG state was not restored to original stream after execute()"
  )

  if (exists(".Random.seed", envir = globalenv())) {
    rm(".Random.seed", envir = globalenv())
  }

  invisible(execute(design, frame, seed = 555))

  expect_false(
    exists(".Random.seed", envir = globalenv()),
    info = "execute() left a seed behind when none existed before"
  )
})

## Continuation frames

test_that("continued execution accepts its generated sampling columns", {
  frame <- data.frame(
    cluster_id = rep(1:10, each = 5),
    unit_id = 1:50
  )
  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "Clusters") |>
      cluster_by(cluster_id) |>
      draw(n = 3, method = "srswr") |>
    add_stage(label = "Units") |>
      draw(n = 2)

  stage1 <- execute(design, frame, stages = 1, seed = 42)
  expect_true(all(c(".weight_1", ".draw_1") %in% names(stage1)))
  expect_no_error(full <- execute(stage1, frame, seed = 43))
  expect_true(all(c(".weight_1", ".draw_1", ".weight_2") %in% names(full)))
})

test_that("a listing derived from a unit drawn twice keeps each draw's rows", {
  # fmt: skip
  design <- sampling_design() |>
    add_stage() |>
      cluster_by(ea) |>
      draw(n = 2, method = "srswr") |>
    add_stage() |>
      draw(n = 2)
  stage1 <- execute(design, data.frame(ea = 1L, hh = 5L), stages = 1, seed = 1)
  expect_identical(stage1$.draw_1, 1:2)

  per_draw <- as.data.frame(stage1)[rep(1:2, each = 5), ]
  per_draw$hh_id <- rep(1:5, 2)
  once <- data.frame(ea = 1L, hh_id = 1:5)
  from_draws <- execute(stage1, per_draw, seed = 2)
  from_once <- execute(stage1, once, seed = 2)

  expect_identical(from_draws$.fpc_2, rep(5, 4))
  expect_identical(from_draws$.weight, rep(1.25, 4))
  expect_identical(from_draws$hh_id, from_once$hh_id)
  expect_identical(from_draws$.weight, from_once$.weight)

  unknown <- per_draw
  unknown$.draw_1[1] <- 3L
  expect_error(
    execute(stage1, unknown, seed = 2),
    "has 1 draw that was not made at the previous stage",
    class = "samplyr_error_frame_draws"
  )
  expect_error(
    execute(stage1, per_draw[per_draw$.draw_1 == 1L, ], seed = 2),
    "1 draw of a listed unit has no rows",
    class = "samplyr_error_frame_draws"
  )
})

test_that("an expanded listing is accepted as a continuation frame", {
  skip_if_not_installed("tidyr")

  frame <- test_frame()
  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "School") |>
      cluster_by(school_id) |>
      draw(n = 10, method = "pps_brewer", mos = enrollment) |>
    add_stage(label = "Student") |>
      draw(n = 3, method = "srswor")

  stage1 <- execute(design, frame, stages = 1, seed = 1)

  listing <- stage1 |>
    tidyr::uncount(weights = enrollment, .id = "hh_id", .remove = FALSE)

  expect_false(is_tbl_sample(listing))
  expect_true(!is.null(attr(listing, "design")))

  expect_error(
    design |> execute(listing, seed = 2),
    class = "samplyr_error_stripped_sample_frame"
  )

  signature_only <- listing
  attr(signature_only, "design") <- NULL
  attr(signature_only, "stages_executed") <- NULL
  attr(signature_only, "seed") <- NULL
  attr(signature_only, "metadata") <- NULL
  expect_error(
    design |> execute(signature_only, seed = 2),
    "For operational multi-stage sampling",
    class = "samplyr_error_stripped_sample_frame"
  )

  # The unmodified partial sample contains the design and the stage-1 state.
  expect_no_warning(
    final <- stage1 |> execute(listing, seed = 2)
  )
  expect_s3_class(final, "tbl_sample")
  expect_equal(get_stages_executed(final), c(1L, 2L))
  expect_true(all(final$.weight > 0))

  restored <- as_tbl_sample(listing)
  expect_s3_class(restored, "tbl_sample")
  # After as_tbl_sample(), the expanded listing is marked as modified.
  expect_identical(samplyr:::sample_modifications(restored), "rows")

  # A call from the design starts a new phase, and the warning gives the
  # continuation call.
  expect_warning(
    design |> execute(restored, seed = 2),
    "continue from the unmodified partial sample",
    class = "samplyr_warning_modified_sample"
  )
})

test_that("a lone user weight column is reserved but not sample provenance", {
  frame <- data.frame(id = seq_len(20), .weight = rep(1, 20))

  expect_false(samplyr:::looks_like_stripped_tbl_sample(frame))
  expect_error(
    sampling_design() |>
      draw(n = 5) |>
      execute(frame, seed = 1),
    class = "samplyr_error_frame_reserved_names"
  )
})

test_that("a continuation and a single call give the same sample when every unit of the last stage is selected", {
  frame <- data.frame(
    unit_id = seq_len(600),
    ea_id = rep(seq_len(60), each = 10)
  )

  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "EA") |>
      cluster_by(ea_id) |>
      draw(n = 10) |>
    add_stage(label = "Units") |>
      draw(n = 9999)

  # With `n = 9999`, every unit of each stage-2 pool is selected.
  full_run <- suppressWarnings(
    execute(design, frame, seed = 202),
    classes = "samplyr_warning_census"
  )

  stage1 <- execute(design, frame, stages = 1, seed = 202)
  continued <- suppressWarnings(
    execute(stage1, frame, seed = 999),
    classes = "samplyr_warning_census"
  )

  full_norm <- full_run |>
    dplyr::arrange(unit_id) |>
    dplyr::select(unit_id, ea_id, .weight, .weight_1, .weight_2)
  continued_norm <- continued |>
    dplyr::arrange(unit_id) |>
    dplyr::select(unit_id, ea_id, .weight, .weight_1, .weight_2)

  expect_equal(full_norm$unit_id, continued_norm$unit_id)
  expect_equal(full_norm$ea_id, continued_norm$ea_id)
  expect_equal(full_norm$.weight, continued_norm$.weight)
  expect_equal(full_norm$.weight_1, continued_norm$.weight_1)
  expect_equal(full_norm$.weight_2, continued_norm$.weight_2)
})

## Weights by hand

test_that("stage-1 weights are inverse sampling fractions within strata", {
  # Equal allocation of 10 PSUs over 10 North and 30 South PSUs: 10 / 5 and
  # 30 / 5 at stage 1, then 5 / 2 within each PSU.
  frame <- data.frame(
    id = 1:200,
    psu = rep(1:40, each = 5),
    region = c(rep("North", 50), rep("South", 150))
  )
  # fmt: skip
  result <- sampling_design() |>
    add_stage() |>
      stratify_by(region, alloc = "equal") |>
      cluster_by(psu) |>
      draw(n = 10) |>
    add_stage() |>
      draw(n = 2) |>
    execute(frame, seed = 42)

  expect_identical(as.vector(table(result$region)), c(10L, 10L))
  expect_equal(result$.weight_1, ifelse(result$region == "North", 2, 6))
  expect_equal(result$.weight_2, rep(5 / 2, 20))
  expect_equal(result$.weight, result$.weight_1 * result$.weight_2)
  expect_equal(sum(result$.weight), 200)
})

test_that("a frac per EA that offsets the EA probability gives a self-weighting two-stage design", {
  # Households at frac = f / pi1 each have probability f and weight 1/f.
  sizes <- c(4, 6, 8, 10, 12, 5, 7, 9, 11, 8)
  frame <- data.frame(
    ea = rep(seq_along(sizes), sizes),
    hh_count = rep(sizes, sizes)
  )
  m <- 4
  b <- 2
  f <- b * m / sum(sizes)
  rates <- data.frame(
    ea = seq_along(sizes),
    frac = f / sondage::inclusion_prob(sizes, m)
  )

  # fmt: skip
  design <- sampling_design() |>
    add_stage(label = "EA") |>
      cluster_by(ea) |>
      draw(n = m, method = "pps_systematic", mos = hh_count) |>
    add_stage(label = "HH") |>
      stratify_by(ea) |>
      draw(frac = rates, round = "nearest")

  smpl <- execute(design, frame, seed = 7)

  expect_equal(nrow(smpl), m * b)
  expect_true(all(table(smpl$ea) == b))
  expect_equal(smpl$.weight, rep(1 / f, m * b))
})

test_that("in a phase continued after its first stage, each row has its phase-1 weight", {
  # In phase 1, households of group B have weight 2.5 and of group A 1.
  frame <- expand.grid(ea = 1:10, hh = 1:10)
  frame$grp <- ifelse(frame$hh <= 5, "A", "B")
  frame$id <- seq_len(nrow(frame))
  phase1 <- sampling_design() |>
    stratify_by(grp) |>
    draw(n = c(A = 50, B = 20)) |>
    execute(frame, seed = 1)
  # fmt: skip
  design <- sampling_design() |>
    add_stage("ea") |>
      cluster_by(ea) |>
      draw(n = 4) |>
    add_stage("hh") |>
      draw(n = 3)
  # Weights by hand: 10 / 4 EAs, then 3 of the EA's phase-1 households, times
  # the household's phase-1 weight.
  by_hand <- function(sample) {
    listed <- table(phase1$ea)[as.character(sample$ea)]
    10 / 4 * as.vector(listed) / 3 * ifelse(sample$grp == "B", 2.5, 1)
  }
  at_once <- execute(design, phase1, seed = 7)
  staged <- execute(
    execute(design, phase1, stages = 1, seed = 7),
    phase1,
    seed = 8
  )
  expect_true(any(staged$grp == "B") && any(staged$grp == "A"))
  expect_equal(at_once$.weight, by_hand(at_once), tolerance = 1e-12)
  expect_equal(staged$.weight, by_hand(staged), tolerance = 1e-12)
})
