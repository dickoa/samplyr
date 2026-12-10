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

test_that("execute() produces a tbl_sample", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_s3_class(result, "tbl_sample")
  expect_true(is_tbl_sample(result))
})

test_that("execute() samples correct number of units", {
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

test_that("execute() keeps .sample_id unique for clustered outputs", {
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

test_that("partial clustered execution keeps .sample_id unique after expansion", {
  frame <- data.frame(
    psu = rep(1:4, each = 3),
    ssu = 1:12
  )

  design <- sampling_design() |>
    add_stage("PSU") |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage("SSU") |>
    draw(n = 1)

  stage1 <- execute(design, frame, stages = 1, seed = 1)

  expect_equal(length(unique(stage1$.sample_id)), nrow(stage1))
})

test_that("execute() weights sum to population", {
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
    "data frame",
    class = "samplyr_error_frame_count"
  )
})

test_that("execute() validates incomplete design", {
  d <- sampling_design() |>
    stratify_by(region)

  frame <- test_frame()

  expect_error(
    execute(d, frame, seed = 42),
    "missing.*draw",
    class = "samplyr_error_stage_incomplete"
  )
})

test_that("execute() validates required variables", {
  frame <- data.frame(id = 1:100, x = rnorm(100))

  # A missing column is caught before sampling starts.
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 10) |>
      execute(frame, seed = 42),
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("execute() with stratification samples from all strata", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 25) |>
    execute(frame, seed = 42)

  expect_equal(length(unique(result$region)), 4)

  counts <- table(result$region)
  expect_true(all(counts == 25))
})

test_that("execute() with proportional allocation", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 200) |>
    execute(frame, seed = 42)

  # Each region is 25% of the population, so ~50 of 200.
  counts <- table(result$region)
  expect_true(all(counts >= 45 & counts <= 55))
})

test_that("execute() with seed is reproducible", {
  frame <- test_frame()
  design <- sampling_design() |> draw(n = 100)

  result1 <- execute(design, frame, seed = 42)
  result2 <- execute(design, frame, seed = 42)

  expect_equal(result1$id, result2$id)
})

test_that("execute() validates seed is a single integer", {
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

test_that("execute() without seed gives different results", {
  frame <- test_frame()
  design <- sampling_design() |> draw(n = 100)

  result1 <- execute(design, frame)
  result2 <- execute(design, frame)

  expect_false(identical(result1$id, result2$id))
})

test_that("execute() with frac samples correct proportion", {
  frame <- test_frame()
  N <- nrow(frame)

  result <- sampling_design() |>
    draw(frac = 0.1) |>
    execute(frame, seed = 42)

  n_expected <- ceiling(N * 0.1)
  expect_equal(nrow(result), n_expected)
})

test_that("execute() with cluster_by samples clusters", {
  frame <- test_frame()

  result <- sampling_design() |>
    cluster_by(school_id) |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  n_schools <- length(unique(result$school_id))
  expect_equal(n_schools, 20)

  # Each school keeps all 10 students.
  school_counts <- table(result$school_id)
  expect_true(all(school_counts == 10))
})

test_that("execute() stores design in result", {
  frame <- test_frame()
  design <- sampling_design(title = "Test Survey") |>
    draw(n = 100)

  result <- execute(design, frame, seed = 42)

  stored_design <- get_design(result)
  expect_equal(stored_design$title, "Test Survey")
})

test_that("execute() with stages parameter", {
  frame <- test_frame()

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

test_that("sample can continue to next stage", {
  frame <- test_frame()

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

test_that("execute() with round='down' ensures minimum of 1 per stratum", {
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

test_that("single-stage tracks per-stage weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    draw(n = 100) |>
    execute(frame, seed = 42)

  expect_true(".weight_1" %in% names(result))

  expect_equal(result$.weight_1, result$.weight)
})

test_that("multi-stage compound weight = product of stage weights", {
  frame <- test_frame()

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

test_that("multi-stage with separate execution maintains weight compounding", {
  frame <- test_frame()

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

test_that("stratified sampling tracks stage weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 200) |>
    execute(frame, seed = 42)

  expect_true(all(result$.weight > 0))

  expect_true(".weight_1" %in% names(result))
})

test_that("cluster sampling tracks stage weight", {
  frame <- test_frame()

  result <- sampling_design() |>
    cluster_by(school_id) |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  expect_true(all(result$.weight > 0))

  expect_true(".weight_1" %in% names(result))
})

test_that("two-stage with cluster_by at both stages samples within groups", {
  frame <- test_frame()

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

test_that("two-stage cluster_by at both stages matches omitting cluster_by at stage 2", {
  frame <- test_frame()

  result_with <- sampling_design() |>
    add_stage(label = "Schools") |>
    cluster_by(school_id) |>
    draw(n = 10) |>
    add_stage(label = "Students") |>
    cluster_by(id) |>
    draw(n = 3) |>
    execute(frame, seed = 42)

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

test_that("two-stage cluster_by at both stages has correct compound weights", {
  frame <- test_frame()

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

test_that("three-stage with cluster_by at all stages samples correctly", {
  # Region (4) -> School (25 per region) -> Student (10 per school)
  set.seed(99)
  frame <- data.frame(
    region = rep(c("N", "S", "E", "W"), each = 250),
    school_id = rep(1:100, each = 10),
    student_id = 1:1000,
    score = rnorm(1000)
  )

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

test_that("execute(design) with stages = c(1, 3) errors (gap)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = c(1, 3), seed = 1),
    "contiguous",
    class = "samplyr_error_stage_selector"
  )
})

test_that("execute(design) with stages = 1 works (partial)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, stages = 1, seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), 1L)
})

test_that("execute(design) with stages = c(1, 2) works (partial contiguous)", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, stages = c(1, 2), seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), c(1L, 2L))
})

test_that("execute(design) with stages = NULL runs all stages", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  result <- execute(design, frame, seed = 42)
  expect_s3_class(result, "tbl_sample")
  expect_equal(get_stages_executed(result), 1:3)
})

test_that("execute(design) with stages = 0 errors", {
  design <- three_stage_design()
  frame <- three_stage_frame()

  expect_error(
    execute(design, frame, stages = 0, seed = 1),
    "stages",
    class = "samplyr_error_stage_selector"
  )
})

test_that("execute(design) with non-integer stages errors", {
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

test_that("continuation with one frame and several stages left is refused", {
  # One frame cannot say whether it is the next register or the full hierarchy.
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

test_that("a design with no linkable stages is refused before sampling", {
  frame <- data.frame(id = 1:100)

  design <- sampling_design() |>
    draw(n = 50) |>
    add_stage() |>
    draw(n = 10)

  # Neither stage names a unit, so stage 2 has nothing to sample within.
  expect_error(
    execute(design, frame, seed = 123),
    class = "samplyr_error_stage_parent_id"
  )
})

test_that("WR parent + clustered final stage does not cross-duplicate rows", {
  frame <- data.frame(
    district = rep(1:3, each = 6),
    ea = rep(1:6, each = 3),
    unit = 1:18
  )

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

test_that("two-phase SRS -> SRS: weights compound correctly", {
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

test_that("stratified phase 1 -> SRS phase 2: heterogeneous weights compound", {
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

test_that("phase 1 -> stratified phase 2", {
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

test_that("phase 1 -> multi-stage phase 2: three-level compounding", {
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

test_that("clustered phase 1 -> phase 2: heterogeneous cluster weights compound", {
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

test_that("dplyr mutations on phase 1 preserve tbl_sample class for phase 2", {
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

test_that("internal columns from phase 1 do not collide with phase 2", {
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

test_that("dropping the sample class does not silently disable provenance", {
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

  # An explicit opt-out removes both provenance attributes and sample columns.
  ordinary_frame <- phase1_plain
  attr(ordinary_frame, "design") <- NULL
  attr(ordinary_frame, "stages_executed") <- NULL
  attr(ordinary_frame, "seed") <- NULL
  attr(ordinary_frame, "metadata") <- NULL
  internal <- samplyr:::samplyr_internal_cols(ordinary_frame)
  ordinary_frame[internal] <- NULL

  phase2 <- execute(phase2_design, ordinary_frame, seed = 123)

  # No compounding, just the phase 2 weight 50/20.
  expect_equal(unique(phase2$.weight), 2.5)
})

test_that("phase 2 metadata records previous phase info", {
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

test_that("plain data frame as frame does not trigger multiphase", {
  frame <- data.frame(id = 1:100, x = rnorm(100))

  result <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  expect_null(attr(result, "metadata")$prev_phase)
})

## Seeds reused across linked calls

test_that("a linked call restarting the recorded seed is refused", {
  areas <- data.frame(area = 1:2)
  listing <- data.frame(
    area = rep(1:2, each = 2),
    household = rep(1:2, 2),
    y = c(1, 100, 100, 1)
  )
  linked <- sampling_design() |>
    add_stage(label = "Areas") |>
    cluster_by(area) |>
    draw(n = 1, method = "systematic") |>
    add_stage(label = "Households") |>
    draw(n = 1, method = "systematic")
  # Oracle: enumeration (rung 2). Each systematic start picks one of two
  # units, so distinct seeds reach all four households.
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
    "Seed 3 is the seed an earlier linked call recorded",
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
  # Stages that read no stream, in either call: take-all, permanent
  # random numbers.
  expect_no_condition(
    execute(sampling_design() |> draw(frac = 1), phase1, seed = 9)
  )
  census <- execute(sampling_design() |> draw(frac = 1), listing, seed = 9)
  expect_no_condition(
    execute(sampling_design() |> draw(n = 2), census, seed = 9)
  )
  numbered <- transform(listing, u = c(.1, .6, .3, .8))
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
  # Replicates draw their seeds from the same seed in both calls.
  replicated <- execute(linked, areas, stages = 1, seed = 3, reps = 3)
  expect_error(
    execute(replicated, listing, seed = 3),
    class = "samplyr_error_stage_seed_reused"
  )
})

test_that("a call restarting the seed of any earlier linked call is refused", {
  areas <- data.frame(ea = 1:2)
  segments <- data.frame(ea = 1:2, segment = 1L)
  listing <- data.frame(
    ea = rep(1:2, each = 2),
    segment = 1L,
    hh = rep(1:2, 2),
    y = c(1, 100, 100, 1)
  )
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
  # The middle call takes every segment, so reusing its seed restarts no draw.
  middle <- execute(first, segments, stages = 2, seed = 1)
  expect_no_condition(execute(middle, listing, seed = 8))

  # An earlier phase's first call counts too.
  big <- data.frame(ea = rep(1:20, each = 5), hh = 1:100)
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

  # A replicated call draws its replicate seeds from its seed, so it
  # restarts only another replicated call.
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

## The caller's random number stream

test_that("execute() leaves the caller's random number stream as it found it", {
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
    "names 1 draw the previous stage did not make",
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

  # The clean partial sample supplies the design and the stage-1 state.
  expect_no_warning(
    final <- stage1 |> execute(listing, seed = 2)
  )
  expect_s3_class(final, "tbl_sample")
  expect_equal(get_stages_executed(final), c(1L, 2L))
  expect_true(all(final$.weight > 0))

  restored <- as_tbl_sample(listing)
  expect_s3_class(restored, "tbl_sample")
  # Restored, the expanded listing does not match its executed realization.
  expect_identical(samplyr:::sample_modifications(restored), "rows")

  # Starting again from the design is a new phase, so the continuation is named.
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

test_that("continuation matches single-run when downstream stage is deterministic", {
  frame <- data.frame(
    unit_id = seq_len(600),
    ea_id = rep(seq_len(60), each = 10)
  )

  design <- sampling_design() |>
    add_stage(label = "EA") |>
    cluster_by(ea_id) |>
    draw(n = 10) |>
    add_stage(label = "Units") |>
    draw(n = 9999)

  # `n = 9999` is the take-everything idiom, so every stage-2 pool caps.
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

test_that("a stratified clustered first stage weighs each stratum by its own take", {
  # Equal allocation of 10 PSUs over 10 North and 30 South PSUs: 10 / 5 and
  # 30 / 5 at stage 1, then 5 / 2 within each PSU.
  frame <- data.frame(
    id = 1:200,
    psu = rep(1:40, each = 5),
    region = c(rep("North", 50), rep("South", 150))
  )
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

test_that("per-EA frac compensation yields a self-weighting two-stage design", {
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

test_that("a phase continued after its first stage keeps each row's phase-1 weight", {
  # Phase 1 weights households of group B 2.5 and group A 1 within every EA.
  frame <- expand.grid(ea = 1:10, hh = 1:10)
  frame$grp <- ifelse(frame$hh <= 5, "A", "B")
  frame$id <- seq_len(nrow(frame))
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
