test_that("execute restores RNG state correctly", {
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

test_that("execute() does not pollute global RNG state", {
  frame <- data.frame(id = 1:100)

  set.seed(123)
  rnorm(5)

  state_before <- .Random.seed

  sample <- sampling_design() |>
    draw(n = 10) |>
    execute(frame, seed = 999)

  state_after <- .Random.seed

  expect_identical(state_before, state_after)
})

test_that("execute() without seed does not affect reproducibility", {
  frame <- data.frame(id = 1:100)
  design <- sampling_design() |> draw(n = 10)

  result1 <- execute(design, frame)
  result2 <- execute(design, frame)

  expect_false(identical(result1$id, result2$id))
})

test_that("execute() with same seed is reproducible", {
  frame <- data.frame(id = 1:100)
  design <- sampling_design() |> draw(n = 10)

  result1 <- execute(design, frame, seed = 42)
  result2 <- execute(design, frame, seed = 42)

  expect_identical(result1$id, result2$id)
})

test_that("execute() with different seeds gives different results", {
  frame <- data.frame(id = 1:100)
  design <- sampling_design() |> draw(n = 10)

  result1 <- execute(design, frame, seed = 42)
  result2 <- execute(design, frame, seed = 43)

  expect_false(identical(result1$id, result2$id))
})

test_that("stratified sampling handles single-unit strata", {
  frame <- data.frame(
    id = 1:10,
    region = c("A", rep("B", 9))
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 1) |>
    execute(frame, seed = 42)

  expect_equal(sum(result$region == "A"), 1)
  expect_equal(sum(result$region == "B"), 1)
})

test_that("proportional allocation refuses to silently exclude a tiny stratum", {
  frame <- data.frame(id = 1:101, region = c("A", rep("B", 100)))
  design <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 10)
  expect_error(
    execute(design, frame, seed = 42),
    class = "samplyr_error_zero_allocation"
  )
})

test_that("proportional allocation respects min_n for tiny strata", {
  frame <- data.frame(
    id = 1:101,
    region = c("A", rep("B", 100))
  )

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 10, min_n = 1) |>
    execute(frame, seed = 42)

  expect_true(sum(result$region == "A") >= 1)
})

test_that("neyman allocation with zero-variance stratum and min_n", {
  frame <- data.frame(
    id = 1:101,
    region = c("A", rep("B", 100)),
    value = c(100, rnorm(100, 50, 10))
  )

  variance_df <- data.frame(
    region = c("A", "B"),
    var = c(0, 100)
  )

  result <- sampling_design() |>
    stratify_by(region, alloc = "neyman", variance = variance_df) |>
    draw(n = 10, min_n = 1) |>
    execute(frame, seed = 42)

  expect_true(sum(result$region == "A") >= 1)
  expect_equal(nrow(result), 10)
})

test_that("sample size capped at stratum population with warning", {
  frame <- data.frame(
    id = 1:15,
    region = c(rep("A", 5), rep("B", 10))
  )

  # Request 10 per stratum, but A only has 5
  expect_warning(
    result <- sampling_design() |>
      stratify_by(region) |>
      draw(n = 10) |>
      execute(frame, seed = 42),
    # Both strata are taken whole, so the stage exhausts the frame.
    class = "samplyr_warning_census"
  )

  expect_equal(sum(result$region == "A"), 5)
  expect_equal(sum(result$region == "B"), 10)
})

test_that("unstratified n > N warns and caps", {
  frame <- data.frame(id = 1:10)

  expect_warning(
    result <- sampling_design() |>
      draw(n = 20) |>
      execute(frame, seed = 42),
    class = "samplyr_warning_census"
  )

  expect_equal(nrow(result), 10)
  expect_equal(unique(result$.weight), 1)
})

test_that("no capping warning when n <= N", {
  frame <- data.frame(id = 1:100)

  expect_no_warning(
    result <- sampling_design() |>
      draw(n = 50) |>
      execute(frame, seed = 42)
  )

  expect_equal(nrow(result), 50)
})

test_that("stratified capping warning reports correct totals", {
  frame <- data.frame(
    id = 1:30,
    region = c(rep("A", 5), rep("B", 10), rep("C", 15))
  )

  # A is capped at 5, so 25 of the requested 30.
  expect_warning(
    result <- sampling_design() |>
      stratify_by(region) |>
      draw(n = 10) |>
      execute(frame, seed = 42),
    "Requested 30 units, selected 25"
  )

  expect_equal(nrow(result), 25)
})

test_that("no capping warning for WR methods even when n > N", {
  frame <- data.frame(id = 1:10)

  expect_no_warning(
    result <- sampling_design() |>
      draw(n = 20, method = "srswr") |>
      execute(frame, seed = 42)
  )

  expect_equal(nrow(result), 20)
})

test_that("very small frac gives at least 1 unit", {
  frame <- data.frame(id = 1:100)

  # 0.001 * 100 = 0.1 still rounds to at least 1.
  result <- sampling_design() |>
    draw(frac = 0.001) |>
    execute(frame, seed = 42)

  expect_true(nrow(result) >= 1)
})

test_that("frac rounding with round='up'", {
  frame <- data.frame(id = 1:100)

  # 0.025 * 100 = 2.5, ceiling 3.
  result <- sampling_design() |>
    draw(frac = 0.025, round = "up") |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 3)
})

test_that("frac rounding with round='down'", {
  frame <- data.frame(id = 1:100)

  # 0.025 * 100 = 2.5, floor 2.
  result <- sampling_design() |>
    draw(frac = 0.025, round = "down") |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 2)
})

test_that("stratified frac with tiny strata", {
  frame <- data.frame(
    id = 1:110,
    region = c(rep("Tiny", 5), rep("Large", 105))
  )

  # Tiny gets 0.5 and Large 10.5 before rounding up.
  result <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = 0.1, round = "up") |>
    execute(frame, seed = 42)

  expect_equal(sum(result$region == "Tiny"), 1)
  expect_equal(sum(result$region == "Large"), 11)
})

test_that("cluster sampling with varying cluster sizes", {
  frame <- data.frame(
    cluster_id = c(1, 2, 2, 3, 3, 3),
    id = 1:6
  )

  result <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 2) |>
    execute(frame, seed = 42)

  expect_equal(length(unique(result$cluster_id)), 2)

  expect_equal(unique(result$.weight), 1.5)
})

test_that("two-stage sampling handles small second-stage populations", {
  frame <- data.frame(
    school_id = c(1, 1, 1, 2, 3, 3),
    student_id = 1:6
  )

  result <- sampling_design() |>
    add_stage(label = "Schools") |>
    cluster_by(school_id) |>
    draw(n = 2) |>
    add_stage(label = "Students") |>
    draw(n = 2) |>
    execute(frame, seed = 123)

  selected_schools <- unique(result$school_id)

  for (school in selected_schools) {
    n_available <- sum(frame$school_id == school)
    n_selected <- sum(result$school_id == school)
    expect_true(n_selected <= min(2, n_available))
  }
})

test_that("multi-stage with all clusters selected in stage 1", {
  frame <- data.frame(
    cluster_id = rep(1:3, each = 5),
    unit_id = 1:15
  )

  result <- sampling_design() |>
    add_stage(label = "Clusters") |>
    cluster_by(cluster_id) |>
    draw(n = 3) |>
    add_stage(label = "Units") |>
    draw(n = 2) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 6)
  expect_equal(length(unique(result$cluster_id)), 3)
})

test_that("partial execution returns correct stages", {
  frame <- data.frame(
    cluster_id = rep(1:10, each = 5),
    unit_id = 1:50
  )

  design <- sampling_design() |>
    add_stage(label = "Clusters") |>
    cluster_by(cluster_id) |>
    draw(n = 3) |>
    add_stage(label = "Units") |>
    draw(n = 2)

  stage1_result <- execute(design, frame, stages = 1, seed = 42)

  expect_equal(length(unique(stage1_result$cluster_id)), 3)
})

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

test_that("validate_frame reads a listing by hit as execute does", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "srswr") |>
    add_stage() |>
    cluster_by(ssu) |>
    bern(u) |>
    add_stage() |>
    bern(v)
  first <- execute(design, data.frame(psu = 1L), stages = 1, seed = 1)
  expect_identical(first$.draw_1, 1:2)
  # Each hit lists the unit with a PRN of its own.
  listing <- data.frame(psu = 1L, ssu = 1L, .draw_1 = 1:2, u = c(0.1, 0.2))
  expect_true(validate_frame(first, listing, stages = 2))
  expect_no_error(execute(first, listing, stages = 2, seed = 2))
  # A value that varies inside one hit is refused by both.
  varying <- data.frame(
    psu = 1L,
    ssu = 1L,
    .draw_1 = c(1L, 1L, 2L, 2L),
    u = c(0.1, 0.3, 0.2, 0.2)
  )
  # A hit the stage did not make, and a hit left out, are refused by both.
  unmade <- transform(listing, .draw_1 = 3:4)
  for (route in list(validate_frame, execute)) {
    expect_error(
      route(first, varying, stages = 2),
      class = "samplyr_error_frame_cluster_invariant"
    )
    expect_error(
      route(first, unmade, stages = 2),
      "names 2 draws the previous stage did not make",
      class = "samplyr_error_frame_draws"
    )
    expect_error(
      route(first, listing[1, ], stages = 2),
      "1 draw of a listed unit has no rows",
      class = "samplyr_error_frame_draws"
    )
  }
})

test_that("all strata get exactly min_n when forced", {
  frame <- data.frame(
    id = 1:100,
    region = rep(LETTERS[1:10], each = 10)
  )

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 100, min_n = 10) |>
    execute(frame, seed = 42)

  counts <- table(result$region)
  expect_true(all(counts == 10))
})

test_that("bounds infeasibility detected: min_n too high", {
  frame <- data.frame(
    id = 1:100,
    region = rep(LETTERS[1:10], each = 10)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(n = 50, min_n = 10) |>
      execute(frame, seed = 42),
    "Cannot satisfy minimum"
  )
})

test_that("bounds infeasibility detected: max_n too low", {
  frame <- data.frame(
    id = 1:100,
    region = rep(LETTERS[1:10], each = 10)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(n = 100, max_n = 5) |>
      execute(frame, seed = 42),
    "Cannot satisfy maximum"
  )
})

test_that("min_n capped at stratum population", {
  frame <- data.frame(
    id = 1:25,
    region = c(rep("A", 3), rep("B", 22))
  )

  # The capping message has its own tests in test-bounds.R.
  result <- suppressMessages(
    sampling_design() |>
      stratify_by(region, alloc = "equal") |>
      draw(n = 15, min_n = 5) |>
      execute(frame, seed = 42)
  )

  expect_equal(sum(result$region == "A"), 3)
  expect_equal(sum(result$region == "B"), 12)
})

test_that("PPS with all equal sizes gives equal probabilities", {
  frame <- data.frame(
    id = 1:10,
    size = rep(100, 10)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 42)

  expect_true(all(abs(result$.weight - 2) < 1e-10))
})

test_that("PPS with dominant unit selects it with certainty", {
  frame <- data.frame(
    id = 1:5,
    size = c(1, 1, 1, 1, 996)
  )

  result <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 42)

  expect_true(5 %in% result$id)

  unit5_weight <- result$.weight[result$id == 5]
  expect_equal(unit5_weight, 1, tolerance = 1e-10)
})

test_that("PPS with zero size unit never selects it", {
  frame <- data.frame(
    id = 1:5,
    size = c(0, 10, 20, 30, 40)
  )

  for (seed in 1:5) {
    result <- suppressWarnings(
      sampling_design() |>
        draw(n = 2, method = "pps_systematic", mos = size) |>
        execute(frame, seed = seed)
    )

    expect_false(1 %in% result$id)
  }
})


suppressPackageStartupMessages(library(dplyr))
test_that("tbl_sample survives filter()", {
  frame <- data.frame(id = 1:100, region = rep(c("A", "B"), 50))

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  filtered <- sample |> filter(region == "A")

  expect_s3_class(filtered, "tbl_sample")
  expect_true(".weight" %in% names(filtered))
})

test_that("tbl_sample survives mutate()", {
  frame <- data.frame(id = 1:100)

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  mutated <- sample |> mutate(new_col = id * 2)

  expect_s3_class(mutated, "tbl_sample")
  expect_true("new_col" %in% names(mutated))
})

test_that("tbl_sample survives arrange()", {
  frame <- data.frame(id = 1:100, x = rnorm(100))

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  arranged <- sample |> arrange(desc(x))

  expect_s3_class(arranged, "tbl_sample")
  expect_true(all(diff(arranged$x) <= 0))
})

test_that("tbl_sample survives slice()", {
  frame <- data.frame(id = 1:100)

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  sliced <- sample |> slice(1:5)

  expect_equal(nrow(sliced), 5)
  expect_s3_class(sliced, "tbl_sample")
})

test_that("summarise() on tbl_sample returns regular tibble", {
  frame <- data.frame(id = 1:100, region = rep(c("A", "B"), 50), x = rnorm(100))

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  summarized <- sample |>
    group_by(region) |>
    summarise(mean_x = mean(x), .groups = "drop")

  expect_false(inherits(summarized, "tbl_sample"))
})

test_that("left_join() preserves tbl_sample class", {
  frame <- data.frame(id = 1:100, region = rep(c("A", "B"), 50))
  extra_data <- data.frame(region = c("A", "B"), label = c("North", "South"))

  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 42)

  joined <- sample |> left_join(extra_data, by = "region")

  expect_s3_class(joined, "tbl_sample")
  expect_true("label" %in% names(joined))
})

test_that("tibble input works same as data.frame", {
  set.seed(999)
  df_frame <- data.frame(id = 1:100, x = rnorm(100))
  tbl_frame <- tibble::as_tibble(df_frame)

  design <- sampling_design() |> draw(n = 10)

  result_df <- execute(design, df_frame, seed = 42)
  result_tbl <- execute(design, tbl_frame, seed = 42)

  expect_equal(result_df$id, result_tbl$id)
})

test_that("grouped data frame input works", {
  frame <- data.frame(id = 1:100, region = rep(c("A", "B"), 50))
  grouped_frame <- frame |> group_by(region)

  design <- sampling_design() |> draw(n = 10)

  # The one-time message is tested in test-frame-classes.R.
  withr::local_options(rlib_message_verbosity = "quiet")
  result <- execute(design, grouped_frame, seed = 42)

  expect_equal(nrow(result), 10)
  expect_false(dplyr::is_grouped_df(result))
})

test_that("frame with .weight column is rejected before sampling", {
  frame <- data.frame(
    id = 1:100,
    x = rnorm(100)
  )
  frame$.weight <- rnorm(100)

  design <- sampling_design() |> draw(n = 10)
  expect_error(
    execute(design, frame, seed = 42),
    class = "samplyr_error_frame_reserved_names"
  )
})

test_that("unicode stratum names work", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("Île-de-France", "Rhône-Alpes"), 50),
    stringsAsFactors = FALSE
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 20)
  expect_true("Île-de-France" %in% result$region)
  expect_true("Rhône-Alpes" %in% result$region)
})

test_that("stratum names with spaces work", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("New York", "Los Angeles"), 50)
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(sum(result$region == "New York"), 10)
  expect_equal(sum(result$region == "Los Angeles"), 10)
})

test_that("factor strata work correctly", {
  frame <- data.frame(
    id = 1:100,
    region = factor(rep(c("A", "B"), 50))
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(sum(result$region == "A"), 10)
  expect_equal(sum(result$region == "B"), 10)
})

test_that("SRS weights are correct", {
  frame <- data.frame(id = 1:100)

  result <- sampling_design() |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  expect_equal(unique(result$.weight), 10)
})

test_that("stratified SRS weights are correct within strata", {
  frame <- data.frame(
    id = 1:100,
    region = c(rep("A", 40), rep("B", 60))
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10) |>
    execute(frame, seed = 42)

  weights_A <- unique(result$.weight[result$region == "A"])
  weights_B <- unique(result$.weight[result$region == "B"])

  expect_equal(weights_A, 4)
  expect_equal(weights_B, 6)
})

test_that("cluster sampling weights are correct", {
  frame <- data.frame(
    cluster_id = rep(1:10, each = 5),
    id = 1:50
  )

  result <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 4) |>
    execute(frame, seed = 42)

  expect_equal(unique(result$.weight), 2.5)
})

test_that("PPS cluster sampling errors when MOS varies within cluster", {
  frame <- data.frame(
    cluster_id = c(1, 1, 1, 2, 2, 2),
    id = 1:6,
    size = c(100, 200, 100, 50, 50, 50)
  )

  expect_error(
    sampling_design() |>
      cluster_by(cluster_id) |>
      draw(n = 1, method = "pps_brewer", mos = size) |>
      execute(frame, seed = 42),
    "must be constant within each cluster"
  )
})

test_that("a cluster coded into two strata is refused only under nest = FALSE", {
  frame <- data.frame(
    cluster_id = c(1, 1, 2, 2),
    id = 1:4,
    region = c("A", "B", "A", "A")
  )
  design <- function(nest) {
    sampling_design() |>
      stratify_by(region) |>
      cluster_by(cluster_id, nest = nest) |>
      draw(n = 1)
  }

  expect_error(
    execute(design(FALSE), frame, seed = 42),
    "Cluster ids in cluster_id repeat across strata of region",
    class = "samplyr_error_frame_cluster_invariant"
  )

  # Nested, cluster 1 becomes one unit in A and another in B.
  s <- suppressMessages(execute(design(TRUE), frame, seed = 42))
  expect_identical(
    get_design(s)$stages[[1]]$clusters$vars,
    c("region", "cluster_id")
  )
  expect_true("B" %in% s$region)
  expect_identical(s$.weight[s$region == "B"], 1)
})

test_that("cluster sampling works when MOS is constant within cluster", {
  frame <- data.frame(
    cluster_id = c(1, 1, 1, 2, 2, 2, 3, 3, 3),
    id = 1:9,
    size = c(100, 100, 100, 50, 50, 50, 75, 75, 75)
  )

  result <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 2, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 42)

  expect_equal(length(unique(result$cluster_id)), 2)
})

test_that("within-cluster sampling respects stratification", {
  frame <- data.frame(
    cluster = rep(c("A", "B", "C"), each = 6),
    stratum = rep(rep(c("X", "Y"), each = 3), times = 3),
    id = 1:18
  )

  result <- sampling_design() |>
    add_stage(label = "Clusters") |>
    cluster_by(cluster) |>
    draw(n = 2) |>
    add_stage(label = "Within") |>
    stratify_by(stratum) |>
    draw(n = 1) |>
    execute(frame, seed = 123)

  # 2 clusters x 2 strata x 1 unit.
  expect_equal(nrow(result), 4)
  expect_equal(length(unique(result$cluster)), 2)

  for (cl in unique(result$cluster)) {
    cl_data <- result[result$cluster == cl, ]
    expect_equal(sort(cl_data$stratum), c("X", "Y"))
  }
})

test_that("within-cluster stratified proportional allocation works", {
  frame <- data.frame(
    cluster = rep(c("A", "B", "C"), each = 10),
    stratum = rep(c(rep("X", 3), rep("Y", 7)), times = 3),
    id = 1:30
  )

  result <- sampling_design() |>
    add_stage(label = "Clusters") |>
    cluster_by(cluster) |>
    draw(n = 2) |>
    add_stage(label = "Within") |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 6) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 12)

  # Proportional within each cluster gives X ~2 and Y ~4.
  for (cl in unique(result$cluster)) {
    cl_data <- result[result$cluster == cl, ]
    expect_equal(nrow(cl_data), 6)
    expect_true(sum(cl_data$stratum == "X") >= 1)
    expect_true(sum(cl_data$stratum == "Y") >= 3)
  }
})

test_that("within-cluster sampling handles dots in cluster variable values", {
  # ("A.B", "C") and ("A", "B.C") both paste to "A.B.C" with sep = ".".
  frame <- data.frame(
    region = c("A.B", "A.B", "A", "A"),
    district = c("C", "C", "B.C", "B.C"),
    id = 1:4,
    value = c(10, 20, 30, 40)
  )

  result <- sampling_design() |>
    add_stage(label = "Clusters") |>
    cluster_by(region, district) |>
    draw(n = 2) |>
    add_stage(label = "Units") |>
    draw(n = 1) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 2)
  n_clusters <- result |>
    dplyr::distinct(region, district) |>
    nrow()
  expect_equal(n_clusters, 2)
})

test_that("draw() accepts n from floating-point arithmetic that is near-integer", {
  # 100 * (0.1 + 0.2) is 30.000000000000004.
  n_val <- 100 * (0.1 + 0.2)
  expect_false(n_val == round(n_val))

  design <- sampling_design() |>
    draw(n = n_val)

  expect_equal(design$stages[[1]]$draw_spec$n, n_val)
})

test_that("draw() rejects clearly non-integer n", {
  expect_error(
    sampling_design() |> draw(n = 10.5),
    "integer-valued"
  )
})

test_that("draw() accepts min_n/max_n from floating-point arithmetic", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), 50)
  )

  min_val <- 2 + 1e-15
  max_val <- 40 - 1e-15

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 60, min_n = min_val, max_n = max_val) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 60)
})

test_that("custom n data frame errors when strata missing from allocation", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C", "D"), each = 25)
  )

  sizes_df <- data.frame(
    region = c("A", "B"),
    n = c(10, 10)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = sizes_df) |>
      execute(frame, seed = 42),
    "does not cover all strata"
  )
})

test_that("custom frac data frame errors when strata missing from allocation", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  rates_df <- data.frame(
    region = c("A", "B"),
    frac = c(0.1, 0.2)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = rates_df) |>
      execute(frame, seed = 42),
    "does not cover all strata"
  )
})

test_that("named n vector errors when strata missing from allocation", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = c(A = 10, B = 10)) |>
      execute(frame, seed = 42),
    "does not cover all strata"
  )
})

test_that("named frac vector errors when strata missing from allocation", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = c(A = 0.1, B = 0.2)) |>
      execute(frame, seed = 42),
    "does not cover all strata"
  )
})


test_that("execute() errors on empty frame", {
  design <- sampling_design() |> draw(n = 5)
  empty_frame <- data.frame(id = integer(0))
  expect_error(execute(design, empty_frame, seed = 1), "0 rows")
})

test_that("execute() errors on MOS with NA values", {
  design <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size)
  frame <- data.frame(id = 1:10, size = c(1:9, NA))
  expect_error(execute(design, frame, seed = 1), "NA")
})

test_that("execute() errors on MOS with negative values", {
  design <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size)
  frame <- data.frame(id = 1:10, size = c(-1, 0, 1:8))
  expect_error(execute(design, frame, seed = 1), "negative")
})

test_that("execute() errors on MOS with infinite values", {
  design <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size)
  frame <- data.frame(id = 1:10, size = c(Inf, 1:9))
  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_frame_invalid"
  )
})

test_that("pps_poisson certainty counts toward the fraction's total target", {
  # One unit dominates, so certainty selection triggers.
  frame <- data.frame(
    id = 1:10,
    size = c(500, rep(10, 9))
  )
  # The expected total is 3, including the certainty unit.
  result <- sampling_design() |>
    draw(
      method = "pps_poisson",
      mos = size,
      frac = 0.3,
      certainty_prop = 0.5
    ) |>
    execute(frame, seed = 42)

  cert_rows <- result[result$.certainty_1 == TRUE, ]
  expect_equal(unique(cert_rows$.weight_1), 1)

  # The two remaining expected selections are spread over nine equal units.
  non_cert <- result[result$.certainty_1 == FALSE, ]
  expect_gt(nrow(non_cert), 0)
  expect_equal(non_cert$.weight_1, rep(9 / 2, nrow(non_cert)))
})

test_that("WR weights produce correct Hansen-Hurwitz total estimator", {
  frame <- data.frame(
    id = 1:5,
    size = c(100, 200, 300, 150, 250),
    y = c(10, 20, 30, 15, 25)
  )
  n <- 10

  result <- sampling_design() |>
    draw(n = n, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 42)

  # sum(weight * y) is the Hansen-Hurwitz total with one row per draw.
  expect_equal(nrow(result), n)
  hh_total <- sum(result$.weight * result$y)

  total_size <- sum(frame$size)
  manual_total <- (1 / n) * sum(result$y * total_size / result$size)
  expect_equal(hh_total, manual_total, tolerance = 1e-10)
})

test_that("srswr weights produce correct HH estimation with replicated rows", {
  frame <- data.frame(id = 1:20, y = rnorm(20))
  n <- 30

  result <- sampling_design() |>
    draw(n = n, method = "srswr") |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), n)

  hh_total <- sum(result$.weight * result$y)

  N <- nrow(frame)
  manual_total <- (N / n) * sum(result$y)
  expect_equal(hh_total, manual_total, tolerance = 1e-10)
})

test_that("joint_expectation errors when frame rows are not uniquely identified", {
  # Duplicate rows on non-dot columns, and no cluster vars.
  frame <- data.frame(
    id = c(1, 1, 2, 3, 4, 5, 6, 7, 8, 9),
    size = c(10, 10, 20, 30, 40, 50, 60, 70, 80, 90)
  )

  result <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 42)

  expect_error(
    joint_expectation(result, frame),
    "not uniquely identified"
  )
})

test_that("a stage with no design-driven key is refused, not guessed", {
  # Neither stage has strata or clusters, so no key is guessed.
  frame <- data.frame(id = 1:50, value = rnorm(50))

  design <- sampling_design() |>
    draw(n = 20) |>
    add_stage() |>
    draw(n = 5)

  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_stage_parent_id"
  )
})

test_that("summary() handles single-row sample without NA", {
  frame <- data.frame(id = 1:100)
  sample <- sampling_design() |>
    draw(n = 1) |>
    execute(frame, seed = 1)

  output <- capture.output(summary(sample))
  # One weight prints as its value, with no CV of NA.
  expect_identical(output[which(output == "Weights") + 1L], "  100")
  expect_false(any(grepl("NA", output, fixed = TRUE)))
})

test_that("draw() stores min_n, max_n, certainty_size, and round", {
  design <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(
      n = 50,
      method = "pps_brewer",
      mos = size,
      min_n = 5,
      max_n = 20,
      certainty_size = 500,
      round = "down"
    )

  draw_spec <- design$stages[[1]]$draw_spec
  expect_equal(draw_spec$min_n, 5)
  expect_equal(draw_spec$max_n, 20)
  expect_equal(draw_spec$certainty_size, 500)
  expect_equal(draw_spec$round, "down")
})

test_that("draw() stores certainty_prop", {
  design <- sampling_design() |>
    draw(
      n = 10,
      method = "pps_brewer",
      mos = size,
      certainty_prop = 0.4
    )

  expect_equal(design$stages[[1]]$draw_spec$certainty_prop, 0.4)
})

test_that(".certainty is tracked per-stage as .certainty_k", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_size = 800) |>
    execute(frame, seed = 1)

  expect_true(".certainty_1" %in% names(result))
  expect_false(".certainty" %in% names(result))
})

test_that("named n vector errors with multiple strata vars", {
  frame <- data.frame(
    region = rep(c("N", "S"), each = 10),
    urban = rep(c("U", "R"), 10),
    id = 1:20
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, urban) |>
      draw(n = c("N" = 5, "S" = 5)) |>
      execute(frame, seed = 1),
    "single stratification"
  )
})

test_that("named frac vector errors with multiple strata vars", {
  frame <- data.frame(
    region = rep(c("N", "S"), each = 10),
    urban = rep(c("U", "R"), 10),
    id = 1:20
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, urban) |>
      draw(frac = c("N" = 0.5, "S" = 0.3)) |>
      execute(frame, seed = 1),
    "single stratification"
  )
})

test_that("stratified bernoulli with data frame frac works", {
  frac_df <- data.frame(
    region = levels(bfa_eas$region),
    frac = rep(0.05, nlevels(bfa_eas$region))
  )

  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = frac_df, method = "bernoulli") |>
    execute(bfa_eas, seed = 42)

  expect_s3_class(sample, "tbl_sample")
  expect_true(nrow(sample) > 0)
  expect_equal(
    sort(unique(as.character(sample$region))),
    sort(levels(bfa_eas$region))
  )
})

test_that("stratified pps_poisson with data frame frac works", {
  frac_df <- data.frame(
    region = levels(bfa_eas$region),
    frac = rep(0.1, nlevels(bfa_eas$region))
  )

  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = frac_df, method = "pps_poisson", mos = households) |>
    execute(bfa_eas, seed = 42)

  expect_s3_class(sample, "tbl_sample")
  expect_true(nrow(sample) > 0)
})

test_that("stratified bernoulli with named vector frac works", {
  levels_ft <- levels(bfa_eas$region)
  frac_vec <- setNames(rep(0.05, length(levels_ft)), levels_ft)

  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = frac_vec, method = "bernoulli") |>
    execute(bfa_eas, seed = 42)

  expect_s3_class(sample, "tbl_sample")
  expect_true(nrow(sample) > 0)
})

test_that("stratified pps_poisson with named vector frac works", {
  levels_r <- levels(bfa_eas$region)
  frac_vec <- setNames(rep(0.1, length(levels_r)), levels_r)

  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = frac_vec, method = "pps_poisson", mos = households) |>
    execute(bfa_eas, seed = 42)

  expect_s3_class(sample, "tbl_sample")
  expect_true(nrow(sample) > 0)
})

test_that("PPS warns when some MOS values are zero", {
  frame <- data.frame(id = 1:5, size = c(0, 10, 20, 30, 40))

  expect_warning(
    result <- sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = size) |>
      execute(frame, seed = 1),
    "zero value"
  )

  expect_false(1 %in% result$id)
  expect_equal(nrow(result), 3L)
})

test_that("PPS errors when all MOS values are zero", {
  frame <- data.frame(
    id = 1:10,
    size = rep(0L, 10)
  )

  expect_error(
    sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = size) |>
      execute(frame, seed = 1),
    "sum of MOS"
  )
})

test_that("PPS errors when all MOS are zero within a stratum", {
  frame <- data.frame(
    id = 1:20,
    group = rep(c("A", "B"), each = 10),
    size = c(rep(0L, 10), 1:10)
  )

  suppressWarnings(expect_error(
    sampling_design() |>
      stratify_by(group) |>
      draw(n = 3, method = "pps_brewer", mos = size) |>
      execute(frame, seed = 1),
    "sum of MOS"
  ))
})

test_that("PPS with zero MOS after certainty removal errors", {
  # Every non-certainty unit has zero MOS.
  frame <- data.frame(
    id = 1:5,
    size = c(1000, 0, 0, 0, 0)
  )

  suppressWarnings(expect_error(
    sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = size, certainty_size = 500) |>
      execute(frame, seed = 1),
    "sum of MOS"
  ))
})

test_that("srswr produces n replicated rows with correct .draw_1", {
  frame <- data.frame(id = 1:10, y = rnorm(10))

  result <- sampling_design() |>
    draw(n = 15, method = "srswr") |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 15L)
  expect_true(".draw_1" %in% names(result))
  expect_equal(result$.draw_1, 1:15)

  expect_true(length(unique(result$id)) < 15)

  expect_true(all(abs(result$.weight - 10 / 15) < 1e-10))
})

test_that("pps_multinomial row replication preserves HH point estimate", {
  frame <- data.frame(
    id = 1:10,
    size = c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500),
    y = c(5, 10, 15, 20, 25, 30, 35, 40, 45, 50)
  )
  n <- 20

  result <- sampling_design() |>
    draw(n = n, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 99)

  expect_equal(nrow(result), n)

  # HH total: sum(weight * y) = (1/n) * sum(y_draw / p_draw)
  total_size <- sum(frame$size)
  hh_total <- sum(result$.weight * result$y)
  manual_total <- (1 / n) * sum(result$y * total_size / result$size)
  expect_equal(hh_total, manual_total, tolerance = 1e-10)
})

test_that("pps_chromy row replication preserves HH point estimate", {
  frame <- data.frame(
    id = 1:8,
    size = c(10, 20, 30, 40, 50, 60, 70, 80),
    y = c(1, 2, 3, 4, 5, 6, 7, 8)
  )
  n <- 6

  result <- sampling_design() |>
    draw(n = n, method = "pps_chromy", mos = size) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), n)
  expect_equal(result$.draw_1, 1:n)

  total_size <- sum(frame$size)
  hh_total <- sum(result$.weight * result$y)
  manual_total <- (1 / n) * sum(result$y * total_size / result$size)
  expect_equal(hh_total, manual_total, tolerance = 1e-10)
})

test_that("WR weight sum estimates population total N", {
  frame <- data.frame(id = 1:20, y = 1:20)
  n <- 30

  result <- sampling_design() |>
    draw(n = n, method = "srswr") |>
    execute(frame, seed = 42)

  expect_equal(sum(result$.weight), 20, tolerance = 1e-10)
})

test_that("stratified srswr produces replicated rows per stratum", {
  frame <- data.frame(
    stratum = rep(c("A", "B"), each = 10),
    id = 1:20,
    y = rnorm(20)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 15, method = "srswr") |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 30L)
  expect_equal(sum(result$stratum == "A"), 15L)
  expect_equal(sum(result$stratum == "B"), 15L)

  expect_true(".draw_1" %in% names(result))
})

test_that("WR cluster sampling replicates cluster rows", {
  frame <- data.frame(
    cluster = rep(1:5, each = 4),
    id = 1:20,
    size = rep(c(10, 20, 30, 40, 50), each = 4),
    y = rnorm(20)
  )

  result <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 8, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 8 * 4)
  expect_true(".draw_1" %in% names(result))

  for (d in 1:8) {
    draw_rows <- result[result$.draw_1 == d, ]
    expect_equal(nrow(draw_rows), 4L)
  }
})

test_that("WR/PMR methods store Inf in .fpc_k", {
  frame <- data.frame(id = 1:20, y = rnorm(20))

  s_wr <- sampling_design() |>
    draw(n = 10, method = "srswr") |>
    execute(frame, seed = 1)
  expect_true(all(is.infinite(s_wr$.fpc_1)))

  s_mult <- sampling_design() |>
    draw(n = 10, method = "pps_multinomial", mos = id) |>
    execute(frame, seed = 1)
  expect_true(all(is.infinite(s_mult$.fpc_1)))

  s_chromy <- sampling_design() |>
    draw(n = 10, method = "pps_chromy", mos = id) |>
    execute(frame, seed = 1)
  expect_true(all(is.infinite(s_chromy$.fpc_1)))
})

test_that("stratified WR stores Inf in .fpc_k", {
  frame <- data.frame(
    stratum = rep(c("A", "B"), each = 10),
    id = 1:20,
    y = rnorm(20)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5, method = "srswr") |>
    execute(frame, seed = 1)
  expect_true(all(is.infinite(result$.fpc_1)))
})

test_that("as_svydesign uses .draw_k as id for WR methods", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:10,
    size = c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500),
    y = c(5, 10, 15, 20, 25, 30, 35, 40, 45, 50)
  )

  result <- sampling_design() |>
    draw(n = 8, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 42)

  svy <- as_svydesign(result)
  expect_s3_class(svy, "survey.design")

  expect_true(".draw_1" %in% names(svy$cluster))
})

test_that("validate_frame() requires integer stage values", {
  design <- sampling_design() |>
    draw(n = 1)
  frame <- data.frame(id = 1:10)

  expect_error(
    validate_frame(design, frame, stages = 1.5),
    "stage"
  )
})

test_that("certainty selection is rejected for methods without a size", {
  expect_error(
    sampling_design() |>
      draw(n = 4, method = "cube", mos = size, certainty_size = 400),
    "only available for PPS methods",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("on_empty = 'error' is the default for random-size methods", {
  design <- sampling_design() |>
    draw(frac = 0.01, method = "bernoulli")

  expect_equal(design$stages[[1]]$draw_spec$on_empty, "error")
})

test_that("on_empty = 'error' causes bernoulli to abort on zero selection", {
  skip_on_cran()
  frame <- data.frame(id = 1:5)

  # Expected count 0.005 on N = 5, so some seed selects nothing.
  got_error <- FALSE
  for (seed in 1:200) {
    result <- tryCatch(
      sampling_design() |>
        draw(frac = 0.001, method = "bernoulli", on_empty = "error") |>
        execute(frame, seed = seed),
      error = function(e) e
    )
    if (inherits(result, "error")) {
      expect_match(conditionMessage(result), "zero selections")
      got_error <- TRUE
      break
    }
  }
  expect_true(
    got_error,
    info = "Expected at least one zero-selection error across 200 seeds"
  )
})

test_that("on_empty = 'silent' returns an empty sample without warning", {
  skip_on_cran()
  frame <- data.frame(id = 1:5)

  got_empty <- FALSE
  for (seed in 1:200) {
    warns <- NULL
    result <- withCallingHandlers(
      sampling_design() |>
        draw(frac = 0.001, method = "bernoulli", on_empty = "silent") |>
        execute(frame, seed = seed),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (nrow(result) == 0) {
      expect_null(warns)
      expect_s3_class(result, "tbl_sample")
      got_empty <- TRUE
      break
    }
  }
  expect_true(
    got_empty,
    info = "Expected at least one empty realization (0 rows, no warning) across 200 seeds"
  )
})

test_that("on_empty = 'warn' produces a warning on zero selection for pps_poisson", {
  skip_on_cran()
  frame <- data.frame(id = 1:5, size = c(1, 1, 1, 1, 1))

  got_warning <- FALSE
  for (seed in 1:200) {
    warns <- NULL
    result <- withCallingHandlers(
      sampling_design() |>
        draw(
          frac = 0.001,
          method = "pps_poisson",
          mos = size,
          on_empty = "warn"
        ) |>
        execute(frame, seed = seed),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (!is.null(warns) && any(grepl("zero selections", warns))) {
      got_warning <- TRUE
      break
    }
  }
  expect_true(
    got_warning,
    info = "Expected at least one zero-selection warning across 200 seeds"
  )
})

test_that("on_empty validation rejects invalid values", {
  expect_error(
    sampling_design() |>
      draw(frac = 0.1, method = "bernoulli", on_empty = "ignore"),
    "on_empty"
  )
  expect_error(
    sampling_design() |> draw(frac = 0.1, method = "bernoulli", on_empty = 42),
    "on_empty"
  )
  expect_error(
    sampling_design() |>
      draw(frac = 0.1, method = "bernoulli", on_empty = c("warn", "error")),
    "on_empty"
  )
})

test_that("draw() rejects unnamed vector n", {
  expect_error(
    sampling_design() |> draw(n = c(5, 6)),
    "scalar.*named vector.*data frame"
  )
})

test_that("draw() rejects unnamed vector frac", {
  expect_error(
    sampling_design() |> draw(frac = c(0.1, 0.2)),
    "scalar.*named vector.*data frame"
  )
})

test_that("draw() accepts scalar n", {
  design <- sampling_design() |> draw(n = 10)
  expect_equal(design$stages[[1]]$draw_spec$n, 10)
})

test_that("draw() accepts data frame n with stratification", {
  n_df <- data.frame(region = c("A", "B"), n = c(5, 10))
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = n_df)
  expect_true(is.data.frame(design$stages[[1]]$draw_spec$n))
})

test_that("Neyman allocation errors when variance doesn't cover all strata", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  var_df <- data.frame(region = c("A", "B"), var = c(10, 20))

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "neyman", variance = var_df) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "does not cover all strata"
  )
})

test_that("Neyman allocation errors on negative variance", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )

  var_df <- data.frame(region = c("A", "B"), var = c(10, -5))

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "neyman", variance = var_df) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "non-negative"
  )
})

test_that("Neyman allocation errors clearly when allocation denominator is zero", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )

  var_df <- data.frame(region = c("A", "B"), var = c(0, 0))

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "neyman", variance = var_df) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "sum\\(N_h \\* sqrt\\(variance\\)\\) must be greater than 0"
  )
})

test_that("optimal allocation errors when variance doesn't cover all strata", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  var_df <- data.frame(region = c("A", "B"), var = c(10, 20))
  cost_df <- data.frame(region = c("A", "B", "C"), cost = c(1, 2, 3))

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "does not cover all strata"
  )
})

test_that("optimal allocation errors when cost doesn't cover all strata", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B", "C"), c(30, 30, 40))
  )

  var_df <- data.frame(region = c("A", "B", "C"), var = c(10, 20, 15))
  cost_df <- data.frame(region = c("A", "B"), cost = c(1, 2))

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "does not cover all strata"
  )
})

test_that("optimal allocation errors on negative variance", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )

  var_df <- data.frame(region = c("A", "B"), var = c(-5, 20))
  cost_df <- data.frame(region = c("A", "B"), cost = c(1, 2))

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "non-negative"
  )
})

test_that("optimal allocation errors on non-positive cost", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )

  var_df <- data.frame(region = c("A", "B"), var = c(10, 20))
  cost_df <- data.frame(region = c("A", "B"), cost = c(1, 0))

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "positive"
  )
})

test_that("optimal allocation errors clearly when allocation denominator is zero", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )

  var_df <- data.frame(region = c("A", "B"), var = c(0, 0))
  cost_df <- data.frame(region = c("A", "B"), cost = c(1, 2))

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30) |>
      execute(frame, seed = 1),
    "sum\\(N_h \\* sqrt\\(variance\\) / sqrt\\(cost\\)\\) must be greater than 0"
  )
})

test_that("duplicate keys in custom n data frame are rejected", {
  n_df <- data.frame(
    region = c("A", "A", "B"),
    n = c(10, 15, 20)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = n_df),
    "duplicate"
  )
})

test_that("duplicate keys in custom frac data frame are rejected", {
  frac_df <- data.frame(
    region = c("A", "B", "B"),
    frac = c(0.1, 0.2, 0.3)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = frac_df, method = "bernoulli"),
    "duplicate"
  )
})

test_that("duplicate keys in variance data frame are rejected", {
  var_df <- data.frame(
    region = c("A", "A", "B"),
    var = c(10, 15, 20)
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "neyman", variance = var_df) |>
      draw(n = 30),
    "duplicate"
  )
})

test_that("duplicate keys in cost data frame are rejected", {
  var_df <- data.frame(region = c("A", "B"), var = c(10, 20))
  cost_df <- data.frame(
    region = c("A", "B", "B"),
    cost = c(1, 2, 3)
  )

  expect_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "optimal",
        variance = var_df,
        cost = cost_df
      ) |>
      draw(n = 30),
    "duplicate"
  )
})

test_that("Neyman allocation works with valid complete variance", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )
  var_df <- data.frame(region = c("A", "B"), var = c(10, 40))

  result <- sampling_design() |>
    stratify_by(region, alloc = "neyman", variance = var_df) |>
    draw(n = 30) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 30)
  expect_true(sum(result$region == "B") > sum(result$region == "A"))
})

test_that("optimal allocation works with valid complete inputs", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), each = 50)
  )
  var_df <- data.frame(region = c("A", "B"), var = c(10, 40))
  cost_df <- data.frame(region = c("A", "B"), cost = c(1, 4))

  result <- sampling_design() |>
    stratify_by(region, alloc = "optimal", variance = var_df, cost = cost_df) |>
    draw(n = 30) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 30)
})

test_that("power allocation follows cv * importance^power weights", {
  frame <- data.frame(
    id = 1:120,
    region = rep(c("A", "B", "C"), each = 40)
  )

  design <- sampling_design() |>
    stratify_by(
      region,
      alloc = "power",
      cv = data.frame(region = c("A", "B", "C"), cv = c(1, 2, 3)),
      importance = data.frame(
        region = c("A", "B", "C"),
        importance = c(1, 1, 1)
      ),
      power = 0.5
    ) |>
    draw(n = 12)

  result <- execute(design, frame, seed = 1)
  counts <- as.integer(table(result$region)[c("A", "B", "C")])

  expect_equal(sum(counts), 12)
  expect_equal(counts, c(2, 4, 6))
})

test_that("execute() errors on stratification variable with NA", {
  frame <- data.frame(
    id = 1:10,
    region = c("A", "A", "B", "B", NA, "A", "B", "A", "B", "A")
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 2) |>
      execute(frame, seed = 1),
    "NA"
  )
})

test_that("execute() errors on cluster variable with NA", {
  frame <- data.frame(
    cluster_id = c(1, 1, 2, 2, NA, 3, 3, 3),
    id = 1:8
  )

  expect_error(
    sampling_design() |>
      cluster_by(cluster_id) |>
      draw(n = 2) |>
      execute(frame, seed = 1),
    "NA"
  )
})

test_that("validate_frame() errors on stratification variable with NA", {
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 2)

  frame <- data.frame(
    id = 1:10,
    region = c("A", "A", "B", "B", NA, "A", "B", "A", "B", "A")
  )

  expect_error(validate_frame(design, frame), "NA")
})

test_that("validate_frame() errors on cluster variable with NA", {
  design <- sampling_design() |>
    cluster_by(cluster_id) |>
    draw(n = 2)

  frame <- data.frame(
    cluster_id = c(1, 1, 2, 2, NA, 3, 3, 3),
    id = 1:8
  )

  expect_error(validate_frame(design, frame), "NA")
})

test_that("validate_frame() reports which strata variable has NA", {
  design <- sampling_design() |>
    stratify_by(region, urban) |>
    draw(n = 2)

  frame <- data.frame(
    id = 1:10,
    region = rep(c("A", "B"), 5),
    urban = c("U", "R", NA, "U", "R", "U", "R", "U", "R", "U")
  )

  expect_error(validate_frame(design, frame), "urban")
})

test_that("execute() errors on multi-stage cluster variable with NA", {
  frame <- data.frame(
    school_id = c(1, 1, 1, NA, 2, 2),
    student_id = 1:6
  )

  expect_error(
    sampling_design() |>
      add_stage(label = "Schools") |>
      cluster_by(school_id) |>
      draw(n = 1) |>
      add_stage(label = "Students") |>
      draw(n = 1) |>
      execute(frame, seed = 1),
    "NA"
  )
})

## Numeric group values that print alike

# 0.1 + 0.2 and 0.3 differ as doubles but print as "0.3", so a key built
# from either would merge two strata. The same holds for 1 and 1 + 1e-15.
alike_frame <- function() {
  data.frame(
    id = 1:6,
    h = rep(c(0.1 + 0.2, 0.3), each = 3),
    cl = rep(c(1, 1 + 1e-15), c(2, 4)),
    mos = 10
  )
}

test_that("strata whose values print alike are refused, not merged", {
  frame <- alike_frame()
  thresholds <- data.frame(h = c(0.1 + 0.2, 0.3), certainty_size = c(5, 20))
  certainty <- sampling_design() |>
    stratify_by(h) |>
    draw(
      n = 1,
      method = "pps_brewer",
      mos = mos,
      certainty_size = thresholds,
      certainty_overflow = "allow"
    )
  plain <- sampling_design() |> stratify_by(h) |> draw(n = 1)

  expect_error(
    execute(certainty, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
  expect_error(
    execute(plain, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
  expect_error(
    exante_expectation(plain, frame, key = id),
    class = "samplyr_error_key_precision"
  )
  expect_error(
    frame_summary(plain, frame),
    class = "samplyr_error_key_precision"
  )
  expect_error(validate_frame(plain, frame), "would have the same grouping key")
  # One component of a compound stratum is enough.
  frame$b <- "x"
  expect_error(
    execute(
      sampling_design() |> stratify_by(h, b) |> draw(n = 1),
      frame,
      seed = 1
    ),
    class = "samplyr_error_key_precision"
  )
})

test_that("clusters whose ids print alike are refused, not merged", {
  frame <- alike_frame()
  design <- sampling_design() |> cluster_by(cl) |> draw(n = 1)

  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
  expect_error(
    exante_expectation(design, frame, key = id),
    class = "samplyr_error_key_precision"
  )
  expect_error(
    validate_frame(design, frame),
    "would have the same grouping key"
  )
  two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)
  expect_error(
    execute(two_stage, frame, seed = 1),
    class = "samplyr_error_key_precision"
  )
})

test_that("the refusal names the column and both values", {
  err <- expect_error(
    execute(
      sampling_design() |> stratify_by(h) |> draw(n = 1),
      alike_frame(),
      seed = 1
    ),
    class = "samplyr_error_frame_invalid"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "h has distinct values", fixed = TRUE)
  expect_match(msg, "0.30000000000000004", fixed = TRUE)
  expect_match(msg, "0.29999999999999999", fixed = TRUE)
  expect_identical(deparse(conditionCall(err)[[1]]), "execute")
})

## Dates, difftimes and missing codes in the same check

# A date or a difftime is written as it prints, so two that print alike share
# one key. The check once skipped them, and a panel record then held four
# PSUs for five selected.

date_panel <- function(days) {
  psu <- data.frame(key = as.Date("2020-01-01") + days)
  el <- data.frame(key = rep(psu$key, each = 5L), id = seq_len(5L * nrow(psu)))
  design <- sampling_design() |>
    add_stage("psu") |>
    cluster_by(key) |>
    draw(n = 5) |>
    add_stage("el") |>
    draw(n = 2)
  rotation <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  execute(design, list(psu = psu, el = el), seed = 1, panels = rotation)
}

test_that("dates that print alike are refused before panels are assigned", {
  expect_error(
    date_panel(c(0.1, 0.2, 1, 2, 3, 4)),
    class = "samplyr_error_key_precision"
  )
  # Whole dates record every PSU the sample holds.
  s <- date_panel(c(0, 1, 2, 3, 4, 5))
  record <- attr(s, "metadata")$panel_assignment
  keys <- unlist(lapply(record$pools, `[[`, "keys"))
  expect_identical(length(keys), length(unique(s$key)))
  expect_setequal(keys, as.character(unique(s$key)))

  # One component of a compound key is enough.
  frame <- data.frame(
    d = rep(as.Date("2020-01-01") + c(0.1, 0.2), each = 3),
    b = "x",
    id = 1:6
  )
  expect_error(
    execute(
      sampling_design() |> stratify_by(d, b) |> draw(n = 1),
      frame,
      seed = 1
    ),
    class = "samplyr_error_key_precision"
  )
})

test_that("difftimes that print alike are refused", {
  frame <- data.frame(
    id = 1:6,
    cl = as.difftime(rep(c(1, 1 + 4e-16), each = 3), units = "secs")
  )
  expect_identical(
    key_precision_clash(frame$cl),
    c("1", "1.0000000000000004")
  )
  expect_error(
    execute(
      sampling_design() |> cluster_by(cl) |> draw(n = 1),
      frame,
      seed = 1
    ),
    class = "samplyr_error_key_precision"
  )
})

test_that("missing values are not a clash, and never shown as one", {
  skip_if_not_installed("haven")
  # Two codes declared missing are two values of the column, both missing.
  frame <- data.frame(
    stratum = haven::labelled_spss(
      c(1, 1, 2, 2, -8, -8, -9, -9),
      na_values = c(-8, -9)
    ),
    id = 1:8
  )
  design <- sampling_design() |> stratify_by(stratum) |> draw(n = 1)
  expect_null(key_precision_clash(frame$stratum))
  err <- expect_error(execute(design, frame, seed = 1))
  expect_false(inherits(err, "samplyr_error_key_precision"))
  expect_match(conditionMessage(err), "contains NA values", fixed = TRUE)
  err <- expect_error(validate_frame(design, frame))
  text <- cli::ansi_strip(conditionMessage(err))
  expect_match(text, "contains NA values", fixed = TRUE)
  expect_false(grepl("grouping key", text, fixed = TRUE))

  # A missing value before a real clash is not one of the two shown.
  expect_identical(
    key_precision_clash(c(NA_real_, 1, 1 + 4e-16)),
    c("1", "1.0000000000000004")
  )
  expect_null(key_precision_clash(c(NA_real_, NaN, 1)))
})

## Missing values in key text

test_that("key text keeps NaN apart from NA in every key", {
  df <- data.frame(a = c(1, NA_real_, NaN), b = c("x", "x", "x"))
  expect_identical(make_group_key(df, "a"), c("1", NA, "NaN"))
  expect_identical(
    make_group_key(df, c("a", "b")),
    c("2|V1:1V1:x", "2|NV1:x", "2|V3:NaNV1:x")
  )
  expect_identical(anyDuplicated(split_row_indices(df, c("a", "b"))$keys), 0L)
})

test_that("a character code declared missing is missing in every key", {
  skip_if_not_installed("haven")
  x <- haven::labelled_spss(c("a", "99", "b"), na_values = "99")
  expect_identical(key_value_text(x), c("a", NA, "b"))
  df <- data.frame(x = x, y = 1:3)
  expect_identical(make_group_key(df, "x"), c("a", NA, "b"))
  expect_identical(
    make_group_key(df, c("x", "y")),
    c("2|V1:aV1:1", "2|NV1:2", "2|V1:bV1:3")
  )
  # Classes whose as.character() already writes NA are unchanged.
  f <- factor(c("a", NA, "b"))
  expect_identical(key_value_text(f), c("a", NA, "b"))
  d <- as.Date(c("2020-01-01", NA))
  expect_identical(key_value_text(d), c("2020-01-01", NA))
})

test_that("ordinary numeric and date groups are accepted", {
  frame <- data.frame(
    id = 1:40,
    # Signed zero prints as "0" and is one value.
    h = rep(c(0.1, 0.2, 0.3, -0), each = 10),
    cl = as.double(rep(1:20, each = 2)),
    d = rep(as.Date("2020-01-01") + 0:3, 10)
  )
  frame$h[frame$h == 0] <- c(rep(0, 5), rep(-0, 5))
  sample <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(cl) |>
    draw(n = 1) |>
    execute(frame, seed = 1)
  expect_identical(length(unique(sample$h)), 4L)
  expect_no_error(
    execute(sampling_design() |> stratify_by(d) |> draw(n = 1), frame, seed = 1)
  )
})

test_that("a count computed as a near-whole double is read as the whole number", {
  thirty <- (0.3 / 0.1) * 10
  expect_lt(thirty, 30)
  frame <- data.frame(
    id = 1:100,
    ea = rep(1:50, each = 2),
    st = rep(c("a", "b"), 50),
    size = rep(1:10, 10)
  )
  for (method in c("srswor", "systematic", "srswr")) {
    s <- execute(
      sampling_design() |> draw(n = thirty, method = method),
      frame,
      seed = 1
    )
    expect_identical(nrow(s), 30L, info = method)
  }
  clusters <- execute(
    sampling_design() |> cluster_by(ea) |> draw(n = thirty),
    frame,
    seed = 1
  )
  expect_identical(length(unique(clusters$ea)), 30L)
  allocated <- execute(
    sampling_design() |>
      stratify_by(st, alloc = "proportional") |>
      draw(n = 2 * thirty),
    frame,
    seed = 1
  )
  expect_identical(nrow(allocated), 60L)
  expect_identical(
    execute(sampling_design() |> draw(n = 10), frame, seed = thirty)$id,
    execute(sampling_design() |> draw(n = 10), frame, seed = 30)$id
  )
  expect_identical(
    subrounds((0.3 / 0.1) * 1)$k,
    3L
  )
  master <- execute(
    sampling_design() |> draw(n = 30),
    frame,
    seed = 1,
    panels = (0.3 / 0.1) * 1
  )
  expect_identical(attr(master, "metadata")$panel_assignment$panels, 3L)
  # Two stages read as the second stage alone, not truncated to the first.
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5) |>
    add_stage() |>
    draw(n = 1)
  expect_error(
    execute(two, frame, stages = (0.2 / 0.1) * 1 - 1e-15, seed = 1),
    class = "samplyr_error_stage_selector"
  )
})

test_that("a size beyond the largest integer is refused at draw()", {
  expect_error(
    draw(sampling_design(), n = 3e9),
    class = "samplyr_error_alloc_n_bounds"
  )
  expect_error(
    draw(sampling_design(), n = 3e9, method = "srswr"),
    class = "samplyr_error_alloc_n_bounds"
  )
  expect_error(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = data.frame(st = c("a", "b"), n = c(2, 3e9))),
    class = "samplyr_error_alloc_n_bounds"
  )
  proportional <- sampling_design() |> stratify_by(st, alloc = "proportional")
  expect_error(
    draw(proportional, n = 4, min_n = 3e9),
    class = "samplyr_error_draw_argument"
  )
  expect_error(
    draw(proportional, n = 4, max_n = 3e9),
    class = "samplyr_error_draw_argument"
  )
  expect_no_error(draw(sampling_design(), n = .Machine$integer.max))
})
