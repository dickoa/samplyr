## as_svrepdesign.frame_stack(estimator = "pml")

pml_population <- function() {
  withr::with_seed(1, {
    pop <- data.frame(
      id = 1:600,
      # Frames of unequal sizes, 400 and 350, sharing 150 units.
      in_a = rep(c(TRUE, TRUE, FALSE), times = c(250, 150, 200)),
      in_b = rep(c(FALSE, TRUE, TRUE), times = c(250, 150, 200)),
      st = rep(c("x", "y", "z", "w"), length.out = 600)
    )
    pop$y <- stats::rnorm(600, 10 + 20 * pop$in_b)
    pop
  })
}

pml_stack <- function(pop = pml_population(), ...) {
  stack_frames(
    a = sampling_design() |>
      stratify_by(st) |>
      draw(n = 15) |>
      execute(pop[pop$in_a, , drop = FALSE], seed = 1, ...),
    b = sampling_design() |>
      draw(n = 90) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2, ...),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
}

## The estimator from its definition (Lohr 2009, eq. 6): the overlap size
## is the smaller root of the quadratic, found here by `polyroot()`.
pml_by_hand <- function(w_a, ov_a, w_b, ov_b, size_a, size_b, theta) {
  n_a <- sum(w_a[!ov_a])
  n_ab_a <- sum(w_a[ov_a])
  n_b <- sum(w_b[!ov_b])
  n_ab_b <- sum(w_b[ov_b])
  mixed <- theta * n_ab_a + (1 - theta) * n_ab_b
  roots <- Re(polyroot(c(
    mixed,
    -(1 + theta * n_ab_a / size_b + (1 - theta) * n_ab_b / size_a),
    theta / size_b + (1 - theta) / size_a
  )))
  x <- min(roots)
  list(
    a = w_a * ifelse(ov_a, x * theta / mixed, (size_a - x) / n_a),
    b = w_b * ifelse(ov_b, x * (1 - theta) / mixed, (size_b - x) / n_b),
    overlap = x
  )
}

pml_export <- function(stack, ...) {
  suppressWarnings(as_svrepdesign(stack, estimator = "pml", ...))
}

## T1. The weights

test_that("the weights are those of the estimator's definition and meet the frame sizes", {
  skip_if_not_installed("survey")
  stack <- pml_stack()
  for (theta in c(0.3, 0.7)) {
    design <- pml_export(stack, theta = theta)
    hand <- pml_by_hand(
      stack$a$.weight,
      stack$a$in_b,
      stack$b$.weight,
      stack$b$in_a,
      400,
      350,
      theta
    )
    variables <- design$variables
    weights <- stats::weights(design, "sampling")
    in_first <- seq_len(nrow(stack$a))
    expect_equal(
      weights[in_first][match(stack$a$id, variables$id[in_first])],
      hand$a
    )
    expect_equal(
      weights[-in_first][match(stack$b$id, variables$id[-in_first])],
      hand$b
    )
    # Both frame sizes are met, and the overlap is counted once.
    expect_equal(sum(weights[variables$in_a]), 400)
    expect_equal(sum(weights[variables$in_b]), 350)
    expect_equal(sum(weights), 750 - hand$overlap)
    replicates <- stats::weights(design, "analysis")
    expect_equal(range(colSums(replicates[variables$in_a, ])), c(400, 400))
    expect_equal(range(colSums(replicates[variables$in_b, ])), c(350, 350))
    expect_identical(
      unname(attr(design, "samplyr_frame_stack")$sizes),
      c(400, 350)
    )
    expect_identical(attr(design, "samplyr_frame_stack")$theta, theta)
  }
})

test_that("two censuses give the population total", {
  skip_if_not_installed("survey")
  pop <- pml_population()
  stack <- stack_frames(
    a = sampling_design() |>
      draw(n = 400) |>
      execute(pop[pop$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      draw(n = 350) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  design <- pml_export(stack)
  expect_equal(
    as.numeric(stats::coef(survey::svytotal(~y, design))),
    sum(pop$y)
  )
  expect_identical(attr(design, "samplyr_frame_stack")$theta, 0.5)
})

## T2. The factor and the replicates

test_that("the default factor minimizes the variance of the overlap size", {
  skip_if_not_installed("survey")
  stack <- pml_stack()
  design <- pml_export(stack)
  # Lohr (2009, eq. 7), with each frame's own replicate variance of its
  # estimate of the overlap size.
  overlap_variance <- function(component, flag) {
    rep <- suppressWarnings(as_svrepdesign(component, mse = TRUE))
    rep <- stats::update(rep, .overlap = as.numeric(rep$variables[[flag]]))
    as.numeric(stats::vcov(survey::svytotal(~.overlap, rep)))
  }
  v_a <- overlap_variance(stack$a, "in_b")
  v_b <- overlap_variance(stack$b, "in_a")
  alone_a <- sum(stack$a$.weight[!stack$a$in_b])
  alone_b <- sum(stack$b$.weight[!stack$b$in_a])
  expected <- alone_a * 350 * v_b / (alone_a * 350 * v_b + alone_b * 400 * v_a)
  expect_equal(attr(design, "samplyr_frame_stack")$theta, expected)
  expect_gt(expected, 0)
  expect_lt(expected, 1)
})

test_that("every replicate recomputes the weights from its own domain sizes", {
  skip_if_not_installed("survey")
  stack <- pml_stack()
  theta <- 0.4
  design <- pml_export(stack, theta = theta)
  components <- lapply(stack, function(component) {
    suppressWarnings(as_svrepdesign(component, mse = TRUE))
  })
  estimate <- function(w_a, w_b) {
    hand <- pml_by_hand(
      w_a,
      components$a$variables$in_b,
      w_b,
      components$b$variables$in_a,
      400,
      350,
      theta
    )
    sum(hand$a * components$a$variables$y) +
      sum(hand$b * components$b$variables$y)
  }
  base <- lapply(components, stats::weights, type = "sampling")
  full <- estimate(base$a, base$b)
  # In a frame's own columns only that frame's weights move.
  deviations <- c(
    apply(stats::weights(components$a, "analysis"), 2, function(w) {
      estimate(w, base$b)
    }),
    apply(stats::weights(components$b, "analysis"), 2, function(w) {
      estimate(base$a, w)
    })
  ) -
    full
  scales <- c(
    components$a$scale * components$a$rscales,
    components$b$scale * components$b$rscales
  )
  total <- survey::svytotal(~y, design)
  expect_equal(as.numeric(stats::coef(total)), full)
  expect_equal(as.numeric(stats::vcov(total)), sum(scales * deviations^2))
})

## T3. What it refuses

test_that("the estimator states what it needs of a stack", {
  skip_if_not_installed("survey")
  pop <- pml_population()
  expect_error(
    pml_export(pml_stack(frame_digest = "none")),
    class = "samplyr_error_survey_multiframe_sizes"
  )
  expect_error(
    pml_export(pml_stack(), theta = 1.5),
    class = "samplyr_error_survey_multiframe_theta"
  )
  pop$cluster <- rep(1:60, each = 10)
  clustered <- stack_frames(
    a = sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 10) |>
      add_stage() |>
      draw(n = 4) |>
      execute(pop[pop$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      draw(n = 90) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_error(
    pml_export(clustered),
    class = "samplyr_error_survey_multiframe_sizes"
  )
  # One stage of clusters records its clusters, not their units.
  one_stage_clusters <- stack_frames(
    a = sampling_design() |>
      cluster_by(cluster) |>
      draw(n = 10) |>
      execute(pop[pop$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      draw(n = 90) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_error(
    pml_export(one_stage_clusters),
    class = "samplyr_error_survey_multiframe_sizes"
  )
  # A sample that never reached the overlap leaves a domain unobserved.
  outside <- pop[pop$in_a & !pop$in_b, , drop = FALSE]
  no_overlap <- stack_frames(
    a = sampling_design() |> draw(n = 30) |> execute(outside, seed = 1),
    b = sampling_design() |>
      draw(n = 90) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_error(
    pml_export(no_overlap),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  pop$in_c <- pop$id > 500
  three <- stack_frames(
    a = sampling_design() |>
      draw(n = 60) |>
      execute(pop[pop$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      draw(n = 90) |>
      execute(pop[pop$in_b, , drop = FALSE], seed = 2),
    c = sampling_design() |>
      draw(n = 20) |>
      execute(pop[pop$in_c, , drop = FALSE], seed = 3),
    membership = c(a = "in_a", b = "in_b", c = "in_c"),
    key = id
  )
  expect_error(
    pml_export(three),
    "3 frames",
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  expect_error(
    as_svydesign(pml_stack(), estimator = "pml"),
    class = "samplyr_error_survey_argument"
  )
})

test_that("replicates that empty a domain of the estimator are refused", {
  skip_if_not_installed("survey")
  # Frame a alone holds ids 1 to 3, the overlap 4 to 6 and frame b alone
  # 7 to 9. A sample of a with one unit alone loses that domain in the
  # jackknife replicate that deletes it, and the estimator would divide by
  # a zero total there.
  pop <- data.frame(id = 1:9, in_a = 1:9 <= 6, in_b = 1:9 >= 4, y = 1:9)
  draw_a <- function(seed) {
    suppressMessages(execute(
      sampling_design() |> draw(n = 3),
      pop[pop$in_a, ],
      seed = seed
    ))
  }
  seed <- Find(function(s) sum(draw_a(s)$id <= 3) == 1L, 1:50)
  expect_false(is.null(seed))
  draw_b <- function(seed) {
    suppressMessages(execute(
      sampling_design() |> draw(n = 3),
      pop[pop$in_b, ],
      seed = seed
    ))
  }
  seed_b <- Find(
    function(s) any(draw_b(s)$id <= 6) && any(draw_b(s)$id > 6),
    101:150
  )
  expect_false(is.null(seed_b))
  stack <- stack_frames(
    a = draw_a(seed),
    b = draw_b(seed_b),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_error(
    pml_export(stack, type = "JK1"),
    "units of frame a alone",
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  withr::with_seed(1, {
    expect_error(
      pml_export(stack, type = "bootstrap"),
      class = "samplyr_error_survey_multiframe_unsupported"
    )
  })

  # Two units in every domain keep each of them in every jackknife
  # replicate.
  pop <- data.frame(id = 1:18, in_a = 1:18 <= 12, in_b = 1:18 >= 7, y = 1:18)
  both <- function(s) {
    a <- suppressMessages(execute(
      sampling_design() |> draw(n = 6),
      pop[pop$in_a, ],
      seed = s
    ))
    b <- suppressMessages(execute(
      sampling_design() |> draw(n = 6),
      pop[pop$in_b, ],
      seed = s + 1000
    ))
    list(a = a, b = b)
  }
  kept <- function(x) {
    sum(x$a$id <= 6) >= 2 &&
      sum(x$a$id > 6) >= 2 &&
      sum(x$b$id >= 13) >= 2 &&
      sum(x$b$id < 13) >= 2
  }
  seed <- Find(function(s) kept(both(s)), 1:200)
  expect_false(is.null(seed))
  samples <- both(seed)
  stack <- stack_frames(
    a = samples$a,
    b = samples$b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  se <- survey::SE(survey::svytotal(~y, pml_export(stack, type = "JK1")))
  expect_true(is.finite(se) && se > 0)
})
