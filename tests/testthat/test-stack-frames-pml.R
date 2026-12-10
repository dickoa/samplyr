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

## The estimator from its definition (Skinner and Rao 1996, sec. 3; Lohr
## 2009, eq. 6): on the ratio weights, the overlap size is the smaller root
## of the quadratic, found here by `polyroot()`.
pml_by_hand <- function(
  w_a,
  ov_a,
  w_b,
  ov_b,
  size_a,
  size_b,
  theta,
  ratio = TRUE
) {
  # Skinner and Rao (1996, sec. 3) scale each frame's weights to its size.
  # `ratio = FALSE` keeps the weights as given, to show what a fixture
  # would do without that step.
  if (ratio) {
    w_a <- w_a * size_a / sum(w_a)
    w_b <- w_b * size_b / sum(w_b)
  }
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
  suppressWarnings(
    as_svrepdesign(stack, estimator = "pml", ...),
    classes = "samplyr_warning_replicate_wr_first_stage"
  )
}

## Frame A, of 210 units, is drawn with unequal probabilities, so its
## weights need not sum to its size. Frame B holds 540 units.
pml_pps_stack <- function() {
  pop <- withr::with_seed(11, {
    pop <- data.frame(id = 1:600, in_a = 1:600 <= 210, in_b = 1:600 > 60)
    pop$mos <- ifelse(pop$in_a, stats::rlnorm(600, 0, 1.2), 1)
    pop$y <- 10 * pop$mos + stats::rnorm(600)
    pop
  })
  suppressMessages(
    stack_frames(
      a = sampling_design() |>
        draw(n = 30, method = "pps_brewer", mos = mos) |>
        execute(pop[pop$in_a, ], seed = 42),
      b = sampling_design() |>
        draw(n = 60) |>
        execute(pop[pop$in_b, ], seed = 1042),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    classes = "samplyr_message_certainty_selected"
  )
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
  # Lohr (2009, eq. 7), with each frame's estimate of the overlap size on
  # its ratio weights, N times the ratio of overlap units to all units,
  # whose replicate variance survey::svyratio() gives.
  overlap_variance <- function(rep, flag, size) {
    rep <- stats::update(
      rep,
      .overlap = as.numeric(rep$variables[[flag]]),
      .one = 1
    )
    size^2 * as.numeric(stats::vcov(survey::svyratio(~.overlap, ~.one, rep)))
  }
  alone <- function(component, flag, size) {
    size * sum(component$.weight[!component[[flag]]]) / sum(component$.weight)
  }
  cases <- list(
    srswor = list(stack = pml_stack(), sizes = c(400, 350)),
    pps = list(stack = pml_pps_stack(), sizes = c(210, 540))
  )
  checked <- character()
  for (case in names(cases)) {
    stack <- cases[[case]]$stack
    sizes <- cases[[case]]$sizes
    design <- withr::with_seed(1, pml_export(stack))
    # The same seed gives the replicates the export drew, frame by frame.
    reps <- withr::with_seed(1, {
      lapply(stack, function(component) {
        suppressWarnings(
          as_svrepdesign(component, mse = TRUE),
          classes = "samplyr_warning_replicate_wr_first_stage"
        )
      })
    })
    v_a <- overlap_variance(reps$a, "in_b", sizes[[1]])
    v_b <- overlap_variance(reps$b, "in_a", sizes[[2]])
    alone_a <- alone(stack$a, "in_b", sizes[[1]])
    alone_b <- alone(stack$b, "in_a", sizes[[2]])
    expected <- alone_a *
      sizes[[2]] *
      v_b /
      (alone_a * sizes[[2]] * v_b + alone_b * sizes[[1]] * v_a)
    expect_equal(attr(design, "samplyr_frame_stack")$theta, expected)
    expect_gt(expected, 0)
    expect_lt(expected, 1)
    checked <- c(checked, case)
  }
  expect_setequal(checked, c("srswor", "pps"))
})

test_that("every replicate recomputes the weights from its own domain sizes", {
  skip_if_not_installed("survey")
  theta <- 0.4
  cases <- list(
    srswor = list(stack = pml_stack(), sizes = c(400, 350)),
    pps = list(stack = pml_pps_stack(), sizes = c(210, 540))
  )
  checked <- character()
  for (case in names(cases)) {
    stack <- cases[[case]]$stack
    sizes <- cases[[case]]$sizes
    design <- withr::with_seed(1, pml_export(stack, theta = theta))
    components <- withr::with_seed(1, {
      lapply(stack, function(component) {
        suppressWarnings(
          as_svrepdesign(component, mse = TRUE),
          classes = "samplyr_warning_replicate_wr_first_stage"
        )
      })
    })
    estimate <- function(w_a, w_b) {
      hand <- pml_by_hand(
        w_a,
        components$a$variables$in_b,
        w_b,
        components$b$variables$in_a,
        sizes[[1]],
        sizes[[2]],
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
    checked <- c(checked, case)
  }
  expect_setequal(checked, c("srswor", "pps"))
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
    execute(
      sampling_design() |> draw(n = 3),
      pop[pop$in_a, ],
      seed = seed
    )
  }
  seed <- Find(function(s) sum(draw_a(s)$id <= 3) == 1L, 1:50)
  expect_false(is.null(seed))
  draw_b <- function(seed) {
    execute(
      sampling_design() |> draw(n = 3),
      pop[pop$in_b, ],
      seed = seed
    )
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
    a <- execute(
      sampling_design() |> draw(n = 6),
      pop[pop$in_a, ],
      seed = s
    )
    b <- execute(
      sampling_design() |> draw(n = 6),
      pop[pop$in_b, ],
      seed = s + 1000
    )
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

test_that("a frame drawn with unequal probabilities keeps every weight positive", {
  skip_if_not_installed("survey")
  stack <- pml_pps_stack()
  # The fixture reaches the case: frame A's weights overshoot its 210
  # units, and on those weights as given the root passes 210.
  expect_gt(sum(stack$a$.weight), 210)
  plain <- pml_by_hand(
    stack$a$.weight,
    stack$a$in_b,
    stack$b$.weight,
    stack$b$in_a,
    210,
    540,
    0.8,
    ratio = FALSE
  )
  expect_gt(plain$overlap, 210)
  for (theta in c(0.5, 0.8)) {
    design <- withr::with_seed(1, pml_export(stack, theta = theta))
    # Oracle: the definition by polyroot() on the ratio weights (rung 1).
    hand <- pml_by_hand(
      stack$a$.weight,
      stack$a$in_b,
      stack$b$.weight,
      stack$b$in_a,
      210,
      540,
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
    expect_gt(hand$overlap, 0)
    expect_lt(hand$overlap, 210)
    expect_true(all(weights > 0))
    expect_equal(sum(weights[variables$in_a]), 210)
    expect_equal(sum(weights[variables$in_b]), 540)
    replicates <- stats::weights(design, "analysis")
    expect_true(all(replicates >= 0))
    expect_equal(range(colSums(replicates[variables$in_a, ])), c(210, 210))
    expect_equal(range(colSums(replicates[variables$in_b, ])), c(540, 540))
  }
})

test_that("the root stays inside both frame sizes whatever the weights", {
  # Invariant sweep: for any positive weights in the four domains and theta
  # inside (0, 1), the overlap estimate lies in (0, min(N_A, N_B)), no
  # factor is negative and each frame's units sum to its size.
  frame <- rep(1:2, each = 4)
  overlap <- rep(c(FALSE, FALSE, TRUE, TRUE), 2)
  plain_beyond <- 0L
  withr::with_seed(3, {
    for (i in 1:500) {
      sizes <- stats::runif(2, 10, 1000)
      w <- matrix(stats::rlnorm(8, 0, 2), ncol = 1L)
      # Weights that total anywhere from a tenth to ten times the size.
      for (q in 1:2) {
        r <- frame == q
        w[r] <- w[r] * sizes[[q]] * 10^stats::runif(1, -1, 1) / sum(w[r])
      }
      theta <- stats::runif(1)
      f <- multiframe_pml_factors(w, frame, overlap, sizes, theta)$factor
      expect_true(all(c(f$a, f$b) > 0))
      expect_true(all(c(f$ab_a, f$ab_b) >= 0))
      out <- drop(multiframe_pml_weights(w, frame, overlap, sizes, theta))
      in_a <- frame == 1L | overlap
      in_b <- frame == 2L | overlap
      expect_equal(sum(out[in_a]), sizes[[1]])
      expect_equal(sum(out[in_b]), sizes[[2]])
      x <- sizes[[1]] + sizes[[2]] - sum(out)
      expect_gt(x, 0)
      expect_lt(x, min(sizes))
      # The same weights as given, the root of Lohr (2009, eq. 6).
      plain_beyond <- plain_beyond +
        (pml_by_hand(
          w[1:4],
          overlap[1:4],
          w[5:8],
          overlap[5:8],
          sizes[[1]],
          sizes[[2]],
          theta,
          ratio = FALSE
        )$overlap >=
          min(sizes))
    }
  })
  # The sweep holds weights on which the root as given would pass a size.
  expect_gt(plain_beyond, 0L)
})

test_that("a theta of 0 or 1 that leaves a frame's own units without weight is refused", {
  skip_if_not_installed("survey")
  # Frame A holds 20 units, 10 of them in frame B's 90. At theta = 0 the
  # overlap estimate is min(N_A, N_ab^B), so a sample of B with two or more
  # overlap units in nine gives N_ab^B >= 20 = N_A.
  pop <- data.frame(id = 1:100, in_a = 1:100 <= 20, in_b = 1:100 > 10)
  pop$y <- pop$id
  sample_a <- execute(
    sampling_design() |> draw(n = 8),
    pop[pop$in_a, ],
    seed = 1
  )
  draw_b <- function(seed) {
    execute(
      sampling_design() |> draw(n = 9),
      pop[pop$in_b, ],
      seed = seed
    )
  }
  seed <- Find(function(s) sum(draw_b(s)$in_a) >= 2L, 101:200)
  expect_false(is.null(seed))
  expect_true(any(sample_a$in_b) && any(!sample_a$in_b))
  stack <- stack_frames(
    a = sample_a,
    b = draw_b(seed),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  hand <- pml_by_hand(
    stack$a$.weight,
    stack$a$in_b,
    stack$b$.weight,
    stack$b$in_a,
    20,
    90,
    0
  )
  expect_equal(hand$overlap, 20)
  cnd <- expect_error(
    pml_export(stack, theta = 0, type = "JK1"),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  expect_match(conditionMessage(cnd), "the full sample", fixed = TRUE)
  design <- pml_export(stack, theta = 0.5, type = "JK1")
  expect_true(all(stats::weights(design, "sampling") > 0))

  # A full sample inside the sizes, and one replicate column in which
  # frame B's overlap estimate, 40 * 20 / 30, passes N_A = 10.
  frame <- rep(1:2, each = 4)
  overlap <- rep(c(FALSE, FALSE, TRUE, TRUE), 2)
  weights <- c(2.5, 2.5, 2.5, 2.5, 15, 15, 2.5, 2.5)
  replicates <- cbind(weights, c(2.5, 2.5, 2.5, 2.5, 5, 5, 10, 10))
  expect_null(check_pml_positive(
    weights,
    replicates[, 1, drop = FALSE],
    frame,
    overlap,
    c(10, 40),
    0
  ))
  cnd <- expect_error(
    check_pml_positive(weights, replicates, frame, overlap, c(10, 40), 0),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  expect_match(conditionMessage(cnd), "1 replicate", fixed = TRUE)
})
