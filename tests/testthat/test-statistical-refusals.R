test_that("deterministic zero allocations fail in validation, preview and execution", {
  frame <- data.frame(
    h = c("A", "B", rep("C", 101)),
    y = c(1000, 1000, rep(1, 101))
  )
  design <- sampling_design() |>
    stratify_by(h, alloc = "proportional") |>
    draw(n = 3)
  # Raised six calls down, the error still names the verb called.
  cnd <- expect_error(
    validate_frame(design, frame),
    class = "samplyr_error_zero_allocation"
  )
  expect_identical(condition_header(cnd), "validate_frame")
  cnd <- expect_error(
    frame_summary(design, frame),
    "must receive at least one unit",
    class = "samplyr_error_zero_allocation"
  )
  expect_identical(condition_header(cnd), "frame_summary")
  cnd <- expect_error(
    execute(design, frame),
    class = "samplyr_error_zero_allocation"
  )
  expect_identical(condition_header(cnd), "execute")
  repaired <- sampling_design() |>
    stratify_by(h, alloc = "proportional") |>
    draw(n = 3, min_n = 1)
  sample <- execute(repaired, frame, seed = 1)
  expect_setequal(sample$h, c("A", "B", "C"))
  expect_equal(sum(sample$.weight * sample$y), sum(frame$y))
})

test_that("certainty cannot exhaust the draw while leaving a noncertainty population", {
  frame <- data.frame(id = 1:5, mos = c(100, 100, 1, 1, 1))
  for (overflow in c("error", "allow")) {
    design <- sampling_design() |>
      draw(
        n = 2,
        method = "pps_brewer",
        mos = mos,
        certainty_size = 50,
        certainty_overflow = overflow
      )
    expect_error(
      validate_frame(design, frame),
      class = "samplyr_error_certainty_zero_probability"
    )
    expect_error(
      execute(design, frame),
      class = "samplyr_error_certainty_zero_probability"
    )
    expect_error(
      exante_expectation(design, frame, key = id),
      "zero inclusion probability",
      class = "samplyr_error_certainty_zero_probability"
    )
  }
  census <- sampling_design() |>
    draw(
      n = 2,
      method = "pps_brewer",
      mos = mos,
      certainty_size = 1,
      certainty_overflow = "allow"
    ) |>
    execute(frame)
  expect_equal(census$.weight, rep(1, 5))
})

test_that("occasion and phase exports use current observations including missing values", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:40, y = 1, label = "old")
  schedule <- data.frame(
    panel = c(1L, 2L, 1L, 2L),
    period = c(1L, 1L, 2L, 2L),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  master <- sampling_design() |>
    draw(n = 20) |>
    execute(frame, seed = 12, panels = schedule)
  occasion <- execute(master, period = 2)
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 20) |>
    execute(frame, seed = 12)
  phase2 <- sampling_design() |> draw(n = 10) |> execute(phase1, seed = 13)
  for (case in list(list(occasion, "full"), list(phase2, NULL))) {
    s <- case[[1]]
    s$y <- 100 + s$id
    s$y[2] <- NA_real_
    s$label <- factor(rep("new", nrow(s)))
    s$new_measure <- s$id^2
    s$.active <- "reported"
    # Row order must not determine which observation replaces an old value.
    s <- s[nrow(s):1, ]
    fit <- as_svydesign(s, method = case[[2]])
    out <- fit$phase1$sample$variables
    at <- match(out$id, s$id)
    expect_equal(out$y, s$y[at])
    # The phase-2 factor keeps its values and gains the phase-1 levels.
    expect_s3_class(out$label, "factor")
    expect_identical(as.character(out$label), as.character(s$label[at]))
    expect_equal(out$new_measure, s$new_measure[at])
    expect_equal(out$.active, s$.active[at])
    # Phase-1 rows outside phase 2 keep their phase-1 values.
    full <- fit$phase1$full$variables
    outside <- !full$id %in% s$id
    expect_true(any(outside))
    expect_identical(
      as.character(full$label[outside]),
      rep("old", sum(outside))
    )
    expect_identical(full$y[outside], rep(1, sum(outside)))
    expect_equal(
      unname(coef(suppressWarnings(
        survey::svytotal(~y, fit, na.rm = TRUE),
        classes = "simpleWarning"
      ))),
      sum(s$.weight * s$y, na.rm = TRUE)
    )
  }
  # The ultimate-cluster export of an occasion is built on its rows.
  occasion$y <- 100 + occasion$id
  occasion$y[2] <- NA_real_
  out <- as_svydesign(occasion)$variables
  expect_equal(out$y[match(occasion$id, out$id)], occasion$y)

  expect_equal(master$y, rep(1, 20))
  expect_equal(phase1$y, rep(1, 20))
})

test_that("random empty Poisson realizations remain valid", {
  frame <- data.frame(id = 1:10, u = rep(.99, 10))
  sample <- sampling_design() |>
    draw(frac = .01, method = "bernoulli", prn = u, on_empty = "silent") |>
    execute(frame)
  expect_equal(nrow(sample), 0L)
})

test_that("two-phase export cannot silently use fixed-size Poisson variance", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:40, y = 1)
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 20) |>
    execute(frame, seed = 12)
  phase2 <- sampling_design() |>
    draw(frac = .5, method = "bernoulli") |>
    execute(phase1, seed = 13)
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_poisson")
})

test_that("a phase 2 drawn with replacement is rejected with any hits", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:20, y = 1)
  phase1 <- sampling_design() |> draw(n = 8) |> execute(frame, seed = 2)
  wr <- sampling_design() |> draw(n = 4, method = "srswr")
  repeated <- execute(wr, phase1, seed = 1)
  distinct <- execute(wr, phase1, seed = 3)
  expect_true(anyDuplicated(repeated$.phase1_row) > 0L)
  expect_false(anyDuplicated(distinct$.phase1_row) > 0L)
  for (s in list(repeated, distinct)) {
    for (method in c("full", "approx", "simple")) {
      expect_error(
        as_svydesign(s, method = method),
        class = "samplyr_error_twophase_phase2_wr"
      )
    }
    rows <- variance_estimators(s, phase1)
    expect_identical(rows$status[1], "unsupported")
    expect_identical(rows$class[1], "samplyr_error_twophase_phase2_wr")
  }
  # More draws than phase-1 rows, and a declared phase-1 identifier.
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 4) |>
    execute(frame, seed = 2)
  more <- sampling_design() |>
    draw(n = 20, method = "srswr") |>
    execute(phase1, seed = 3)
  expect_error(as_svydesign(more), class = "samplyr_error_twophase_phase2_wr")
  # Complete phase-1 clusters drawn with replacement.
  villages <- expand.grid(hh = 1:3, v = 1:10)
  villages$y <- 1
  phase1 <- sampling_design() |>
    cluster_by(v) |>
    draw(n = 5) |>
    execute(villages, seed = 1)
  phase2 <- sampling_design() |>
    cluster_by(v) |>
    draw(n = 3, method = "srswr") |>
    execute(phase1, seed = 4)
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_phase2_wr")

  # Oracle: a constant outcome has a fixed total, 4 rows of weight 5.
  phase1 <- sampling_design() |> draw(n = 8) |> execute(frame, seed = 2)
  wor <- sampling_design() |> draw(n = 4) |> execute(phase1, seed = 1)
  total <- survey::svytotal(~y, as_svydesign(wor))
  expect_equal(unname(coef(total)), 20)
  expect_equal(unname(survey::SE(total)), 0, ignore_attr = TRUE)
})

test_that("a Poisson phase is rejected before the phases are linked", {
  skip_if_not_installed("survey")
  # Neither phase declares a shared identifier, so the link would fail too.
  frame <- data.frame(psu = rep(1:10, each = 8), id = 1:80, y = 1)
  phase1 <- sampling_design() |>
    draw(frac = 0.5, method = "bernoulli") |>
    execute(frame, seed = 3)
  phase2 <- sampling_design() |> draw(n = 10) |> execute(phase1, seed = 4)
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_poisson")

  # A later Poisson stage is a Poisson phase too, which RWYB cannot take.
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli") |>
    execute(frame, seed = 3)
  phase2 <- sampling_design() |> draw(n = 10) |> execute(phase1, seed = 4)
  expect_error(as_svydesign(phase2), class = "samplyr_error_twophase_poisson")
})
