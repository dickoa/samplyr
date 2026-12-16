## The cube with replacement

cube_wr_frame <- function() {
  withr::with_seed(2, {
    frame <- data.frame(
      id = 1:60,
      g = rep(c("a", "b"), 30),
      size = round(stats::rlnorm(60, 0, 0.8) * 8) / 8 + 0.25
    )
    frame$x <- frame$size * stats::runif(60, 0.6, 1.4)
    frame$y <- 3 * frame$x + stats::rnorm(60)
    frame
  })
}

cube_wr_design <- function(n = 40) {
  sampling_design() |> draw(n = n, method = "cube_wr", mos = size, aux = x)
}

## The replicate variance of the total of y, exact for the form.
cube_wr_variance <- function(s, ...) {
  rep <- as_svrepdesign(
    s,
    type = "gen_boot",
    variance_options = list(exact_vcov = TRUE, ...)
  )
  as.numeric(stats::vcov(survey::svytotal(~y, rep)))
}

## The hits beyond the integer part of each unit's expected hits, one value
## of z = y / mu per hit, and the balancing columns over mu. The integer part
## of mu within rounding of a whole number is that number.
whole_by_hand <- function(mu) floor(mu + 1e-12 * pmax(1, mu))

extra_hits_by_hand <- function(id, mu, y, x) {
  hits <- tabulate(id, length(mu))
  extra <- rep(seq_along(mu), pmax(hits - whole_by_hand(mu), 0))
  list(
    z = (y / mu)[extra],
    a = cbind(1, (x / mu)[extra]),
    all = (y / mu)[rep(seq_along(mu), hits)]
  )
}

wr_draws_by_hand <- function(z) {
  m <- length(z)
  m / (m - 1) * sum((z - mean(z))^2)
}

residuals_by_hand <- function(z, a) {
  fit <- stats::lm.fit(a, z)
  length(z) / (length(z) - fit$rank) * sum(fit$residuals^2)
}

## T1. The draw

test_that("a unit receives at least the integer part of its expected hits", {
  frame <- cube_wr_frame()
  mu <- 40 * frame$size / sum(frame$size)
  expect_gt(max(mu), 2)
  above <- 0L
  for (seed in 1:20) {
    s <- execute(cube_wr_design(), frame, seed = seed)
    hits <- tabulate(s$id, 60)
    expect_identical(nrow(s), 40L)
    expect_true(all(hits >= whole_by_hand(mu)))
    expect_equal(s$.weight, 1 / mu[s$id])
    expect_identical(s$.draw_1, seq_len(40L))
    expect_identical(unique(s$.fpc_1), Inf)
    above <- above + sum(hits > ceiling(mu - 1e-9))
  }
  # The draw is not of minimum replacement: a unit can pass the ceiling.
  expect_gt(above, 0L)
})

test_that("integer expected hits are assigned exactly, and n can exceed the frame size", {
  frame <- data.frame(
    id = 1:4,
    size = c(4, 4, 2, 2),
    x = c(1, 5, 2, 3),
    y = c(3, 8, 1, 6)
  )
  s <- sampling_design() |>
    draw(n = 12, method = "cube_wr", mos = size, aux = x) |>
    execute(frame, seed = 1)
  expect_identical(tabulate(s$id, 4), c(4L, 4L, 2L, 2L))
  skip_if_not_installed("survey")
  # Nothing is random, so the variance is zero.
  expect_equal(cube_wr_variance(s), 0)
})

test_that("strata are drawn separately and each receives its hits", {
  frame <- cube_wr_frame()
  s <- sampling_design() |>
    stratify_by(g) |>
    draw(n = c(a = 12, b = 18), method = "cube_wr", mos = size, aux = x) |>
    execute(frame, seed = 1)
  expect_identical(as.vector(table(s$g)), c(12L, 18L))
  for (level in c("a", "b")) {
    in_g <- frame$g == level
    take <- if (level == "a") 12 else 18
    mu <- take * frame$size[in_g] / sum(frame$size[in_g])
    rows <- s$g == level
    expect_equal(s$.weight[rows], 1 / mu[match(s$id[rows], frame$id[in_g])])
  }
})

## T2. What the design does not support

test_that("arguments the draw does not take are refused", {
  refuse <- function(...) {
    expect_error(
      draw(sampling_design(), n = 20, method = "cube_wr", mos = size, ...),
      class = "samplyr_error_draw_method_argument"
    )
  }
  refuse(spread = c(x, y))
  refuse(prn = x)
  refuse(certainty_size = 5)
})

test_that("every unit must be selected at a stage below cube_wr", {
  frame <- data.frame(
    ea = rep(1:20, each = 3),
    hh = 1:60,
    size = rep(rep(c(6, 2, 1, 1), 5), each = 3),
    y = (1:60) %% 7
  )
  first <- function() {
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 12, method = "cube_wr", mos = size)
  }
  sampled <- first() |> add_stage() |> draw(n = 2)
  expect_error(
    execute(sampled, frame, seed = 1),
    class = "samplyr_error_draw_method_argument"
  )
  expect_snapshot(execute(sampled, frame, seed = 1), error = TRUE)
  whole <- first() |> add_stage() |> draw(frac = 1)
  s <- execute(whole, frame, seed = 1)
  expect_identical(nrow(s), 36L)
  skip_if_not_installed("survey")
  # Oracle: the extra hits of the clusters, on the cluster totals over mu.
  ea <- frame[!duplicated(frame$ea), ]
  mu <- 12 * ea$size / sum(ea$size)
  totals <- as.numeric(tapply(frame$y, frame$ea, sum))
  hit <- s$ea[!duplicated(s$.draw_1)]
  hand <- extra_hits_by_hand(hit, mu, totals, rep(0, 20))
  expect_gt(length(hand$z), 1L)
  expect_equal(cube_wr_variance(s), wr_draws_by_hand(hand$z))
})

## T3. The two forms

## Oracle: the formulas written above, from the frame and the hits.
test_that("the extra hits are read as draws, or on their residuals", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- cube_wr_frame()
  mu <- 40 * frame$size / sum(frame$size)
  several <- 0L
  for (seed in 1:8) {
    s <- execute(cube_wr_design(), frame, seed = seed, frame_digest = "full")
    hand <- extra_hits_by_hand(s$id, mu, frame$y, frame$x)
    several <- several +
      sum(tabulate(s$id, 60) - whole_by_hand(mu) > 1L)
    expect_equal(
      cube_wr_variance(s),
      wr_draws_by_hand(hand$z),
      info = paste("seed", seed)
    )
    expect_equal(
      cube_wr_variance(s, balanced = "deville_tille"),
      residuals_by_hand(hand$z, hand$a),
      info = paste("seed", seed)
    )
    # Reading every hit as a draw is another number.
    expect_false(isTRUE(all.equal(
      wr_draws_by_hand(hand$all),
      wr_draws_by_hand(hand$z),
      tolerance = 0.01
    )))
  }
  # Some unit has several hits beyond its integer part.
  expect_gt(several, 0L)
  s <- execute(cube_wr_design(), frame, seed = 1, frame_digest = "full")
  fay <- as_svrepdesign(
    s,
    type = "fay_gen_rep",
    variance_options = list(balanced = "deville_tille")
  )
  hand <- extra_hits_by_hand(s$id, mu, frame$y, frame$x)
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, fay))),
    residuals_by_hand(hand$z, hand$a)
  )
  record <- attr(fay, "samplyr_replication")
  expect_null(record$minimum_replacement)
  expect_identical(record$single_extra_hit_strata, 0L)
  # The rows in another order give the same forms.
  shuffled <- withr::with_seed(1, s[sample(nrow(s)), ])
  expect_equal(
    cube_wr_variance(shuffled, balanced = "deville_tille"),
    residuals_by_hand(hand$z, hand$a)
  )
})

## Unit 1 has 1 - 5e-10 expected hits, so its integer part is 0 and all of its
## hits are random. The export read it as one booked hit, which gave 1.78 for
## 45.78 on seed 1 and stopped with an error on the draws that hit it twice.
test_that("a fractional part near one stays a fractional part", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:4,
    size = c(1 - 5e-10, 0.75, 0.75, 0.5 + 5e-10),
    y = c(2, 7, 1, 4)
  )
  # The sizes sum to the sample size, so they are the expected hits.
  mu <- frame$size
  expect_equal(sum(mu), 3)
  expect_identical(whole_by_hand(mu), c(0, 0, 0, 0))
  design <- sampling_design() |> draw(n = 3, method = "cube_wr", mos = size)
  hits1 <- integer(0)
  for (seed in 1:12) {
    s <- execute(design, frame, seed = seed, frame_digest = "full")
    expect_equal(s$.weight, 1 / mu[s$id])
    fay <- as_svrepdesign(s, type = "fay_gen_rep")
    expect_equal(
      as.numeric(stats::vcov(survey::svytotal(~y, fay))),
      wr_draws_by_hand(frame$y[s$id] / mu[s$id]),
      info = paste("seed", seed)
    )
    hits1 <- c(hits1, sum(s$id == 1L))
  }
  # Unit 1 took one hit and two, the two readings the export got wrong.
  expect_true(all(c(1L, 2L) %in% hits1))
})

test_that("a draw without balancing variables has one form", {
  skip_if_not_installed("survey")
  frame <- cube_wr_frame()
  s <- sampling_design() |>
    draw(n = 40, method = "cube_wr", mos = size) |>
    execute(frame, seed = 3, frame_digest = "full")
  expect_equal(
    cube_wr_variance(s, balanced = "deville_tille"),
    cube_wr_variance(s)
  )
})

test_that("a stratum with one extra hit reads every hit as a draw", {
  skip_if_not_installed("survey")
  # Stratum "a" has expected hits 1.5, 1.5, 1.5 and 0.5, so two hits beyond
  # the integer parts. Stratum "b" has 1.25 and 0.75, so one.
  frame <- data.frame(
    id = 1:6,
    g = rep(c("a", "b"), c(4, 2)),
    size = c(1.5, 1.5, 1.5, 0.5, 1.25, 0.75),
    x = c(1, 3, 2, 6, 5, 4),
    y = c(4, 9, 2, 5, 7, 8)
  )
  design <- sampling_design() |>
    stratify_by(g) |>
    draw(n = c(a = 5, b = 2), method = "cube_wr", mos = size)
  s <- execute(design, frame, seed = 1, frame_digest = "full")
  z <- s$y * s$.weight
  in_b <- s$g == "b"
  hand_a <- extra_hits_by_hand(
    s$id[!in_b],
    frame$size[1:4],
    frame$y[1:4],
    frame$x[1:4]
  )
  expect_length(hand_a$z, 2L)
  expect_equal(
    cube_wr_variance(s),
    wr_draws_by_hand(hand_a$z) + wr_draws_by_hand(z[in_b])
  )
  rep <- as_svrepdesign(s, type = "fay_gen_rep")
  expect_identical(attr(rep, "samplyr_replication")$single_extra_hit_strata, 1L)
})

## T4. What the exports do not support or approximate

test_that("the forms and exports that do not apply are refused", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- cube_wr_frame()
  s <- execute(cube_wr_design(), frame, seed = 1, frame_digest = "full")
  expect_error(
    as_svrepdesign(
      s,
      type = "gen_boot",
      variance_options = list(balanced = "landing", frame = frame)
    ),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_error(
    joint_expectation(s),
    class = "samplyr_error_joint_method_unsupported"
  )
  expect_error(
    as_svrepdesign(s, type = "rwyb"),
    class = "samplyr_error_rwyb_method"
  )
  # Two extra hits cannot satisfy a size and a balancing constraint.
  few <- sampling_design() |>
    draw(n = 5, method = "cube_wr", mos = size, aux = x) |>
    execute(
      data.frame(
        id = 1:4,
        size = c(1.5, 1.5, 1.5, 0.5),
        x = c(1, 3, 2, 6),
        y = c(4, 9, 2, 5)
      ),
      seed = 1,
      frame_digest = "full"
    )
  expect_error(
    cube_wr_variance(few, balanced = "deville_tille"),
    class = "samplyr_error_variance_balanced_rank"
  )
  # A sample that lost its balancing column has no residual form.
  expect_error(
    cube_wr_variance(dplyr::select(s, -x), balanced = "deville_tille"),
    class = "samplyr_error_variance_columns_missing"
  )
  expect_equal(cube_wr_variance(dplyr::select(s, -x)), cube_wr_variance(s))
})

test_that("the report agrees with what each export raises", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- cube_wr_frame()
  design <- cube_wr_design()
  s <- execute(design, frame, seed = 1, frame_digest = "full")
  report <- variance_estimators(design, frame)
  types <- c(
    JK1 = "Jackknife (JK1)",
    bootstrap = "Bootstrap",
    subbootstrap = "Rescaled bootstrap",
    mrbbootstrap = "Multistage rescaled bootstrap",
    rwyb = "Rao-Wu-Yue-Beaumont bootstrap",
    gen_boot = "Generalized bootstrap",
    fay_gen_rep = "Fay's generalized replication"
  )
  checked <- character(0)
  for (type in names(types)) {
    row <- report[report$estimator == types[[type]], ]
    outcome <- tryCatch(
      {
        suppressWarnings(
          as_svrepdesign(s, type = type),
          classes = "samplyr_warning_replicate_wr_first_stage"
        )
        "ok"
      },
      samplyr_error = function(e) class(e)[1L]
    )
    if (identical(row$status, "unsupported")) {
      expect_identical(outcome, row$class, label = type)
    } else {
      expect_identical(outcome, "ok", label = type)
      # Every export of this draw is an approximation.
      expect_identical(row$status, "approximate", label = type)
    }
    checked <- c(checked, type)
  }
  expect_setequal(checked, names(types))
  linear <- report[report$estimator == "Taylor linearization", ]
  expect_identical(linear$status, "approximate")
  expect_s3_class(as_svydesign(s), "survey.design2")
})

## T5. The record of the design

test_that("a design file and a replay keep the method and the hits", {
  frame <- cube_wr_frame()
  s <- execute(cube_wr_design(), frame, seed = 4, frame_digest = "full")
  path <- withr::local_tempfile(fileext = ".json")
  write_design(s, path, frame = frame)
  design <- read_design(path)
  expect_identical(design$stages[[1]]$draw_spec$method, "cube_wr")
  replayed <- replay_design(design, frame)
  expect_identical(as.data.frame(replayed)$id, as.data.frame(s)$id)
  expect_identical(replayed$.weight, s$.weight)
})

test_that("the first-stage warning names the requested replicate type", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:8,
    size = c(30, 3, 5, 2, 6, 4, 10, 12),
    y = 1:8
  )
  s <- sampling_design() |>
    draw(n = 6, method = "cube_wr", mos = size) |>
    execute(frame, seed = 3)
  warned <- expect_warning(
    as_svrepdesign(s, type = "bootstrap", replicates = 10),
    class = "samplyr_warning_replicate_wr_first_stage"
  )
  expect_match(
    gsub("\\s+", " ", conditionMessage(warned)),
    "Under \"bootstrap\", as in `as_svydesign()`, the hits are treated",
    fixed = TRUE
  )
})
