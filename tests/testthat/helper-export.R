# Shared checks for the export tests: exported weights equal `.weight`,
# the total equals sum(.weight * y) and the reference, the variance equals the
# reference variance, and the design has the expected number of stages.

# survey keeps the per-stage cluster identifiers as the columns of `$cluster`.
# A twophase2 object contains one design per phase, so it reports two counts.
export_stage_count <- function(svy) {
  if (inherits(svy, "twophase2")) {
    return(c(
      NCOL(svy$phase1$sample$cluster),
      NCOL(svy$phase2$cluster)
    ))
  }
  NCOL(svy$cluster)
}

expect_export_invariants <- function(
  svy,
  sample,
  y,
  reference = NULL,
  stages = NULL,
  tolerance = 1e-8
) {
  f <- stats::reformulate(y)
  total <- survey::svytotal(f, svy)
  df <- as.data.frame(sample)

  # A replicate design returns replicate weights unless asked for sampling ones.
  w <- if (inherits(svy, "svyrep.design")) {
    stats::weights(svy, type = "sampling")
  } else {
    stats::weights(svy)
  }
  expect_equal(unname(w), unname(df$.weight))
  expect_equal(unname(coef(total)), sum(df$.weight * df[[y]]))

  if (!is.null(reference)) {
    # A survey design is also a list, so the reference is recognized by names.
    ref <- if (setequal(names(reference), c("total", "variance"))) {
      reference
    } else {
      ref_total <- survey::svytotal(f, reference)
      list(
        total = unname(coef(ref_total)),
        variance = unname(vcov(ref_total))[1, 1]
      )
    }
    expect_equal(unname(coef(total)), ref$total, tolerance = tolerance)
    expect_equal(
      unname(vcov(total))[1, 1],
      ref$variance,
      tolerance = tolerance
    )
  }
  if (!is.null(stages)) {
    expect_identical(as.integer(export_stage_count(svy)), as.integer(stages))
  }
  invisible(total)
}

# Monte Carlo ratio of the mean estimated variance of a total to its
# empirical variance, over fixed seeds, so the result is deterministic.
# `export` turns a sample into an exported design.
mc_variance_ratio <- function(design, frame, y, reps, export, seed0 = 1000L) {
  f <- stats::reformulate(y)
  draws <- vapply(
    seq_len(reps),
    function(r) {
      # The designs contain certainty units on purpose, reported on every run.
      s <- withCallingHandlers(
        execute(design, frame, seed = seed0 + r),
        samplyr_message_certainty_selected = function(m) {
          invokeRestart("muffleMessage")
        }
      )
      t <- survey::svytotal(f, export(s))
      c(unname(coef(t)), unname(vcov(t))[1, 1])
    },
    numeric(2)
  )
  est <- draws[1, ]
  list(
    ratio = mean(draws[2, ]) / stats::var(est),
    bias_z = (mean(est) - sum(frame[[y]])) / (stats::sd(est) / sqrt(reps))
  )
}

# A phase 2 drawn across the phase-1 units warns at export. The warning is
# asserted in test-export-twophase.R, so tests about something else mute it.
# For a test about something else, a known overstatement of `method =
# "approx"` and `"simple"` when phase 2 subsamples inside phase-1 units.
quiet_approx <- function(expr) {
  withCallingHandlers(
    expr,
    samplyr_warning_twophase_approximation = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

quiet_across <- function(expr) {
  withCallingHandlers(
    expr,
    samplyr_warning_twophase_across_units = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

## Two-phase and occasion export keep every stage's strata
#
# Stratum means 100 apart make a pooled phase move the total, not only the
# variance. Each reference is a hand-written survey::twophase() call.

twophase_strata_population <- function(n_psu = 12) {
  pop <- expand.grid(person = 1:20, h = 1:2, psu = seq_len(n_psu))
  pop$id <- seq_len(nrow(pop))
  pop$y <- 100 * pop$h + pop$person + pop$psu
  pop$g <- rep(c("u", "v"), length.out = nrow(pop))
  pop
}

## The pps argument

pps_fixture <- function() {
  set.seed(1)
  frame <- data.frame(psu = rep(1:30, each = 4))
  frame$eid <- seq_len(nrow(frame))
  frame$x <- rep(round(stats::runif(30, 2, 20)), each = 4)
  frame$y <- stats::rnorm(nrow(frame), 10) + frame$x
  frame
}

## Cluster order in the Taylor exports

# The original, reversed and shuffled rows of a sample.
row_orders <- function(n) {
  set.seed(7)
  list(original = seq_len(n), reversed = rev(seq_len(n)), shuffled = sample(n))
}

# Taylor variance of a total from its definition. Each stage adds, over its
# strata, m / (m - 1) sum_i (1 - pi_i) (t_i - mean(t))^2, with t_i the
# weighted total of unit i, and the stages below unit i enter with weight
# pi_i. Totals and probabilities are matched by unit, never by position.
reference_taylor_variance <- function(design, y) {
  x <- y / design$prob
  pi <- as.matrix(design$fpc$sampsize / design$fpc$popsize)
  stage_variance <- function(rows, k) {
    if (k > ncol(design$cluster)) {
      return(0)
    }
    total <- 0
    for (pool in split(rows, as.character(design$strata[[k]][rows]))) {
      units <- split(pool, as.character(design$cluster[[k]][pool]))
      m <- length(units)
      for (unit in units) {
        p <- pi[unit[1], k]
        unit_totals <- vapply(units, function(u) sum(x[u]), numeric(1))
        # A pool selected in full has no variance at this stage.
        if (p < 1) {
          deviation <- sum(x[unit]) - mean(unit_totals)
          total <- total + m / (m - 1) * (1 - p) * deviation^2
        }
        total <- total + p * stage_variance(unit, k + 1L)
      }
    }
    total
  }
  stage_variance(seq_along(x), 1L)
}

# `b` restarts in each area `a`, `bs` restarts in each stratum `u` of an
# area, and `bu` is unique over the frame.
cluster_order_frame <- function() {
  frame <- expand.grid(h = 1:4, b = 1:14, a = 1:8)
  frame$r <- c("x", "y")[1 + frame$a %% 2]
  frame$u <- c("p", "q")[1 + frame$b %% 2]
  frame$ma <- 10 + 3 * frame$a
  frame$mb <- 1 + frame$b
  frame$bu <- sprintf("%d-%d", frame$a, frame$b)
  frame$bs <- (frame$b + 1) %/% 2
  frame$y <- 5 * frame$a + frame$b^2 + frame$h + (7 * seq_len(448)) %% 31
  frame
}

# Samples of designs with an unequal-probability stage. The codes restart
# within a parent or a stratum in the first six. The seed gives samples in
# which the order of the cluster levels has an effect on the variance.
cluster_order_samples <- function() {
  areas <- function(...) {
    sampling_design() |>
      add_stage() |>
      cluster_by(a) |>
      draw(...)
  }
  blocks <- function(design, n, method = "pps_brewer") {
    design |>
      draw(n = n, method = method, mos = mb) |>
      add_stage() |>
      draw(n = 2)
  }
  strata_1 <- sampling_design() |>
    add_stage() |>
    stratify_by(r) |>
    cluster_by(a)
  designs <- list(
    restarting = areas(n = 5, method = "pps_brewer", mos = ma) |>
      add_stage() |>
      cluster_by(b) |>
      blocks(4),
    strata_stage_1 = strata_1 |>
      draw(n = 3, method = "pps_brewer", mos = ma) |>
      add_stage() |>
      cluster_by(b) |>
      blocks(4),
    strata_stages_1_2 = strata_1 |>
      draw(n = 2, method = "pps_brewer", mos = ma) |>
      add_stage() |>
      stratify_by(u) |>
      cluster_by(bs) |>
      blocks(3),
    strata_stage_2 = areas(n = 8) |>
      add_stage() |>
      stratify_by(u) |>
      cluster_by(bs) |>
      blocks(3),
    eleven_clusters = areas(n = 4) |>
      add_stage() |>
      cluster_by(b) |>
      blocks(11),
    systematic = areas(n = 4) |>
      add_stage() |>
      cluster_by(b) |>
      blocks(4, "pps_systematic"),
    unique_codes = areas(n = 5, method = "pps_brewer", mos = ma) |>
      add_stage() |>
      cluster_by(bu) |>
      blocks(4),
    one_stage = sampling_design() |>
      cluster_by(bu) |>
      draw(n = 12, method = "pps_brewer", mos = mb),
    elements = areas(n = 4) |>
      add_stage() |>
      draw(n = 5, method = "pps_brewer", mos = mb)
  )
  suppressMessages(
    lapply(designs, execute, frame = cluster_order_frame(), seed = 2)
  )
}

# A phase 2 stratified across the units of a two-stage phase 1, so the
# phase-2 probabilities differ within a phase-1 unit. `code` names the
# column of the second-stage clusters.
cluster_order_two_phase <- function(code = c("b", "bu")) {
  frame <- cluster_order_frame()
  frame$block <- frame[[match.arg(code)]]
  frame$g <- 1 + (frame$b %% 3 == 0)
  first <- sampling_design() |>
    add_stage() |>
    cluster_by(a) |>
    draw(n = 5) |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 11) |>
    execute(frame, seed = 1)
  sampling_design() |>
    stratify_by(g) |>
    cluster_by(a, block) |>
    draw(n = c(`1` = 20, `2` = 4)) |>
    execute(first, seed = 2)
}

## Single-stage pps specifications

# Variance of a total under a fixed-size unequal-probability stage, from the
# weighted unit totals `z` and the inclusion probabilities `pi`:
# sum_ij D_ij z_i z_j with D_ij = 1 - pi_i pi_j / pi_ij, and the
# approximations of pi_ij by Overton and by Hartley and Rao.
pps_total_variance <- function(z, pi, form = c("overton", "hr"), yg = FALSE) {
  form <- match.arg(form)
  n <- length(z)
  sums <- outer(pi, pi, "+")
  d <- switch(
    form,
    overton = 1 - (n - sums / 2) / (n - 1),
    hr = 1 - (n - sums + mean(pi)) / (n - 1)
  )
  diag(d) <- 1 - pi
  ht <- sum(d * outer(z, z))
  if (yg) ht - sum(d * z^2) else ht
}

# The same variance for the values `y` of a sample whose stage 1 selects the
# clusters in `psu`.
pps_sample_variance <- function(sample, y, ...) {
  df <- as.data.frame(sample)
  psu <- factor(df$psu, levels = unique(df$psu))
  weight_1 <- df$.weight_1
  pps_total_variance(
    z = as.vector(rowsum(df$.weight * y, psu)),
    pi = 1 / weight_1[!duplicated(psu)],
    ...
  )
}

# Samples of clusters drawn by Brewer, with all, two or one of the four
# elements of each, or from a frame with one element per cluster.
pps_unit_samples <- function() {
  frame <- pps_fixture()
  frame$h <- 1:4
  clusters <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8, method = "pps_brewer", mos = x)
  subsampled <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 8, method = "pps_brewer", mos = x) |>
      add_stage() |>
      draw(n = n)
  }
  list(
    clusters = execute(clusters, frame, seed = 3),
    two_of_four = execute(subsampled(2), frame, seed = 3),
    one_of_four = execute(subsampled(1), frame, seed = 3),
    one_row = execute(clusters, frame[frame$h == 1, ], seed = 3)
  )
}

quiet_single_stage <- function(expr) {
  withCallingHandlers(
    expr,
    samplyr_warning_pps_single_stage = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

# Values that give the variance of a calibrated total: the residuals of `z` on
# the calibration variables `x`, with the calibrated weights. `population`
# contains the totals of the columns of `x`.
calibrated_residuals <- function(z, x, weight, population) {
  inverse <- solve(crossprod(x, weight * x))
  g <- 1 + x %*% inverse %*% (population - colSums(weight * x))
  fitted <- x %*% inverse %*% crossprod(x, weight * z)
  as.vector(g * weight * (z - fitted))
}

# The number of replicates for a loop over replicate types. The jackknife types
# do not use one, and as_svrepdesign() warns when it is given.
replicates_for <- function(type, n) {
  if (type %in% c("auto", "JK1", "JKn")) NULL else n
}
