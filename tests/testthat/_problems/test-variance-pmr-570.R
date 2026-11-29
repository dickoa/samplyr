# Extracted from test-variance-pmr.R:570

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
pmr_variance <- function(s, ...) {
  rep <- suppressWarnings(as_svrepdesign(
    s,
    type = "gen_boot",
    systematic_variance = "approximate",
    variance_options = list(exact_vcov = TRUE, ...)
  ))
  as.numeric(stats::vcov(survey::svytotal(~y, rep)))
}
pmr_sizes <- c(40, 3, 5, 2, 6, 4, 30, 10, 12, 8)
pmr_frame <- function() {
  withr::with_seed(4, {
    data.frame(
      id = 1:10,
      size = pmr_sizes,
      y = 2 * pmr_sizes + stats::rnorm(10, 0, 3)
    )
  })
}
pmr_cluster_frame <- function() {
  withr::with_seed(4, {
    frame <- data.frame(
      ea = rep(1:10, each = 6),
      region = rep(c("a", "b"), each = 30),
      hh = 1:60,
      size = rep(c(40, 3, 5, 2, 6, 14, 30, 10, 12, 8), each = 6)
    )
    frame$y <- stats::rnorm(60, 10 + frame$ea)
    frame
  })
}
syg_extra_by_hand <- function(z, whole, frac, joint, extra) {
  total <- 0
  for (i in extra) {
    for (j in setdiff(extra, i)) {
      pij <- joint[i, j] -
        whole[i] * whole[j] -
        whole[i] * frac[j] -
        whole[j] * frac[i]
      total <- total -
        0.5 * (1 - frac[i] * frac[j] / pij) * (z[i] - z[j])^2
    }
  }
  total
}
wr_by_hand <- function(z) {
  m <- length(z)
  m / (m - 1) * sum((z - mean(z))^2)
}
brewer_extra_by_hand <- function(z, frac) {
  m <- length(z)
  m / (m - 1) * sum((1 - frac) * (z - mean(z))^2)
}
pmr_two_stage_by_hand <- function(df, frame, form, n = c(a = 3, b = 3)) {
  total <- 0
  fallbacks <- 0
  for (r in unique(df$region)) {
    g <- df[df$region == r, ]
    eas <- frame[frame$region == r & !duplicated(frame$ea), ]
    mu <- stats::setNames(n[[r]] * eas$size / sum(eas$size), eas$ea)
    whole <- floor(mu + 1e-9)
    frac <- mu - whole
    u <- g$.weight * g$y
    hits <- tapply(g$.draw_1, g$ea, function(d) length(unique(d)))
    ids <- names(hits)
    zbar <- tapply(u, g$ea, sum)[ids] / hits
    extra <- ids[hits > whole[ids]]
    if (length(extra) == 1L) {
      fallbacks <- fallbacks + 1
      total <- total + wr_by_hand(tapply(u, g$.draw_1, sum))
      next
    }
    within <- tapply(u, g$.draw_1, function(x) {
      2 * (1 - 2 / 6) * sum((x - mean(x))^2)
    })
    first <- !duplicated(g$.draw_1)
    ea_of <- stats::setNames(as.character(g$ea[first]), g$.draw_1[first])
    e <- ea_of[names(within)]
    if (identical(form, "syg")) {
      joint <- sondage::joint_expected_hits(mu, method = "chromy")
      dimnames(joint) <- list(names(mu), names(mu))
      stage <- syg_extra_by_hand(zbar, whole, frac, joint, extra)
      multiplier <- 1 - frac[e] * (1 - frac[e]) / ((whole[e] + 1) * mu[e])
    } else if (identical(form, "brewer")) {
      stage <- brewer_extra_by_hand(zbar[extra], frac[extra])
      multiplier <- ifelse(hits[e] > whole[e], 1 - (1 - frac[e]) / hits[e]^2, 1)
    } else {
      stage <- wr_by_hand(zbar[extra])
      multiplier <- ifelse(hits[e] > whole[e], 1 - 1 / hits[e]^2, 1)
    }
    total <- total + stage + sum(multiplier * within)
  }
  list(variance = unname(total), fallbacks = fallbacks)
}
pmr_two_stage_design <- function(n) {
  sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = n, method = "pps_chromy", mos = size) |>
    add_stage() |>
    draw(n = 2)
}
pmr_record <- function(s, form) {
  rep <- suppressWarnings(as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate",
    variance_options = list(minimum_replacement = form)
  ))
  attr(rep, "samplyr_replication")[c(
    "minimum_replacement",
    "single_extra_hit_strata"
  )]
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
on.exit(sondage::unregister_method("test_booked"), add = TRUE)
frame <- data.frame(id = 1:4, size = 1, y = c(1, 4, 2, 5))
outcome <- c(1L, 3L)
booked <- function(hits, n = NULL, prn = NULL, ...) sort(c(1:4, outcome))
joint <- matrix(2.25, 4, 4)
joint[cbind(c(1, 2, 3, 4), c(2, 1, 4, 3))] <- 2
diag(joint) <- 2.5
joint_fn <- function(hits, sample_idx = NULL, ...) {
  if (is.null(sample_idx)) {
    joint
  } else {
    joint[sample_idx, sample_idx, drop = FALSE]
  }
}
sondage::register_method(
  "test_booked",
  "wr",
  sample_fn = booked,
  joint_fn = joint_fn,
  variance_family = "pmr",
  probabilities = "exact",
  joint_probabilities = "exact",
  joint_zeros = "none"
)
z <- frame$y / 1.5
truth <- ((z[1] - z[2])^2 + (z[3] - z[4])^2) / 4
expect_equal(truth, 2)
outcomes <- list(c(1L, 3L), c(1L, 4L), c(2L, 3L), c(2L, 4L))
approximate <- vapply(
  outcomes,
  function(extra) {
    outcome <<- extra
    s <- sampling_design() |>
      draw(n = 6, method = "pps_test_booked", mos = size) |>
      execute(frame, seed = 1, frame_digest = "full")
    expect_identical(tabulate(s$id, 4), 1L + (1:4 %in% extra))
    refusal <- expect_error(
      pmr_variance(s, minimum_replacement = "syg"),
      class = "samplyr_error_variance_method_unsupported"
    )
    expect_match(conditionMessage(refusal), "extra hit", fixed = TRUE)
    expect_equal(
      pmr_variance(s, minimum_replacement = "brewer"),
      brewer_extra_by_hand(z[extra], rep(0.5, 2))
    )
    v <- pmr_variance(s)
    expect_equal(v, wr_by_hand(z[extra]))
    v
  },
  numeric(1)
)
expect_gt(mean(approximate), truth)
sondage::unregister_method("test_booked")
sondage::register_method(
  "test_booked",
  "wr",
  sample_fn = booked,
  variance_family = "pmr",
  probabilities = "exact"
)
s <- sampling_design() |>
  draw(n = 6, method = "pps_test_booked", mos = size) |>
  execute(frame, seed = 1, frame_digest = "full")
expect_error(
  pmr_variance(s, minimum_replacement = "syg"),
  class = "samplyr_error_variance_method_unsupported"
)
booked <- function(hits, n = NULL, prn = NULL, ...) c(1L, 1L, 2L)
lone <- sampling_design() |>
  draw(n = 3, method = "pps_test_booked", mos = size) |>
  execute(frame[1:2, ], seed = 1, frame_digest = "full")
