## Successive differences for systematic stages (WS1)

## Every expected value here is computed by hand from the sample and the
## frame (rung 1). The estimators' properties are benchmarked by
## enumerating the starts in the plan's WS1 benchmark.

skip_if_not_installed("survey")

sd_total_vcov <- function(design) {
  as.numeric(stats::vcov(survey::svytotal(~y, design)))
}

sd1_by_hand <- function(z, fpc) {
  n <- length(z)
  n / (2 * (n - 1)) * sum(fpc * diff(z)^2)
}

sd2_by_hand <- function(z, fpc) {
  sum(fpc * c(diff(z), z[length(z)] - z[1])^2) / 2
}

pair_fpc <- function(pik, circle = FALSE) {
  f <- 1 - (utils::head(pik, -1) + utils::tail(pik, -1)) / 2
  if (circle) c(f, 1 - (pik[length(pik)] + pik[1]) / 2) else f
}

## Sort positions

test_that("positions follow the sort variable within each pool", {
  set.seed(4)
  frame <- data.frame(
    id = 1:60,
    h = rep(c("a", "b"), each = 30),
    d = sample(60),
    y = 1:60
  )
  frame <- frame[sample(60), ]
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 5, method = "systematic", control = d) |>
    execute(frame, seed = 3)
  input <- build_variance_input(s)
  stage <- input$stages[[1]]
  expect_identical(stage$order$status, "ok")
  rows <- input$rows
  for (h in c("a", "b")) {
    in_pool <- which(rows$h == h)
    by_position <- in_pool[order(stage$order$position[stage$unit[in_pool]])]
    expect_identical(rows$d[by_position], sort(rows$d[in_pool]), info = h)
  }
})

test_that("positions of a clustered stage follow its sort variable", {
  set.seed(5)
  eas <- data.frame(ea = 1:24, d = sample(24), size = rep(c(3, 1, 2, 5), 6))
  frame <- merge(eas, data.frame(ea = rep(1:24, each = 3), hh = 1:72))
  frame <- frame[sample(nrow(frame)), ]
  frame$y <- frame$hh %% 7
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 6, method = "pps_systematic", mos = size, control = d) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 2)
  input <- build_variance_input(s)
  stage <- input$stages[[1]]
  expect_identical(stage$order$status, "ok")
  first <- !duplicated(stage$unit)
  by_position <- order(stage$order$position[stage$unit[first]])
  expect_identical(input$rows$d[first][by_position], sort(input$rows$d[first]))
})

continued_frames <- function() {
  set.seed(9)
  eas <- data.frame(ea = 1:30, region = rep(c("N", "S"), each = 15))
  listing <- data.frame(
    ea = rep(1:30, each = 20),
    hh = 1:600,
    d = sample(600),
    y = round(stats::rnorm(600, 50, 10))
  )
  list(eas = eas, listing = listing[sample(600), ])
}

continued_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 5, method = "systematic", control = d)
}

# Within every primary unit, the positions of the second stage must follow
# the sort variable, read from the sample itself.
expect_positions_follow_sort <- function(s) {
  input <- build_variance_input(s)
  stage <- input$stages[[2]]
  expect_identical(stage$order$status, "ok")
  rows <- input$rows
  for (ea in unique(rows$ea)) {
    in_pool <- which(rows$ea == ea)
    by_position <- in_pool[order(stage$order$position[stage$unit[in_pool]])]
    expect_identical(
      rows$d[by_position],
      sort(rows$d[in_pool]),
      info = paste("ea", ea)
    )
  }
}

test_that("a sample continued from a listing records the order of its systematic stage", {
  frames <- continued_frames()
  selected <- execute(continued_design(), frames$eas, stages = 1, seed = 3)
  s <- execute(selected, frames$listing, seed = 4)
  expect_positions_follow_sort(s)
  # The rows of an element stage are located by their id, one each.
  selected_rows <- get_frame_digest(s)$stages[[2]]$selected
  expect_setequal(selected_rows$sample_row, s$.sample_id)
  for (type in c("sd1", "sd2")) {
    d <- as_svrepdesign(
      s,
      type = "fay_gen_rep",
      systematic_variance = "approximate",
      variance_options = list(systematic = type)
    )
    expect_gt(sd_total_vcov(d), 0)
  }
  # The same sample in one call has the same form.
  whole <- frames$listing
  whole$region <- frames$eas$region[whole$ea]
  one_call <- execute(continued_design(), whole, seed = 3)
  expect_positions_follow_sort(one_call)
})

test_that("a master drawn one occasion at a time locates the rows of its systematic stage", {
  frames <- continued_frames()
  schedule <- data.frame(
    panel = rep(1:3, times = 3),
    period = rep(1:3, each = 3),
    active = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
  )
  master <- suppressMessages(execute(
    continued_design(),
    frames$eas,
    stages = 1,
    seed = 3,
    panels = schedule
  ))
  master <- execute(master, frames$listing, period = 1, seed = 5)
  master <- execute(master, frames$listing, period = 2, seed = 6)
  # One occasion's draw numbers its own rows, which the completed master
  # numbers again, so the draw's record keeps no locator.
  for (draw in attr(master, "metadata")$per_occasion_draws) {
    stages <- draw$frame_digest$stages
    expect_null(stages[[length(stages)]]$selected$sample_row)
  }
  master <- execute(master, frames$listing, period = 3, seed = 7)
  # Each occasion numbers its own rows, and the completed master numbers
  # them again, so a locator kept from the occasions would repeat.
  selected_rows <- get_frame_digest(master)$stages[[2]]$selected
  expect_setequal(selected_rows$sample_row, master$.sample_id)
  expect_identical(anyDuplicated(selected_rows$sample_row), 0L)
  expect_positions_follow_sort(master)
})

test_that("a sample without a digest has no order", {
  frame <- data.frame(id = 1:30, y = 1:30)
  s <- sampling_design() |>
    draw(n = 6, method = "systematic") |>
    execute(frame, seed = 1, frame_digest = "none")
  expect_identical(
    build_variance_input(s)$stages[[1]]$order$status,
    "no_digest"
  )
  expect_error(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      systematic_variance = "approximate",
      variance_options = list(systematic = "sd1")
    ),
    class = "samplyr_error_variance_sort_unavailable"
  )
  expect_error(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      systematic_variance = "approximate",
      variance_options = list(systematic = "sd1")
    ),
    regexp = "frame_digest"
  )
  # A replicated execution keeps no trace of its selections, with a
  # digest or without one, so no digest setting gives the order.
  frames <- continued_frames()
  whole <- frames$listing
  whole$region <- frames$eas$region[whole$ea]
  refusal <- function(frame_digest, status) {
    reps <- execute(
      continued_design(),
      whole,
      seed = 3,
      reps = 2,
      frame_digest = frame_digest
    )
    one <- reps[reps$.replicate == 1, ]
    expect_identical(build_variance_input(one)$stages[[2]]$order$status, status)
    tryCatch(
      as_svrepdesign(
        one,
        type = "fay_gen_rep",
        systematic_variance = "approximate",
        variance_options = list(systematic = "sd1")
      ),
      samplyr_error_variance_sort_unavailable = function(e) {
        conditionMessage(e)
      }
    )
  }
  expect_match(refusal("none", "no_digest"), "carries no frame digest")
  traced <- refusal("summary", "untraced")
  expect_match(traced, "keeps no trace of this stage")
  expect_no_match(traced, "carries no frame digest")
  # Today's approximation does not need the order.
  expect_no_error(as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate"
  ))
})

## The forms through the export

test_that("SD1 and SD2 run in the sampler's order, not the rows' order", {
  set.seed(6)
  frame <- data.frame(
    id = 1:40,
    d = sample(40),
    y = round(stats::rnorm(40, 50, 10))
  )
  frame <- frame[sample(40), ]
  s <- sampling_design() |>
    draw(n = 8, method = "systematic", control = d) |>
    execute(frame, seed = 4)
  ordered <- s[order(s$d), ]
  z <- ordered$y * 40 / 8
  # Rows put out of the sampler's order must not change the order used.
  shuffled <- s[c(3, 1, 8, 2, 7, 4, 6, 5), ]
  expect_false(identical(shuffled$d, ordered$d))
  for (type in c("sd1", "sd2")) {
    d <- as_svrepdesign(
      shuffled,
      type = "fay_gen_rep",
      systematic_variance = "approximate",
      variance_options = list(systematic = type)
    )
    want <- if (type == "sd1") {
      sd1_by_hand(z, 1 - 8 / 40)
    } else {
      sd2_by_hand(z, 1 - 8 / 40)
    }
    expect_equal(sd_total_vcov(d), want, info = type)
    expect_identical(attr(d, "samplyr_systematic_variance")$approximation, type)
  }
})

test_that("a PPS systematic stage takes the factor of each pair", {
  set.seed(7)
  frame <- data.frame(id = 1:40, size = stats::rgamma(40, 3), d = sample(40))
  frame$y <- round(3 * frame$size + stats::rnorm(40), 2)
  s <- sampling_design() |>
    draw(n = 8, method = "pps_systematic", mos = size, control = d) |>
    execute(frame, seed = 2)
  ordered <- s[order(s$d), ]
  pik <- 1 / ordered$.weight
  z <- ordered$y / pik
  d <- as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate",
    variance_options = list(systematic = "sd2")
  )
  expect_equal(sd_total_vcov(d), sd2_by_hand(z, pair_fpc(pik, circle = TRUE)))
})

test_that("a systematic first stage takes SD1 on its units' totals", {
  # Stage 1 PPS systematic of clusters, SRS within. The first-stage term is
  # SD1 on the clusters' estimated totals in the sampler's order, and the
  # second stage enters with multiplier pi_I.
  set.seed(8)
  eas <- data.frame(ea = 1:20, d = sample(20), size = rep(c(4, 2, 3, 5, 1), 4))
  frame <- merge(eas, data.frame(ea = rep(1:20, each = 4), hh = 1:80))
  frame$y <- (frame$hh * 7) %% 11
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5, method = "pps_systematic", mos = size, control = d) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  d <- as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate",
    variance_options = list(systematic = "sd1")
  )
  psu <- unique(s[order(s$d), c("ea", "d", ".weight_1")])
  pik <- 1 / psu$.weight_1
  t_hat <- vapply(psu$ea, function(e) 4 * mean(s$y[s$ea == e]), 0)
  between <- sd1_by_hand(t_hat / pik, pair_fpc(pik))
  within <- sum(vapply(
    seq_along(psu$ea),
    function(j) {
      y <- s$y[s$ea == psu$ea[j]]
      4^2 * (1 - 2 / 4) * stats::var(y) / 2 / pik[j]
    },
    0
  ))
  expect_equal(sd_total_vcov(d), between + within)
})

test_that("the warning names the form, and the option is checked", {
  frame <- data.frame(id = 1:30, y = (1:30) %% 7)
  s <- sampling_design() |>
    draw(n = 6, method = "systematic") |>
    execute(frame, seed = 2)
  expect_warning(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      variance_options = list(systematic = "sd1")
    ),
    "successive differences \\(SD1\\)",
    class = "samplyr_warning_systematic_variance"
  )
  expect_error(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      variance_options = list(systematic = "sd3")
    ),
    class = "samplyr_error_variance_options"
  )
})

## Merged variance strata

test_that("design strata merged for the variance keep their own positions", {
  frame <- data.frame(
    h = rep(c("a", "b", "c"), c(5, 5, 12)),
    g = rep(c(1L, 1L, 2L), c(5, 5, 12))
  )
  frame$y <- (seq_len(nrow(frame)) * 7) %% 11 + 1
  frame$at <- stats::ave(seq_along(frame$h), frame$h, FUN = seq_along)
  design <- sampling_design() |>
    stratify_by(h, variance_strata = g) |>
    draw(n = c(a = 1L, b = 1L, c = 4L), method = "systematic")
  same <- 0L
  for (seed in 1:12) {
    s <- suppressMessages(execute(design, frame, seed = seed))
    # The digest numbers units within each design stratum.
    same <- same + (s$at[s$h == "a"] == s$at[s$h == "b"])
    d <- suppressWarnings(as_svrepdesign(
      s,
      type = "fay_gen_rep",
      variance_options = list(systematic = "sd1")
    ))
    # Strata a and b, merged, are read with replacement.
    z <- s$.weight * s$y
    c_rows <- s[s$h == "c", ]
    want <- diff(z[s$h != "c"])^2 +
      sd1_by_hand(3 * c_rows$y[order(c_rows$at)], 1 - 4 / 12)
    expect_equal(sd_total_vcov(d), want, info = seed)
  }
  expect_gt(same, 0L)
})
