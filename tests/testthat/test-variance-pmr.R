## Minimum-replacement stages under the generalized replicates

## The replicate variance of the total of y, exact for the form.
pmr_variance <- function(s, ...) {
  rep <- as_svrepdesign(
    s,
    type = "gen_boot",
    systematic_variance = "approximate",
    variance_options = list(exact_vcov = TRUE, ...)
  )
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

## Sen-Yates-Grundy on the extra hits, written from its definition.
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

## T1. The enumerated design

test_that("Chromy's enumerated design agrees with sondage's joint expected hits", {
  cases <- list(
    below_one = 4 * c(8, 3, 5, 2, 6, 4, 9, 3, 7, 3) / 50,
    above_one = 6 * pmr_sizes / sum(pmr_sizes),
    many_whole = c(2, 2, 1, 1, 0.5, 0.5, 0.5, 0.5),
    one_extra = c(2.4, 0.3, 0.2, 0.1)
  )
  for (mu in cases) {
    design <- enum_chromy(mu)
    expect_equal(sum(design$prob), 1)
    expect_equal(enum_mean_hits(design), mu)
    expect_true(all(
      design$hits >= rep(floor(mu + 1e-9), each = nrow(design$hits))
    ))
    expect_true(all(
      design$hits <= rep(ceiling(mu - 1e-9), each = nrow(design$hits))
    ))
    expect_equal(
      enum_joint_hits(design),
      unname(sondage::joint_expected_hits(mu, method = "chromy")),
      tolerance = 1e-9
    )
  }
})

## T2. The kernels over every sample

test_that("the exact form is unbiased over every Chromy sample and the reading with replacement is above", {
  for (mu in list(
    4 * c(8, 3, 5, 2, 6, 4, 9, 3, 7, 3) / 50,
    6 * pmr_sizes / sum(pmr_sizes)
  )) {
    y <- withr::with_seed(11, 20 * mu + stats::rnorm(length(mu), 0, 3))
    z <- y / mu
    whole <- floor(mu + 1e-9)
    frac <- mu - whole
    design <- enum_chromy(mu)
    joint <- enum_joint_hits(design)
    truth <- enum_variance(design, function(k) sum(k * z))
    estimate <- function(k, form) {
      extra <- which(k > whole)
      block <- if (identical(form, "syg")) {
        variance_kernel_pmr_syg(
          frac[extra],
          whole[extra],
          k[extra],
          joint[extra, extra],
          "the pool"
        )
      } else {
        variance_kernel_pmr_wr(k[extra])
      }
      drop(variance_block_quad(block, matrix((k * z)[extra], ncol = 1L)))
    }
    expect_equal(enum_expect(design, function(k) estimate(k, "syg")), truth)
    expect_gt(enum_expect(design, function(k) estimate(k, "wr")), truth)
  }
})

test_that("the multipliers complete the lower stages' variance over every Chromy sample", {
  mu <- 6 * pmr_sizes / sum(pmr_sizes)
  y <- withr::with_seed(2, 2 * pmr_sizes + stats::rnorm(10, 0, 3))
  # The variance of one hit's estimated total, as lower stages would give.
  within <- withr::with_seed(3, stats::runif(10, 1, 20))
  z <- y / mu
  w <- within / mu^2
  whole <- floor(mu + 1e-9)
  frac <- mu - whole
  design <- enum_chromy(mu)
  joint <- enum_joint_hits(design)
  truth <- enum_variance(design, function(k) sum(k * z)) + sum(within / mu)
  expected <- function(k, form) {
    extra <- which(k > whole)
    block <- if (identical(form, "syg")) {
      variance_kernel_pmr_syg(
        frac[extra],
        whole[extra],
        k[extra],
        joint[extra, extra],
        "the pool"
      )
    } else {
      variance_kernel_pmr_wr(k[extra])
    }
    # A unit's sum of k hits has k times one hit's variance.
    stage <- drop(variance_block_quad(
      block,
      matrix((k * z)[extra], ncol = 1L)
    )) +
      sum(diag(variance_block_dense(block)) * k[extra] * w[extra])
    stage + sum(k * variance_pmr_multiplier(k, whole, frac, form) * w)
  }
  expect_equal(enum_expect(design, function(k) expected(k, "syg")), truth)
  ratio <- enum_expect(design, function(k) expected(k, "approximate")) / truth
  expect_gt(ratio, 1)
  expect_lt(ratio, 1.2)
})

test_that("Brewer's block on unit sums is the approximation on the hits' means", {
  frac <- c(0.3, 0.8, 0.5, 0.25, 0.6)
  hits <- c(1, 3, 2, 1, 2)
  zbar <- c(4, 9, 2, 7, 5)
  block <- variance_kernel_pmr_brewer(frac, hits, "the pool")
  expect_equal(
    drop(variance_block_quad(block, matrix(hits * zbar, ncol = 1L))),
    brewer_extra_by_hand(zbar, frac)
  )
  expect_equal(
    variance_pmr_multiplier(c(1, 3, 2), c(0, 2, 2), c(0.3, 0.8, 0.5), "brewer"),
    c(0.3, 1 - 0.2 / 9, 1)
  )
})

test_that("a pair never selected together has no exact form", {
  expect_error(
    variance_kernel_pmr_syg(
      c(0.5, 0.5),
      c(0, 0),
      c(1, 1),
      matrix(c(0.5, 0, 0, 0.5), 2),
      "stage 1, pool 1"
    ),
    class = "samplyr_error_variance_joint_zero"
  )
})

## T3. One stage

test_that("the three forms apply to the extra hits of a single-stage Chromy sample", {
  skip_if_not_installed("survey")
  frame <- pmr_frame()
  mu <- 6 * frame$size / sum(frame$size)
  whole <- floor(mu)
  frac <- mu - whole
  z <- frame$y / mu
  design <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size)
  s <- execute(design, frame, seed = 3, frame_digest = "full")
  hits <- tabulate(s$id, 10)
  extra <- which(hits > whole)
  expect_gt(length(extra), 1L)
  expect_true(any(hits > 1L))
  expect_equal(pmr_variance(s), wr_by_hand(z[extra]))
  expect_equal(
    pmr_variance(s, minimum_replacement = "brewer"),
    brewer_extra_by_hand(z[extra], frac[extra])
  )
  joint <- sondage::joint_expected_hits(mu, method = "chromy")
  expect_equal(
    pmr_variance(s, minimum_replacement = "syg"),
    syg_extra_by_hand(z, whole, frac, joint, extra)
  )
  # The reading with replacement needs the hits' units only.
  summary_digest <- execute(design, frame, seed = 3)
  expect_equal(pmr_variance(summary_digest), wr_by_hand(z[extra]))
  err <- expect_error(
    pmr_variance(summary_digest, minimum_replacement = "syg"),
    class = "samplyr_error_variance_joint_unavailable"
  )
  text <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(text, "Stage 1's joint expected hits cannot", fixed = TRUE)
  expect_match(text, "the expected number of hits of every unit", fixed = TRUE)
  expect_no_match(text, "probabilit")
  parent <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err$parent)))
  expect_match(
    parent,
    "The expected hits of stage 1 were recorded",
    fixed = TRUE
  )
  expect_match(parent, "record the expected hits of every unit", fixed = TRUE)
})

test_that("repeated hits of an element stage are traced through the digest", {
  skip_if_not_installed("survey")
  frame <- pmr_frame()
  design <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size)
  untraced <- execute(design, frame, seed = 3, frame_digest = "none")
  expect_error(
    pmr_variance(untraced),
    class = "samplyr_error_variance_hits_untraced"
  )
  # Below one expected hit no unit is hit twice, so nothing is traced.
  below <- sampling_design() |>
    draw(n = 2, method = "pps_chromy", mos = size)
  mu <- 2 * frame$size / sum(frame$size)
  expect_lt(max(mu), 1)
  s <- execute(below, frame, seed = 5, frame_digest = "none")
  expect_equal(pmr_variance(s), wr_by_hand((frame$y / mu)[s$id]))
})

test_that("a pool of integer expected hits has no variance at its stage", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:4, size = c(4, 4, 2, 2), y = c(3, 8, 1, 6))
  for (method in c("pps_chromy", "pps_systematic_mr")) {
    s <- sampling_design() |>
      draw(n = 12, method = method, mos = size) |>
      execute(frame, seed = 1)
    expect_equal(as.vector(table(s$id)), c(4L, 4L, 2L, 2L))
    expect_equal(pmr_variance(s), 0)
  }
  clusters <- data.frame(
    ea = rep(1:4, each = 5),
    hh = 1:20,
    size = rep(c(4, 4, 2, 2), each = 5),
    y = withr::with_seed(1, stats::rnorm(20, 10, 3))
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    add_stage() |>
    draw(n = 2) |>
    execute(clusters, seed = 2)
  df <- as.data.frame(s)
  # Each hit keeps the variance of its draw of 2 from 5.
  within <- tapply(df$.weight * df$y, df$.draw_1, function(u) {
    2 * (1 - 2 / 5) * sum((u - mean(u))^2)
  })
  expect_length(within, 6L)
  expect_equal(pmr_variance(s), sum(within))
})

## T4. Two stages

## The variance by hand: the stage-1 term of each stratum on the units
## with an extra hit, and each hit's SRS variance times the
## multiplier of its unit. A stratum with one extra hit treats every hit as a
## draw.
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

## Region a's fractional parts sum to one with 3 draws, so it has a single
## extra hit on every sample, and to two with 4 draws. Region b's sum to two.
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
  rep <- as_svrepdesign(
    s,
    type = "fay_gen_rep",
    systematic_variance = "approximate",
    variance_options = list(minimum_replacement = form)
  )
  attr(rep, "samplyr_replication")[c(
    "minimum_replacement",
    "single_extra_hit_strata"
  )]
}

test_that("a stratified two-stage Chromy sample matches the forms by hand", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- pmr_cluster_frame()
  takes <- list(single_extra = c(a = 3, b = 3), several = c(a = 4, b = 3))
  checked <- character(0)
  for (take in names(takes)) {
    n <- takes[[take]]
    forms <- c("approximate", "brewer", if (take == "several") "syg")
    for (seed in c(3, 8, 11, 15, 21)) {
      s <- execute(
        pmr_two_stage_design(n),
        frame,
        seed = seed,
        frame_digest = "full"
      )
      df <- as.data.frame(s)
      for (form in forms) {
        hand <- pmr_two_stage_by_hand(df, frame, form, n)
        expect_equal(
          pmr_variance(s, minimum_replacement = form),
          hand$variance,
          info = paste(take, seed, form)
        )
        # Region a treats every hit as a draw with 3 draws only.
        expect_identical(hand$fallbacks, if (take == "several") 0 else 1)
        expect_identical(
          pmr_record(s, form),
          list(
            minimum_replacement = form,
            single_extra_hit_strata = if (take == "several") 0L else 1L
          )
        )
        checked <- c(checked, paste(take, form))
      }
    }
  }
  expect_setequal(
    checked,
    c(
      "single_extra approximate",
      "single_extra brewer",
      "several approximate",
      "several brewer",
      "several syg"
    )
  )
})

test_that("the exact form is an error where a single unit has the extra hit", {
  skip_if_not_installed("survey")
  frame <- pmr_cluster_frame()
  s <- execute(
    pmr_two_stage_design(c(a = 3, b = 3)),
    frame,
    seed = 3,
    frame_digest = "full"
  )
  expect_error(
    pmr_variance(s, minimum_replacement = "syg"),
    regexp = "1 stratum",
    class = "samplyr_error_variance_singleton"
  )
  expect_snapshot(pmr_variance(s, minimum_replacement = "syg"), error = TRUE)
  # A sample without such a stage has no record.
  srs <- sampling_design() |> draw(n = 5) |> execute(pmr_frame(), seed = 1)
  expect_null(pmr_record(srs, "syg")$minimum_replacement)
})

## Oracle, rung 2: expected hits c(1.1, 1.2, 1.3, 0.4) with 4 draws. One
## unit receives the single extra hit, unit k with probability f_k, so the four
## samples and their probabilities are written here. The estimator is the
## same on each, and its variance over them is the design variance.
test_that("one extra hit has no exact form, and the reading with replacement is above the truth", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:4, size = c(1.1, 1.2, 1.3, 0.4), y = c(0, 0, 3, 4))
  mu <- frame$size
  frac <- mu - floor(mu)
  z <- frame$y / mu
  totals <- vapply(1:4, function(k) sum((floor(mu) + (1:4 == k)) * z), 0)
  truth <- sum(frac * (totals - sum(frac * totals))^2)
  design <- sampling_design() |>
    draw(n = 4, method = "pps_chromy", mos = size)
  reported <- rep(NA_real_, 4)
  for (seed in 1:60) {
    s <- execute(design, frame, seed = seed, frame_digest = "full")
    k <- which(tabulate(s$id, 4) > floor(mu))
    expect_length(k, 1L)
    expect_error(
      pmr_variance(s, minimum_replacement = "syg"),
      class = "samplyr_error_variance_singleton"
    )
    # Every hit is read as a draw with replacement.
    by_hand <- wr_by_hand(rep(z, floor(mu) + (1:4 == k)))
    expect_equal(pmr_variance(s), by_hand)
    reported[k] <- by_hand
  }
  # Every sample of the design was met.
  expect_false(anyNA(reported))
  expect_gt(sum(frac * reported), 1.5 * truth)
})

test_that("a Chromy second stage enters under the first stage's probability", {
  skip_if_not_installed("survey")
  sizes <- c(9, 3, 5, 2, 6, 4, 7, 4)
  frame <- withr::with_seed(9, {
    f <- data.frame(ea = rep(1:6, each = 8), hh = 1:48, size = rep(sizes, 6))
    f$y <- 3 * f$size + stats::rnorm(48)
    f
  })
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 5, method = "pps_chromy", mos = size)
  mu <- 5 * sizes / sum(sizes)
  whole <- floor(mu)
  frac <- mu - whole
  expect_true(any(whole > 0))
  joint <- sondage::joint_expected_hits(mu, method = "chromy")
  for (seed in 1:3) {
    s <- execute(design, frame, seed = seed, frame_digest = "full")
    df <- as.data.frame(s)
    u <- df$.weight * df$y
    totals <- tapply(u, df$ea, sum)
    first <- 3 / 2 * (1 - 3 / 6) * sum((totals - mean(totals))^2)
    for (form in c("approximate", "brewer", "syg")) {
      second <- 0
      for (e in unique(df$ea)) {
        rows <- df$ea == e
        # The households of an EA are in frame order, 8 per EA.
        position <- (df$hh[rows] - 1) %% 8 + 1
        hits <- tabulate(position, 8)
        z <- numeric(8)
        z[position] <- u[rows]
        extra <- which(hits > whole)
        second <- second +
          if (length(extra) == 1L) {
            wr_by_hand(u[rows])
          } else if (identical(form, "syg")) {
            syg_extra_by_hand(z, whole, frac, joint, extra)
          } else if (identical(form, "brewer")) {
            brewer_extra_by_hand(z[extra], frac[extra])
          } else {
            wr_by_hand(z[extra])
          }
      }
      expect_equal(
        pmr_variance(s, minimum_replacement = form),
        first + 3 / 6 * second
      )
    }
  }
})

test_that("the forms survive a row permutation, a continuation and a replay", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- pmr_cluster_frame()
  takes <- list(single_extra = c(a = 3, b = 3), several = c(a = 4, b = 3))
  for (take in names(takes)) {
    n <- takes[[take]]
    design <- pmr_two_stage_design(n)
    s <- execute(design, frame, seed = 8, frame_digest = "full")
    shuffled <- withr::with_seed(1, s[sample(nrow(s)), ])
    path <- withr::local_tempfile(fileext = ".json")
    write_design(s, path, frame = frame)
    replayed <- replay_design(read_design(path), frame)
    first <- execute(design, frame, stages = 1, seed = 8, frame_digest = "full")
    continued <- execute(first, frame, seed = 9)
    for (form in c("approximate", "brewer", if (take == "several") "syg")) {
      expected <- pmr_variance(s, minimum_replacement = form)
      expect_equal(pmr_variance(shuffled, minimum_replacement = form), expected)
      expect_equal(pmr_variance(replayed, minimum_replacement = form), expected)
      expect_equal(
        pmr_variance(continued, minimum_replacement = form),
        pmr_two_stage_by_hand(as.data.frame(continued), frame, form, n)$variance
      )
    }
  }
  element <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    execute(pmr_frame(), seed = 3, frame_digest = "full")
  shuffled <- withr::with_seed(2, element[sample(nrow(element)), ])
  for (form in c("approximate", "brewer", "syg")) {
    expect_equal(
      pmr_variance(shuffled, minimum_replacement = form),
      pmr_variance(element, minimum_replacement = form)
    )
  }
})

## T5. What remains unsupported

test_that("a systematic walk with one extra hit is an error for its method", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:4, size = c(1.1, 1.2, 1.3, 0.4), y = c(0, 0, 3, 4))
  s <- sampling_design() |>
    draw(n = 4, method = "pps_systematic_mr", mos = size) |>
    execute(frame, seed = 1, frame_digest = "full")
  # The walk has no exact form, and that error takes precedence.
  expect_error(
    pmr_variance(s, minimum_replacement = "syg"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_identical(pmr_record(s, "approximate")$single_extra_hit_strata, 1L)
})

test_that("systematic minimum replacement takes the reading with replacement only", {
  skip_if_not_installed("survey")
  frame <- pmr_frame()
  s <- sampling_design() |>
    draw(n = 6, method = "pps_systematic_mr", mos = size) |>
    execute(frame, seed = 3, frame_digest = "full")
  mu <- 6 * frame$size / sum(frame$size)
  hits <- tabulate(s$id, 10)
  extra <- which(hits > floor(mu))
  expect_gt(length(extra), 1L)
  expect_equal(pmr_variance(s), wr_by_hand((frame$y / mu)[extra]))
  expect_equal(
    pmr_variance(s, minimum_replacement = "brewer"),
    brewer_extra_by_hand((frame$y / mu)[extra], (mu - floor(mu))[extra])
  )
  expect_error(
    pmr_variance(s, minimum_replacement = "syg"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_error(
    pmr_variance(s, systematic = "sd1"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_snapshot(error = TRUE, {
    as_svrepdesign(
      s,
      type = "gen_boot",
      systematic_variance = "approximate",
      variance_options = list(minimum_replacement = "syg")
    )
    as_svrepdesign(
      s,
      type = "gen_boot",
      systematic_variance = "approximate",
      variance_options = list(systematic = "sd2")
    )
  })
})

test_that("hits outside the minimum-replacement bounds are not supported", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_mpmr"), add = TRUE)
  multinomial <- function(hits, n = NULL, prn = NULL, ...) {
    sample.int(length(hits), n, replace = TRUE, prob = hits)
  }
  register <- function(family) {
    sondage::register_method(
      "test_mpmr",
      "wr",
      sample_fn = multinomial,
      variance_family = family,
      probabilities = "exact"
    )
  }
  register("pmr")
  frame <- pmr_frame()
  s <- sampling_design() |>
    draw(n = 6, method = "pps_test_mpmr", mos = size) |>
    execute(frame, seed = 1)
  mu <- 6 * frame$size / sum(frame$size)
  hits <- tabulate(s$id, 10)
  expect_identical(sum(hits), 6L)
  expect_true(any(hits < floor(mu) | hits > ceiling(mu)))
  refusal <- expect_error(
    as_svrepdesign(s, type = "gen_boot"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_match(
    conditionMessage(refusal),
    "is registered with `variance_family = \"pmr\"`",
    fixed = TRUE
  )
  expect_match(
    gsub("\\s+", " ", conditionMessage(refusal)),
    "Unregister the method with `sondage::unregister_method(\"test_mpmr\")`",
    fixed = TRUE
  )
  # The recovery of the message: register again with the family of the
  # selection, then draw and execute again.
  sondage::unregister_method("test_mpmr")
  register("wr")
  again <- sampling_design() |>
    draw(n = 6, method = "pps_test_mpmr", mos = size) |>
    execute(frame, seed = 1)
  expect_identical(again$id, s$id)
  rep <- as_svrepdesign(again, type = "gen_boot")
  expect_s3_class(rep, "svyrep.design")
  # Every hit is a draw with replacement: the weights are 1 / mu per hit.
  expect_equal(again$.weight, 1 / mu[again$id])
})

test_that("a registered minimum-replacement method is reported as the built-in one", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_chromy"), add = TRUE)
  chromy <- function(hits, n = NULL, prn = NULL, ...) {
    sondage::unequal_prob_wr(hits, method = "chromy")$sample
  }
  sondage::register_method(
    "test_chromy",
    "wr",
    sample_fn = chromy,
    variance_family = "pmr",
    probabilities = "exact"
  )
  samples <- lapply(c("pps_chromy", "pps_test_chromy"), function(method) {
    sampling_design() |>
      draw(n = 6, method = method, mos = size) |>
      execute(pmr_frame(), seed = 4)
  })
  expect_identical(samples[[2]]$id, samples[[1]]$id)
  reports <- lapply(samples, variance_estimators)
  expect_identical(reports[[2]]$status, reports[[1]]$status)
  expect_identical(reports[[2]]$class, reports[[1]]$class)
  note <- reports[[2]]$note
  names(note) <- reports[[2]]$estimator
  expect_match(
    note[["Taylor linearization"]],
    "The minimum-replacement draw at stage 1 is treated as drawn with",
    fixed = TRUE
  )
  expect_match(
    note[["Bootstrap"]],
    "as in every export except the generalized replicates and random groups",
    fixed = TRUE
  )

  warned <- expect_warning(
    as_svrepdesign(samples[[2]], type = "bootstrap", replicates = 20),
    class = "samplyr_warning_replicate_wr_first_stage"
  )
  expect_match(
    gsub("\\s+", " ", conditionMessage(warned)),
    paste(
      "Under \"bootstrap\", as in `as_svydesign()`, minimum replacement is",
      "treated this way"
    ),
    fixed = TRUE
  )
  expect_no_warning(as_svrepdesign(samples[[2]], type = "gen_boot"))

  # As a first phase, the registered method has the built-in's report.
  phase2 <- sampling_design() |> draw(n = 3)
  twophase <- lapply(samples, function(s) variance_estimators(phase2, s))
  expect_identical(twophase[[2]]$status, twophase[[1]]$status)
  expect_identical(twophase[[2]]$class, twophase[[1]]$class)
})

# Four units at 1.5 expected hits. Each has one hit, and one extra hit
# goes to unit 1 or 2 and one to unit 3 or 4. Two units of a pair never
# have an extra hit together, while their joint expected hits are
# positive, so Sen-Yates-Grundy on the extra hits would be 0 on each of
# the four samples. The variance of the total is 2.
test_that("a registered method has no exact form, for any joint expected hits", {
  skip_if_slow()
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
  # The four samples have the same probability.
  expect_gt(mean(approximate), truth)

  # The error concerns the method, needs no joint expected hits, and takes
  # precedence over the error of a stratum with a single extra hit.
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
  on.exit(sondage::unregister_method("test_lone"), add = TRUE)
  sondage::register_method(
    "test_lone",
    "wr",
    sample_fn = function(hits, n = NULL, prn = NULL, ...) c(1L, 1L, 2L),
    variance_family = "pmr",
    probabilities = "exact"
  )
  lone <- sampling_design() |>
    draw(n = 3, method = "pps_test_lone", mos = size) |>
    execute(frame[1:2, ], seed = 1, frame_digest = "full")
  expect_error(
    pmr_variance(lone, minimum_replacement = "syg"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_identical(pmr_record(lone, "approximate")$single_extra_hit_strata, 1L)
})

test_that("the option is validated and a first phase of minimum replacement is refused", {
  skip_if_not_installed("survey")
  frame <- pmr_frame()
  s <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    execute(frame, seed = 3)
  expect_error(
    as_svrepdesign(
      s,
      type = "gen_boot",
      variance_options = list(minimum_replacement = "exact")
    ),
    class = "samplyr_error_variance_options"
  )
  phase2 <- sampling_design() |> draw(n = 3) |> execute(s, seed = 2)
  expect_error(
    as_svrepdesign(phase2, type = "gen_boot"),
    class = "samplyr_error_genrep_unsupported"
  )
})

test_that("the report names the reading of a minimum-replacement stage", {
  frame <- pmr_frame()
  s <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    execute(frame, seed = 3)
  report <- variance_estimators(s)
  rows <- report[grepl("as_svrepdesign\\(.*gen_boot", report$call), ]
  expect_identical(rows$status, "approximate")
  expect_match(rows$note, "beyond the integer part")
})

test_that("the first-stage warning names the minimum-replacement options", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_chromy_warn"), add = TRUE)
  sondage::register_method(
    "test_chromy_warn",
    "wr",
    sample_fn = function(hits, n = NULL, prn = NULL, ...) {
      sondage::unequal_prob_wr(hits, method = "chromy")$sample
    },
    variance_family = "pmr",
    probabilities = "exact"
  )
  texts <- lapply(c("pps_chromy", "pps_test_chromy_warn"), function(method) {
    s <- sampling_design() |>
      draw(n = 6, method = method, mos = size) |>
      execute(pmr_frame(), seed = 4)
    w <- expect_warning(
      as_svrepdesign(s, type = "bootstrap", replicates = 10),
      class = "samplyr_warning_replicate_wr_first_stage"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(w)))
  })
  for (text in texts) {
    expect_match(
      text,
      "by default, the extra hits are treated as drawn with replacement",
      fixed = TRUE
    )
    expect_no_match(text, "The dependence is included", fixed = TRUE)
  }
  for (text in texts) {
    expect_match(
      text,
      "where a single unit has an extra hit, every hit is treated this way",
      fixed = TRUE
    )
  }
  expect_match(texts[[1]], "minimum_replacement = \"syg\"", fixed = TRUE)
  expect_match(texts[[1]], "expected hits of every unit", fixed = TRUE)
  expect_match(
    texts[[1]],
    "stops with an error on a stratum with a single extra hit",
    fixed = TRUE
  )
  expect_no_match(texts[[2]], "syg", fixed = TRUE)
})
