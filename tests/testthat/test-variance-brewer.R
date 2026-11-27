## Brewer stages of two draws under the generalized replicates

brewer_frame <- function() {
  withr::with_seed(6, {
    frame <- data.frame(id = 1:40, stratum = rep(c("a", "b", "c", "d"),
      each = 10), mos = stats::runif(40, 1, 3))
    frame$y <- 5 * frame$mos + stats::rnorm(40)
    frame
  })
}

brewer_variance <- function(s, type = "gen_boot", ...) {
  rep <- if (identical(type, "gen_boot")) {
    as_svrepdesign(s, type = type, replicates = 200,
      variance_options = list(exact_vcov = TRUE, ...))
  } else {
    as_svrepdesign(s, type = type, variance_options = list(...))
  }
  as.numeric(stats::vcov(survey::svytotal(~y, rep)))
}

## Brewer (1975): with two draws the first takes k with chance
## proportional to pi_k (n - pi_k) / (n - 2 pi_k), the second l with
## chance pi_l / (n - pi_k), n the sum of the probabilities below one.
brewer_pair <- function(pik, k, l) {
  n <- sum(pik[pik < 1])
  below <- pik[pik < 1]
  pik[k] * pik[l] * (1 / (n - 2 * pik[k]) + 1 / (n - 2 * pik[l])) /
    sum(below * (n - below) / (n - 2 * below))
}

## The variance by hand: Sen-Yates-Grundy where a stratum has two draws
## and `exact` is asked, Brewer's approximation elsewhere. A unit taken
## for sure is left out of both.
brewer_by_hand <- function(s, frame, exact) {
  sum(vapply(split(as.data.frame(s), s$stratum), function(rows) {
    pool <- frame[frame$stratum == rows$stratum[1], ]
    pik <- sondage::inclusion_prob(pool$mos, nrow(rows))
    at <- match(rows$id, pool$id)
    at <- at[pik[at] < 1]
    z <- (rows$y[match(pool$id[at], rows$id)]) / pik[at]
    n <- length(at)
    if (n == 2L && exact) {
      joint <- brewer_pair(pik, at[1], at[2])
      (pik[at[1]] * pik[at[2]] - joint) / joint * (z[1] - z[2])^2
    } else {
      n / (n - 1) * sum((1 - pik[at]) * (z - mean(z))^2)
    }
  }, numeric(1)))
}

## T1. The design itself

test_that("Sen-Yates-Grundy is unbiased over every Brewer sample of two", {
  pik <- c(0.72, 0.41, 0.33, 0.28, 0.16, 0.10)
  y <- c(31, 12, 17, 9, 8, 2)
  design <- enum_brewer(pik)
  expect_equal(enum_mean_hits(design), pik)
  joint <- enum_joint_hits(design)
  # The enumerated design has the closed form of two draws.
  expect_equal(joint[2, 5], brewer_pair(pik, 2, 5))
  z <- y / pik
  truth <- enum_variance(design, function(k) sum(k * z))
  estimate <- function(k) {
    s <- which(k > 0)
    block <- variance_kernel_syg(pik[s], joint[s, s], "the pool")
    drop(variance_block_quad(block, matrix(z[s], ncol = 1L)))
  }
  expect_equal(enum_expect(design, estimate), truth)
  # Brewer's approximation is not unbiased here.
  approximate <- function(k) {
    s <- which(k > 0)
    drop(variance_block_quad(variance_kernel_brewer(pik[s]),
      matrix(z[s], ncol = 1L)))
  }
  expect_gt(abs(enum_expect(design, approximate) / truth - 1), 0.02)
})

## T2. A stage of two draws per stratum

test_that("a Brewer stage of two draws takes Sen-Yates-Grundy when the record gives the chances", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 2, method = "pps_brewer", mos = mos)
  full <- execute(design, frame, seed = 3, frame_digest = "full")
  exact <- brewer_by_hand(full, frame, exact = TRUE)
  approximate <- brewer_by_hand(full, frame, exact = FALSE)
  expect_false(isTRUE(all.equal(exact, approximate)))
  expect_equal(brewer_variance(full), exact)
  expect_equal(brewer_variance(full, "fay_gen_rep"), exact)
  # A digest that summarized the chances, or none, keeps the approximation.
  for (digest in c("summary", "none")) {
    s <- execute(design, frame, seed = 3, frame_digest = digest)
    expect_equal(brewer_variance(s), approximate, info = digest)
  }
})

test_that("the pps_brewer entry fixes the form either way", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 2, method = "pps_brewer", mos = mos)
  full <- execute(design, frame, seed = 3, frame_digest = "full")
  summarized <- execute(design, frame, seed = 3)
  exact <- brewer_by_hand(full, frame, exact = TRUE)
  approximate <- brewer_by_hand(full, frame, exact = FALSE)
  expect_equal(brewer_variance(full, pps_brewer = "approximate"),
    approximate)
  expect_equal(brewer_variance(full, pps_brewer = "syg"), exact)
  expect_equal(brewer_variance(full, pps_brewer = "auto"), exact)
  expect_equal(brewer_variance(summarized, pps_brewer = "approximate"),
    approximate)
  # Required, the form refuses a record without the chances.
  expect_error(brewer_variance(summarized, pps_brewer = "syg"),
    class = "samplyr_error_variance_joint_unavailable")
  expect_error(brewer_variance(full, pps_brewer = "exact"),
    class = "samplyr_error_variance_options")
  # A stage with no stratum of two draws asks for nothing.
  three <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 3, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 3)
  expect_equal(brewer_variance(three, pps_brewer = "syg"),
    brewer_by_hand(three, frame, exact = FALSE))
})

test_that("strata of other takes keep Brewer's approximation, without a warning", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  s <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(a = 2, b = 3, c = 2, d = 4), method = "pps_brewer",
         mos = mos) |>
    execute(frame, seed = 3, frame_digest = "full")
  expect_no_warning(got <- brewer_variance(s))
  expect_equal(got, brewer_by_hand(s, frame, exact = TRUE))
  expect_false(isTRUE(all.equal(got, brewer_by_hand(s, frame, FALSE))))
})

test_that("two draws left after a unit taken for sure take Sen-Yates-Grundy", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  # One unit of stratum a holds more than a third of its size.
  frame$mos[1] <- 20
  s <- suppressMessages(sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 3, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 3, frame_digest = "full"))
  in_a <- as.data.frame(s)[s$stratum == "a", ]
  expect_true(1L %in% in_a$id)
  expect_equal(sum(in_a$.weight == 1), 1L)
  expect_equal(brewer_variance(s), brewer_by_hand(s, frame, exact = TRUE))
})

## T3. Below a first stage, and methods that only declare the family

test_that("a Brewer first stage of two primary units composes with the stage below", {
  skip_if_not_installed("survey")
  frame <- withr::with_seed(8, {
    f <- data.frame(ea = rep(1:24, each = 6), stratum = rep(c("a", "b",
      "c"), each = 48), hh = 1:144)
    f$mos <- rep(stats::runif(24, 1, 3), each = 6)
    f$y <- stats::rnorm(144, 10 + f$ea / 4)
    f
  })
  s <- sampling_design() |>
    add_stage() |> stratify_by(stratum) |> cluster_by(ea) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |> draw(n = 3) |>
    execute(frame, seed = 2, frame_digest = "full")
  df <- as.data.frame(s)
  eas <- frame[!duplicated(frame$ea), ]
  hand <- sum(vapply(split(df, df$stratum), function(rows) {
    pool <- eas[eas$stratum == rows$stratum[1], ]
    pik <- 2 * pool$mos / sum(pool$mos)
    taken <- match(unique(rows$ea), pool$ea)
    u <- rows$.weight * rows$y
    totals <- tapply(u, rows$ea, sum)[as.character(pool$ea[taken])]
    joint <- brewer_pair(pik, taken[1], taken[2])
    first <- (pik[taken[1]] * pik[taken[2]] - joint) / joint *
      (totals[1] - totals[2])^2
    # Each EA's SRS of 3 from 6 on the weighted values, times its chance.
    within <- tapply(u, rows$ea, function(v) {
      3 / 2 * (1 - 3 / 6) * sum((v - mean(v))^2)
    })[as.character(pool$ea[taken])]
    first + sum(pik[taken] * within)
  }, numeric(1)))
  expect_equal(brewer_variance(s), hand)
})

test_that("a registered method of the Brewer family keeps the approximation", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_two"), add = TRUE)
  sondage::register_method("test_two", "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      sondage::unequal_prob_wor(pik, method = "sampford")$sample
    },
    joint_fn = function(pik, sample_idx = NULL, ...) {
      sondage::joint_inclusion_prob(pik, method = "sampford",
        sample = sample_idx)
    },
    variance_family = "pps_brewer", probabilities = "exact")
  frame <- brewer_frame()
  s <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 2, method = "pps_test_two", mos = mos) |>
    execute(frame, seed = 3, frame_digest = "full")
  expect_equal(brewer_variance(s), brewer_by_hand(s, frame, exact = FALSE))
})

test_that("the stage's joint probabilities are fetched quietly, or not at all", {
  # Strata of three draws or more keep Brewer's approximation, so a warning
  # about their approximate matrix does not concern this route.
  local_mocked_bindings(
    variance_stage_joint = function(...) {
      rlang::warn("poor", class = "samplyr_warning_joint_approximation")
      "the joint"
    }
  )
  expect_no_warning(
    got <- variance_brewer_joint(NULL, NULL, NULL, NULL, NULL, NULL, NULL,
      NULL)
  )
  expect_identical(got, "the joint")
  local_mocked_bindings(
    variance_stage_joint = function(...) {
      abort_samplyr("no record", class = "samplyr_error_digest_summarized")
    }
  )
  expect_null(variance_brewer_joint(NULL, NULL, NULL, NULL, NULL, NULL, NULL,
    NULL))
  expect_error(
    variance_brewer_joint(NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL,
      required = TRUE),
    class = "samplyr_error_digest_summarized"
  )
})
