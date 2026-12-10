## Brewer stages under the generalized replicates

## Sen-Yates-Grundy takes Brewer's joint probabilities wherever sondage
## gives them exactly: two draws in a pool, or a pool small enough to
## enumerate. A larger pool keeps Brewer's approximation.

brewer_frame <- function() {
  withr::with_seed(6, {
    frame <- data.frame(
      id = 1:40,
      stratum = rep(c("a", "b", "c", "d"), each = 10),
      mos = stats::runif(40, 1, 3)
    )
    frame$y <- 5 * frame$mos + stats::rnorm(40)
    frame
  })
}

brewer_variance <- function(s, type = "gen_boot", ...) {
  rep <- if (identical(type, "gen_boot")) {
    as_svrepdesign(
      s,
      type = type,
      replicates = 200,
      variance_options = list(exact_vcov = TRUE, ...)
    )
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
  pik[k] *
    pik[l] *
    (1 / (n - 2 * pik[k]) + 1 / (n - 2 * pik[l])) /
    sum(below * (n - below) / (n - 2 * below))
}

## Sen-Yates-Grundy on the sampled units of a pool
syg_by_hand <- function(pik, joint, z) {
  pairs <- utils::combn(length(z), 2L)
  sum(apply(pairs, 2L, function(p) {
    k <- p[1]
    l <- p[2]
    (pik[k] * pik[l] - joint[k, l]) / joint[k, l] * (z[k] - z[l])^2
  }))
}

## The variance by hand: Sen-Yates-Grundy where `exact` is asked and the
## stratum holds at most `enumerable` units drawn by chance, with the joint
## probabilities of the enumerated design, and Brewer's approximation
## elsewhere. A unit taken for sure is left out of both.
brewer_by_hand <- function(s, frame, exact, enumerable = 20L) {
  sum(vapply(
    split(as.data.frame(s), s$stratum),
    function(rows) {
      pool <- frame[frame$stratum == rows$stratum[1], ]
      pik <- sondage::inclusion_prob(pool$mos, nrow(rows))
      at <- match(rows$id, pool$id)
      at <- at[pik[at] < 1]
      z <- (rows$y[match(pool$id[at], rows$id)]) / pik[at]
      n <- length(at)
      live <- which(pik < 1)
      if (exact && n == 2L) {
        joint <- brewer_pair(pik, at[1], at[2])
        (pik[at[1]] * pik[at[2]] - joint) / joint * (z[1] - z[2])^2
      } else if (exact && length(live) <= enumerable) {
        joint <- enum_joint_hits(enum_brewer(pik[live]))
        pos <- match(at, live)
        syg_by_hand(pik[at], joint[pos, pos, drop = FALSE], z)
      } else {
        n / (n - 1) * sum((1 - pik[at]) * (z - mean(z))^2)
      }
    },
    numeric(1)
  ))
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
    drop(variance_block_quad(
      variance_kernel_brewer(pik[s]),
      matrix(z[s], ncol = 1L)
    ))
  }
  expect_gt(abs(enum_expect(design, approximate) / truth - 1), 0.02)
})

test_that("sondage's Brewer matrix is the enumerated design for three and four draws", {
  pik <- c(0.72, 0.41, 0.33, 0.28, 0.16, 0.10, 0.55, 0.45)
  for (n in 3:4) {
    p <- sondage::inclusion_prob(pik, n)
    expect_true(samplyr:::brewer_joint_is_exact(p))
    expect_equal(
      sondage::joint_inclusion_prob(p, method = "brewer"),
      enum_joint_hits(enum_brewer(p)),
      tolerance = 1e-12,
      info = n
    )
  }
})

test_that("samplyr calls exact only a Brewer matrix sondage computes exactly", {
  skip_if_slow()
  # On a fixed size, a unit's pairs sum to (n - 1) times its chance. The
  # exact matrix meets that and the approximation does not, at unequal
  # chances. Both sides of each limit of sondage's rule are here.
  matrix_is_exact <- function(pik) {
    joint <- sondage::joint_inclusion_prob(pik, method = "brewer")
    live <- pik > 0 & pik < 1
    n <- round(sum(pik[live]))
    d <- diag(joint)[live]
    max(abs(rowSums(joint[live, live]) - d - (n - 1) * d)) < 1e-10
  }
  grid <- data.frame(
    m = c(6, 40, 6, 20, 21, 22, 347, 348, 105, 106, 55, 56, 60),
    n = c(2, 2, 3, 10, 10, 11, 3, 3, 4, 4, 5, 5, 21),
    exact = c(
      TRUE,
      TRUE,
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      FALSE
    )
  )
  checked <- character(0)
  for (i in seq_len(nrow(grid))) {
    base <- withr::with_seed(
      i,
      sondage::inclusion_prob(
        stats::runif(grid$m[i], 1, 2),
        grid$n[i]
      )
    )
    for (padded in c(FALSE, TRUE)) {
      # A unit at 1 and a unit at 0 are not drawn by chance.
      pik <- if (padded) c(base, 1, 0) else base
      label <- paste(grid$m[i], grid$n[i], padded)
      ours <- samplyr:::brewer_joint_is_exact(pik)
      expect_identical(ours, grid$exact[i], info = label)
      # What protects the variance: exact here means exact in sondage.
      if (ours) {
        expect_true(matrix_is_exact(pik), info = label)
      }
      checked <- c(checked, label)
    }
  }
  expect_length(unique(checked), 26L)
  # sondage only widens its rule. When this fails, widen samplyr's copy.
  for (i in which(!grid$exact)) {
    pik <- withr::with_seed(
      i,
      sondage::inclusion_prob(
        stats::runif(grid$m[i], 1, 2),
        grid$n[i]
      )
    )
    expect_false(matrix_is_exact(pik), info = paste(grid$m[i], grid$n[i]))
  }
})

test_that("each row keeps its exact flag when the blocks are put in sample order", {
  exact <- matrix(c(0.5, 0.2, 0.2, 0.4), 2L)
  attr(exact, "exact") <- c(TRUE, TRUE)
  approximate <- matrix(0.3, 1L, 1L)
  attr(approximate, "exact") <- FALSE
  rest <- matrix(0.6, 1L, 1L)
  blocks <- list(
    samplyr:::with_joint_rank(exact, c(3L, 1L)),
    samplyr:::with_joint_rank(approximate, 2L),
    samplyr:::with_joint_rank(rest, 4L)
  )
  joint <- samplyr:::order_by_joint_rank(samplyr:::assemble_block_diagonal(
    blocks
  ))
  expect_equal(diag(joint), c(0.4, 0.3, 0.5, 0.6))
  # A block without flags counts as approximate.
  expect_identical(attr(joint, "exact"), c(TRUE, FALSE, TRUE, FALSE))
})

## T2. Strata whose joint probabilities are exact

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
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 2, method = "pps_brewer", mos = mos)
  full <- execute(design, frame, seed = 3, frame_digest = "full")
  summarized <- execute(design, frame, seed = 3)
  exact <- brewer_by_hand(full, frame, exact = TRUE)
  approximate <- brewer_by_hand(full, frame, exact = FALSE)
  expect_equal(brewer_variance(full, pps_brewer = "approximate"), approximate)
  expect_equal(brewer_variance(full, pps_brewer = "syg"), exact)
  expect_equal(brewer_variance(full, pps_brewer = "auto"), exact)
  expect_equal(
    brewer_variance(summarized, pps_brewer = "approximate"),
    approximate
  )
  # Required, the form refuses a record without the chances.
  expect_error(
    brewer_variance(summarized, pps_brewer = "syg"),
    class = "samplyr_error_variance_joint_unavailable"
  )
  expect_error(
    brewer_variance(full, pps_brewer = "exact"),
    class = "samplyr_error_variance_options"
  )
  # Strata of three draws among ten are exact too, so their record is read.
  three <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 3, method = "pps_brewer", mos = mos)
  summarized <- execute(three, frame, seed = 3)
  full <- execute(three, frame, seed = 3, frame_digest = "full")
  expect_equal(
    brewer_variance(summarized, pps_brewer = "auto"),
    brewer_by_hand(summarized, frame, exact = FALSE)
  )
  expect_error(
    brewer_variance(summarized, pps_brewer = "syg"),
    class = "samplyr_error_variance_joint_unavailable"
  )
  expect_equal(
    brewer_variance(full, pps_brewer = "syg"),
    brewer_by_hand(full, frame, exact = TRUE)
  )
})

test_that("strata of every take small enough take Sen-Yates-Grundy, without a warning", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  s <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(a = 2, b = 3, c = 2, d = 4), method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 3, frame_digest = "full")
  expect_no_warning(got <- brewer_variance(s))
  expect_equal(got, brewer_by_hand(s, frame, exact = TRUE))
  expect_false(isTRUE(all.equal(got, brewer_by_hand(s, frame, FALSE))))
  expect_equal(brewer_variance(s, "fay_gen_rep"), got)
})

test_that("a stratum too large to enumerate keeps Brewer's approximation", {
  skip_if_not_installed("survey")
  # The large stratum takes one unit for sure and three draws among the
  # other 348, past sondage's rule. The small one takes three among 12,
  # within it. The large stratum's sizes are unequal, so the two forms
  # differ there.
  frame <- withr::with_seed(11, {
    f <- data.frame(
      id = 1:361,
      stratum = rep(c("big", "small"), c(349, 12)),
      mos = stats::runif(361, 1, 3)
    )
    f$mos[1] <- 5000
    f$y <- 5 * pmin(f$mos, 3) + stats::rnorm(361)
    f
  })
  s <- suppressMessages(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = c(big = 4, small = 3), method = "pps_brewer", mos = mos) |>
      execute(frame, seed = 4, frame_digest = "full"),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(sum(s$.weight == 1), 1L)
  input <- samplyr:::build_variance_input(s)$stages[[1]]
  by_draw <- s$.weight > 1
  flags <- tapply(
    input$joint$exact[input$unit][by_draw],
    s$stratum[by_draw],
    unique
  )
  expect_identical(as.logical(flags[c("big", "small")]), c(FALSE, TRUE))
  expect_equal(brewer_variance(s), brewer_by_hand(s, frame, exact = TRUE))
  # Sen-Yates-Grundy on the approximate matrix, which the large stratum
  # would take if it were read as exact, differs from the approximation.
  big <- s[s$stratum == "big" & by_draw, ]
  pool <- frame[frame$stratum == "big", ]
  pik <- sondage::inclusion_prob(pool$mos, 4)
  live <- which(pik < 1)
  at <- match(match(big$id, pool$id), live)
  syg_big <- syg_by_hand(
    pik[live][at],
    sondage::joint_inclusion_prob(pik[live], method = "brewer", sample = at),
    big$y / pik[live][at]
  )
  approx_big <- 3 /
    2 *
    sum(
      (1 - pik[live][at]) *
        (big$y / pik[live][at] - mean(big$y / pik[live][at]))^2
    )
  expect_false(isTRUE(all.equal(syg_big, approx_big)))
  # The flags stay inside the variance code.
  expect_null(attr(joint_expectation(s)[[1]], "exact"))
})

test_that("two draws left after a unit taken for sure take Sen-Yates-Grundy", {
  skip_if_not_installed("survey")
  frame <- brewer_frame()
  # One unit of stratum a holds more than a third of its size.
  frame$mos[1] <- 20
  s <- suppressMessages(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 3, method = "pps_brewer", mos = mos) |>
      execute(frame, seed = 3, frame_digest = "full"),
    classes = "samplyr_message_certainty_selected"
  )
  in_a <- as.data.frame(s)[s$stratum == "a", ]
  expect_true(1L %in% in_a$id)
  expect_equal(sum(in_a$.weight == 1), 1L)
  expect_equal(brewer_variance(s), brewer_by_hand(s, frame, exact = TRUE))
})

## T3. Below a first stage, and methods that only declare the family

test_that("a Brewer first stage of two primary units composes with the stage below", {
  skip_if_not_installed("survey")
  frame <- withr::with_seed(8, {
    f <- data.frame(
      ea = rep(1:24, each = 6),
      stratum = rep(c("a", "b", "c"), each = 48),
      hh = 1:144
    )
    f$mos <- rep(stats::runif(24, 1, 3), each = 6)
    f$y <- stats::rnorm(144, 10 + f$ea / 4)
    f
  })
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(ea) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 2, frame_digest = "full")
  df <- as.data.frame(s)
  eas <- frame[!duplicated(frame$ea), ]
  hand <- sum(vapply(
    split(df, df$stratum),
    function(rows) {
      pool <- eas[eas$stratum == rows$stratum[1], ]
      pik <- 2 * pool$mos / sum(pool$mos)
      taken <- match(unique(rows$ea), pool$ea)
      u <- rows$.weight * rows$y
      totals <- tapply(u, rows$ea, sum)[as.character(pool$ea[taken])]
      joint <- brewer_pair(pik, taken[1], taken[2])
      first <- (pik[taken[1]] * pik[taken[2]] - joint) /
        joint *
        (totals[1] - totals[2])^2
      # Each EA's SRS of 3 from 6 on the weighted values, times its chance.
      within <- tapply(u, rows$ea, function(v) {
        3 / 2 * (1 - 3 / 6) * sum((v - mean(v))^2)
      })[as.character(pool$ea[taken])]
      first + sum(pik[taken] * within)
    },
    numeric(1)
  ))
  expect_equal(brewer_variance(s), hand)
})

test_that("a registered method of the Brewer family keeps the approximation", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_two"), add = TRUE)
  sondage::register_method(
    "test_two",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      sondage::unequal_prob_wor(pik, method = "sampford")$sample
    },
    joint_fn = function(pik, sample_idx = NULL, ...) {
      sondage::joint_inclusion_prob(
        pik,
        method = "sampford",
        sample = sample_idx
      )
    },
    variance_family = "pps_brewer",
    probabilities = "exact"
  )
  frame <- brewer_frame()
  s <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 2, method = "pps_test_two", mos = mos) |>
    execute(frame, seed = 3, frame_digest = "full")
  expect_equal(brewer_variance(s), brewer_by_hand(s, frame, exact = FALSE))
})

test_that("the stage's joint probabilities are fetched quietly, or not at all", {
  # A stratum too large to enumerate keeps Brewer's approximation, so a
  # warning about its approximate matrix does not concern this route.
  local_mocked_bindings(
    variance_stage_joint = function(...) {
      rlang::warn("poor", class = "samplyr_warning_joint_approximation")
      "the joint"
    }
  )
  expect_no_warning(
    got <- variance_brewer_joint(NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL)
  )
  expect_identical(got, "the joint")
  local_mocked_bindings(
    variance_stage_joint = function(...) {
      abort_samplyr("no record", class = "samplyr_error_digest_summarized")
    }
  )
  expect_null(variance_brewer_joint(
    NULL,
    NULL,
    NULL,
    NULL,
    NULL,
    NULL,
    NULL,
    NULL
  ))
  expect_error(
    variance_brewer_joint(
      NULL,
      NULL,
      NULL,
      NULL,
      NULL,
      NULL,
      NULL,
      NULL,
      required = TRUE
    ),
    class = "samplyr_error_digest_summarized"
  )
})
