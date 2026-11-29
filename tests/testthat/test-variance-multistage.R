## Two-stage forms against enumeration of every sample (WS2)

## The form is G Sigma_I G' + blockdiag(c_i Sigma_2|i) on the weighted-value
## scale, with c_i = pi_Ii for HT and SYG at the first stage and c_i = 1 for
## a primary unit taken with certainty (Sarndal, Swensson and Wretman 1992,
## Result 4.3.1). Each test enumerates every two-stage sample (rung 2).

## Primary units and their elements: unit i has three elements, SRSWOR of
## two within each selected unit.
two_stage_y <- c(4, 9, 1, 7, 3, 6, 2, 8, 5, 5, 1, 9, 6, 2, 2)
two_stage_psu <- rep(1:5, each = 3)

## The two-stage form of one sample, with the first-stage kernel `kernel`
## ("ht" or "syg") built from the first stage's joint probabilities.
two_stage_estimate <- function(
  hits,
  pik_1,
  joint_1,
  kernel,
  m = 2,
  M = 3,
  power = 1
) {
  rows <- which(hits == 1)
  psu <- two_stage_psu[rows]
  units <- unique(psu)
  u <- two_stage_y[rows] / (pik_1[psu] * m / M)
  unit <- match(psu, units)
  certain <- pik_1[units] >= 1
  terms <- list()
  if (any(!certain)) {
    s <- units[!certain]
    block <- if (kernel == "ht") {
      variance_kernel_ht(pik_1[s], joint_1[s, s, drop = FALSE], "t")
    } else {
      variance_kernel_syg(pik_1[s], joint_1[s, s, drop = FALSE], "t")
    }
    first <- match(psu, s)
    terms[[1]] <- variance_term(first, list(block), list(seq_along(s)))
  }
  within <- lapply(units, function(i) {
    variance_block_scale(variance_kernel_srswor(m, m / M), pik_1[i]^power)
  })
  terms[[length(terms) + 1L]] <- variance_term(
    seq_along(rows),
    within,
    lapply(units, function(i) which(psu == i))
  )
  variance_form_quad(variance_form(terms, length(rows)), u)[1, 1]
}

two_stage_truth <- function(design, pik_1, m = 2, M = 3) {
  mu <- pik_1[two_stage_psu] * m / M
  enum_variance(design, enum_ht_total(two_stage_y, mu))
}

test_that("a CPS or Sampford first stage and SRS within are unbiased", {
  firsts <- list(
    cps = enum_cps(c(1, 2, 0.5, 3, 1.5), 2),
    sampford = enum_sampford(c(0.3, 0.6, 0.45, 0.25, 0.4))
  )
  within <- rep(list(enum_srswor(3, 2)), 5)
  checked <- character(0)
  for (name in names(firsts)) {
    first <- firsts[[name]]
    pik_1 <- enum_mean_hits(first)
    joint_1 <- enum_joint_hits(first)
    design <- enum_two_stage(first, within)
    truth <- two_stage_truth(design, pik_1)
    for (kernel in c("ht", "syg")) {
      estimate <- sum(
        design$prob *
          apply(
            design$hits,
            1L,
            two_stage_estimate,
            pik_1 = pik_1,
            joint_1 = joint_1,
            kernel = kernel
          )
      )
      expect_equal(
        estimate,
        truth,
        tolerance = 1e-10,
        info = paste(name, kernel)
      )
      checked <- c(checked, paste(name, kernel))
    }
  }
  expect_setequal(
    checked,
    c("cps ht", "cps syg", "sampford ht", "sampford syg")
  )
})

test_that("a certainty primary unit with subsampling has multiplier one", {
  # Unit 1 is always taken. Units 2 to 5 are drawn by Sampford, two of four.
  first <- enum_independent(
    enum_design(matrix(1), 1),
    enum_sampford(c(0.6, 0.45, 0.55, 0.4))
  )
  pik_1 <- enum_mean_hits(first)
  expect_equal(pik_1[1], 1)
  joint_1 <- enum_joint_hits(first)
  design <- enum_two_stage(first, rep(list(enum_srswor(3, 2)), 5))
  truth <- two_stage_truth(design, pik_1)
  for (kernel in c("ht", "syg")) {
    estimate <- sum(
      design$prob *
        apply(
          design$hits,
          1L,
          two_stage_estimate,
          pik_1 = pik_1,
          joint_1 = joint_1,
          kernel = kernel
        )
    )
    expect_equal(estimate, truth, tolerance = 1e-10, info = kernel)
  }
  # The squared multiplier, the natural mistake, is biased.
  squared <- sum(
    design$prob *
      apply(
        design$hits,
        1L,
        two_stage_estimate,
        pik_1 = pik_1,
        joint_1 = joint_1,
        kernel = "syg",
        power = 2
      )
  )
  expect_gt(abs(squared / truth - 1), 0.01)
})

test_that("an executed two-stage sample gets the enumerated form", {
  # Two strata of primary units drawn by Sampford, SRS within. The
  # expected value is the form of the same sample built from the
  # enumerated joint probabilities of each stratum's units, so it checks
  # the matching of clustered units across strata and the multipliers.
  sizes <- c(3, 6, 4.5, 7.5, 5, 4, 2, 2, 5, 3, 4, 4)
  # Primary unit ids repeat in each stratum, as ids nested in strata do.
  frame <- data.frame(
    psu = rep(rep(1:6, each = 3), 2),
    h = rep(c("a", "b"), each = 18),
    size = rep(sizes, each = 3),
    y = c(two_stage_y, two_stage_y, two_stage_y[1:6])
  )
  checked <- 0L
  for (seed in 1:3) {
    s <- sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_sampford", mos = size) |>
      add_stage() |>
      draw(n = 2) |>
      execute(frame, seed = seed, frame_digest = "full")
    input <- build_variance_input(s)
    got <- variance_input_total(input, build_variance_form(input), input$rows$y)
    want <- 0
    for (h in c("a", "b")) {
      own <- sizes[if (h == "a") 1:6 else 7:12]
      pik <- 3 * own / sum(own)
      joint <- enum_joint_hits(enum_sampford(pik))
      chosen <- unique(s$psu[s$h == h])
      k <- chosen
      t_hat <- vapply(
        chosen,
        function(i) {
          3 * mean(s$y[s$psu == i & s$h == h])
        },
        0
      )
      z <- t_hat / pik[k]
      w <- (tcrossprod(pik[k]) - joint[k, k]) / joint[k, k]
      diag(w) <- 0
      want <- want + sum(w * outer(z, z, "-")^2) / 2
      want <- want +
        sum(vapply(
          seq_along(chosen),
          function(j) {
            y <- s$y[s$psu == chosen[j] & s$h == h]
            3^2 * (1 - 2 / 3) * stats::var(y) / 2 / pik[k[j]]
          },
          0
        ))
    }
    expect_equal(got, want, tolerance = 1e-10, info = seed)
    checked <- checked + 1L
  }
  expect_equal(checked, 3L)
})
