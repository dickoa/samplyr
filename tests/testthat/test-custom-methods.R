# Tests for custom registered sondage methods flowing through samplyr

# Deterministic WOR: always picks the n units with largest pik
toy_wor_fn <- function(pik, n = NULL, prn = NULL, ...) {
  order(pik, decreasing = TRUE)[seq_len(n)]
}

# Deterministic WOR with PRN support
toy_prn_fn <- function(pik, n = NULL, prn = NULL, ...) {
  if (is.null(prn)) {
    prn <- runif(length(pik))
  }
  which(prn < pik)
}

# Simple joint: outer product (independent approximation)
toy_joint_fn <- function(pik, sample_idx = NULL, ...) {
  if (!is.null(sample_idx)) {
    pik <- pik[sample_idx]
  }
  J <- outer(pik, pik)
  diag(J) <- pik
  J
}

# Deterministic WR: multinomial-like, always pick top-prob units
toy_wr_fn <- function(hits, n = NULL, prn = NULL, ...) {
  sample.int(length(hits), size = n, replace = TRUE, prob = hits)
}

# Deterministic WR method when PRNs are supplied, so PRN forwarding is
# observable without depending on the ambient RNG stream.
toy_wr_prn_fn <- function(hits, n = NULL, prn = NULL, ...) {
  if (is.null(prn)) {
    prn <- runif(length(hits))
  }
  selected <- order(prn)[seq_len(min(n, length(hits)))]
  rep(selected, length.out = n)
}

set.seed(20260328)
custom_frame <- data.frame(
  id = seq_len(100),
  region = factor(rep(c("North", "South"), each = 50)),
  size = c(runif(50, 10, 100), runif(50, 5, 50)),
  prn_col = runif(100)
)

test_that("draw() accepts registered custom methods", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  design <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size)

  expect_s3_class(design, "sampling_design")
  expect_equal(design$stages[[1]]$draw_spec$method, "pps_test_wor")
  expect_equal(design$stages[[1]]$draw_spec$method_type, "wor")
  expect_true(design$stages[[1]]$draw_spec$method_fixed)
})

test_that("draw() rejects unregistered custom methods", {
  expect_error(
    sampling_design() |> draw(n = 10, method = "pps_nonexistent", mos = size),
    "Unknown sampling method",
    class = "samplyr_error_unknown_method"
  )
})

test_that("draw() requires mos for custom methods", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |> draw(n = 10, method = "pps_test_wor"),
    "mos",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("draw() validates frac <= 1 for custom WOR methods", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |> draw(frac = 1.5, method = "pps_test_wor", mos = size),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
  )
})

test_that("draw() validates PRN support for custom methods", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    supports_prn = FALSE,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_test_wor", mos = size, prn = prn_col),
    "permanent random numbers",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("draw() accepts PRN for custom methods that support it", {
  on.exit(sondage::unregister_method("test_prn"), add = TRUE)
  sondage::register_method(
    "test_prn",
    "wor",
    sample_fn = toy_prn_fn,
    fixed_size = FALSE,
    supports_prn = TRUE,
    probabilities = "exact"
  )

  design <- sampling_design() |>
    draw(n = 20, method = "pps_test_prn", mos = size, prn = prn_col)
  expect_equal(design$stages[[1]]$draw_spec$prn, "prn_col")
})

test_that("execute() works with custom WOR method", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)

  expect_s3_class(result, "tbl_sample")
  expect_equal(nrow(result), 10)
  expect_true(".weight_1" %in% names(result))
  expect_true(".fpc_1" %in% names(result))
  # WOR: FPC should be finite
  expect_true(all(is.finite(result$.fpc_1)))
})

test_that("execute() works with stratified custom WOR method", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)

  expect_s3_class(result, "tbl_sample")
  # n = 10 per stratum x 2 strata = 20
  expect_equal(nrow(result), 20)
  expect_equal(length(unique(result$region)), 2)
})

test_that("execute() works with custom WR method", {
  on.exit(sondage::unregister_method("test_wr"), add = TRUE)
  sondage::register_method(
    "test_wr",
    "wr",
    sample_fn = toy_wr_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr", mos = size) |>
    execute(custom_frame, seed = 1)

  expect_s3_class(result, "tbl_sample")
  # WR: FPC should be Inf
  expect_true(all(is.infinite(result$.fpc_1)))
  # WR: .draw column
  expect_true(".draw_1" %in% names(result))
})

test_that("custom WR PRN controls non-certainty selection", {
  on.exit(sondage::unregister_method("test_wr_prn"), add = TRUE)
  sondage::register_method(
    "test_wr_prn",
    "wr",
    sample_fn = toy_wr_prn_fn,
    supports_prn = TRUE,
    probabilities = "exact"
  )
  frame <- data.frame(
    id = seq_len(20),
    size = rep(1, 20),
    u = (seq_len(20) - 0.5) / 20
  )
  design <- sampling_design() |>
    draw(n = 8, method = "pps_test_wr_prn", mos = size, prn = u)

  first <- execute(design, frame, seed = 1)
  second <- execute(design, frame, seed = 999)
  changed <- frame
  changed$u <- rev(changed$u)
  third <- execute(design, changed, seed = 1)

  expect_identical(first$id, second$id)
  expect_false(identical(first$id, third$id))
  expect_false(any(first$.certainty_1))
})

test_that("custom WR methods must declare PRN support", {
  on.exit(sondage::unregister_method("test_wr_no_prn"), add = TRUE)
  sondage::register_method(
    "test_wr_no_prn",
    "wr",
    sample_fn = toy_wr_fn,
    supports_prn = FALSE,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 8, method = "pps_test_wr_no_prn", mos = size, prn = prn_col),
    "permanent random numbers",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("execute() works with custom random-size PRN method", {
  on.exit(sondage::unregister_method("test_prn"), add = TRUE)
  sondage::register_method(
    "test_prn",
    "wor",
    sample_fn = toy_prn_fn,
    fixed_size = FALSE,
    supports_prn = TRUE,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(frac = 0.3, method = "pps_test_prn", mos = size, prn = prn_col) |>
    execute(custom_frame, seed = 1)

  expect_s3_class(result, "tbl_sample")
  expect_true(nrow(result) > 0)
})

test_that("certainty selection works with custom WOR method", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  # Extreme skew: one unit dominates
  cert_frame <- data.frame(
    id = 1:20,
    size = c(1000, rep(1, 19))
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_test_wor", mos = size, certainty_prop = 0.5) |>
    execute(cert_frame, seed = 1)

  expect_s3_class(result, "tbl_sample")
  expect_true(".certainty_1" %in% names(result))
  expect_true(any(result$.certainty_1))
})

test_that("joint_expectation() works with custom WOR method + joint_fn", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    joint_fn = toy_joint_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)

  jip <- joint_expectation(result, custom_frame)
  expect_type(jip, "list")
  stage1 <- jip$stage_1
  expect_true(is.matrix(stage1))
  expect_equal(nrow(stage1), 10)
  expect_true(isSymmetric(stage1))
})

test_that("a poor approximation of the joint probabilities is reported once per stage", {
  on.exit(sondage::unregister_method("test_poor"), add = TRUE)
  # A joint function that flags its pool as sondage's approximation does.
  poor_joint_fn <- function(pik, sample_idx = NULL, ...) {
    warning(structure(
      class = c(
        "sondage_warning_high_entropy_defect",
        "sondage_warning",
        "warning",
        "condition"
      ),
      list(
        message = "sondage's own wording",
        call = NULL,
        defect = max(pik) / 4
      )
    ))
    toy_joint_fn(pik, sample_idx)
  }
  sondage::register_method(
    "test_poor",
    "wor",
    sample_fn = toy_wor_fn,
    joint_fn = poor_joint_fn,
    probabilities = "exact"
  )
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 5, method = "pps_test_poor", mos = size) |>
    execute(custom_frame, seed = 1)
  caught <- list()
  joint <- withCallingHandlers(
    joint_expectation(s, custom_frame),
    warning = function(w) {
      caught[[length(caught) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  # Two strata were flagged, and one warning names the stage and its worst.
  expect_length(caught, 1L)
  expect_s3_class(caught[[1]], "samplyr_warning_joint_approximation")
  text <- conditionMessage(caught[[1]])
  expect_match(text, "stage 1", fixed = TRUE)
  expect_match(text, "pps_test_poor", fixed = TRUE)
  expect_match(text, "2 of", fixed = TRUE)
  expect_match(text, "pps_cps", fixed = TRUE)
  expect_false(grepl("sondage's own wording", text, fixed = TRUE))
  frame_pik <- unlist(lapply(
    split(custom_frame$size, custom_frame$region),
    function(x) 5 * x / sum(x)
  ))
  expect_match(text, as.character(signif(max(frame_pik) / 4, 3)), fixed = TRUE)
  expect_true(is.matrix(joint$stage_1))
  # The frame digest's route reports it too.
  full <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 5, method = "pps_test_poor", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  expect_warning(
    joint_expectation(full),
    class = "samplyr_warning_joint_approximation"
  )
  # A joint function that flags nothing gives no warning.
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    joint_fn = toy_joint_fn,
    probabilities = "exact"
  )
  fine <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)
  expect_no_warning(joint_expectation(fine, custom_frame))
})

joint_route_row <- function(s, frame) {
  rows <- variance_estimators(s, frame)
  as.list(rows[rows$estimator == "Linearization, joint probabilities", ])
}

test_that("a registered method without joint_fn is a typed error", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  on.exit(sondage::unregister_method("test_wr"), add = TRUE)
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_wr",
    "wr",
    sample_fn = toy_wr_fn,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = function(pik, aux = NULL, ...) {
      sondage::balanced_wor(pik, aux = aux)$sample
    },
    probabilities = "exact"
  )

  wor <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  cube <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 5, method = "balanced_test_cube", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  for (s in list(wor, cube)) {
    for (frame in list(custom_frame, NULL)) {
      expect_error(
        joint_expectation(s, frame),
        "Joint inclusion probabilities are not available.*registered without",
        class = "samplyr_error_joint_method_unsupported"
      )
    }
    row <- joint_route_row(s, custom_frame)
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, "samplyr_error_joint_method_unsupported")
    expect_match(row$note, "registered without joint_fn")
  }

  wr <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  for (frame in list(custom_frame, NULL)) {
    expect_error(
      joint_expectation(wr, frame),
      "Joint expected hits are not available.*registered without",
      class = "samplyr_error_joint_method_unsupported"
    )
  }
})

test_that("a registered joint_fn supplies the matrix and is not called approximate", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  calls <- new.env()
  calls$n <- 0L
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    joint_fn = function(pik, sample_idx = NULL, ...) {
      calls$n <- calls$n + 1L
      toy_joint_fn(pik, sample_idx)
    },
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")

  from_frame <- joint_expectation(s, custom_frame)$stage_1
  from_digest <- joint_expectation(s)$stage_1
  expect_identical(calls$n, 2L)
  pik <- 1 / s$.weight
  expect_equal(unname(from_frame), toy_joint_fn(pik))
  expect_equal(from_digest, from_frame)

  row <- joint_route_row(s, custom_frame)
  expect_identical(row$status, "supported")
  expect_identical(row$note, NA_character_)
})

test_that("joint_expectation() stops with an error on a method no longer registered", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    joint_fn = toy_joint_fn,
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)
  sondage::unregister_method("test_wor")

  expect_error(
    joint_expectation(s, custom_frame),
    "not registered in this session",
    class = "samplyr_error_unknown_method"
  )
})

test_that("joint_expectation() forwards nsim to registered WR joint_fn", {
  on.exit(sondage::unregister_method("test_wr_nsim"), add = TRUE)
  seen <- new.env(parent = emptyenv())
  joint_fn <- function(hits, sample_idx = NULL, nsim = 10000L, ...) {
    seen$nsim <- nsim
    if (!is.null(sample_idx)) {
      hits <- hits[sample_idx]
    }
    out <- outer(hits, hits)
    diag(out) <- hits
    out
  }
  sondage::register_method(
    "test_wr_nsim",
    "wr",
    sample_fn = toy_wr_fn,
    joint_fn = joint_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr_nsim", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")

  expect_no_error(joint_expectation(result, custom_frame, nsim = 37L))
  expect_identical(seen$nsim, 37L)
  expect_no_error(joint_expectation(result, nsim = 41L))
  expect_identical(seen$nsim, 41L)
})

test_that("nsim goes only to a registered joint_fn that declares it", {
  on.exit(sondage::unregister_method("test_wr_plain"), add = TRUE)
  seen <- new.env(parent = emptyenv())
  # No nsim among the formals: sondage stops with an error on one given to such
  # a method.
  joint_fn <- function(hits, sample_idx = NULL, ...) {
    seen$extra <- names(list(...))
    if (!is.null(sample_idx)) {
      hits <- hits[sample_idx]
    }
    out <- outer(hits, hits)
    diag(out) <- hits
    out
  }
  sondage::register_method(
    "test_wr_plain",
    "wr",
    sample_fn = toy_wr_fn,
    joint_fn = joint_fn,
    probabilities = "exact"
  )
  expect_false(joint_reads_nsim("pps_test_wr_plain"))
  expect_false(joint_reads_nsim("pps_chromy"))
  expect_false(joint_reads_nsim("pps_multinomial"))

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr_plain", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  expect_no_error(joint_expectation(result, nsim = 37L))
  expect_false("nsim" %in% seen$extra)

  # A built-in method accepts nsim and does not use it.
  chromy <- sampling_design() |>
    draw(n = 10, method = "pps_chromy", mos = size) |>
    execute(custom_frame, seed = 1, frame_digest = "full")
  expect_identical(
    joint_expectation(chromy, nsim = 37L),
    joint_expectation(chromy)
  )
})

test_that("as_svydesign() works with custom WOR method", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)

  svyd <- as_svydesign(result)
  expect_s3_class(svyd, "survey.design2")
})

test_that("as_svydesign() works with custom WR method", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_wr"), add = TRUE)
  sondage::register_method(
    "test_wr",
    "wr",
    sample_fn = toy_wr_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr", mos = size) |>
    execute(custom_frame, seed = 1)

  svyd <- as_svydesign(result)
  expect_s3_class(svyd, "survey.design2")
})

test_that("summary() works with custom methods", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size) |>
    execute(custom_frame, seed = 1)

  out <- capture.output(summary(result))
  expect_true(any(grepl("pps_test_wor", out)))
})

test_that("summary() shows WR label for custom WR method", {
  on.exit(sondage::unregister_method("test_wr"), add = TRUE)
  sondage::register_method(
    "test_wr",
    "wr",
    sample_fn = toy_wr_fn,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 10, method = "pps_test_wr", mos = size) |>
    execute(custom_frame, seed = 1)

  out <- capture.output(summary(result))
  expect_true(any(grepl("with replacement", out)))
})

## Random-size custom WOR methods (fixed_size = FALSE)

# Poisson-type selection: independent Bernoulli trials against pik
toy_random_wor_fn <- function(pik, n = NULL, prn = NULL, ...) {
  which(runif(length(pik)) < pik)
}

test_that("custom random-size WOR export errors instead of using Brewer", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_rswor"), add = TRUE)
  sondage::register_method(
    "test_rswor",
    "wor",
    sample_fn = toy_random_wor_fn,
    fixed_size = FALSE,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 20, method = "pps_test_rswor", mos = size) |>
    execute(custom_frame, seed = 5)

  # Brewer would silently report near-zero variance for this design
  expect_error(
    as_svydesign(result),
    class = "samplyr_error_custom_random_wor_export"
  )
})

test_that("custom random-size WOR exports with explicit poisson_sampling", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_rswor"), add = TRUE)
  sondage::register_method(
    "test_rswor",
    "wor",
    sample_fn = toy_random_wor_fn,
    fixed_size = FALSE,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 20, method = "pps_test_rswor", mos = size) |>
    execute(custom_frame, seed = 5)

  svyd <- as_svydesign(
    result,
    pps = survey::poisson_sampling(1 / result$.weight)
  )
  expect_s3_class(svyd, "survey.design")

  # Matches the built-in pps_poisson export on the same realization
  builtin <- sampling_design() |>
    draw(n = 20, method = "pps_poisson", mos = size) |>
    execute(custom_frame, seed = 5)
  svyd_builtin <- as_svydesign(builtin)
  se_custom <- as.numeric(survey::SE(survey::svytotal(~id, svyd)))
  expect_gt(se_custom, 0)
  if (identical(sort(result$id), sort(builtin$id))) {
    se_builtin <- as.numeric(survey::SE(survey::svytotal(~id, svyd_builtin)))
    expect_equal(se_custom, se_builtin, tolerance = 1e-8)
  }
})

test_that("custom random-size WOR cannot use fixed-size bootstrap as an escape hatch", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_rswor"), add = TRUE)
  sondage::register_method(
    "test_rswor",
    "wor",
    sample_fn = toy_random_wor_fn,
    fixed_size = FALSE,
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 20, method = "pps_test_rswor", mos = size) |>
    execute(custom_frame, seed = 5)

  expect_error(
    as_svrepdesign(result, type = "subbootstrap", replicates = 20),
    "random-size method",
    class = "samplyr_error_poisson_replicates"
  )
  if (requireNamespace("svrep", quietly = TRUE)) {
    expect_error(
      as_svrepdesign(result, type = "rwyb"),
      "random sample size alone",
      class = "samplyr_error_rwyb_method"
    )
  }
})

## Custom balanced (cube-like) methods, type = "balanced"

# Delegates to the default cube algorithm, on the built-in's RNG path
toy_balanced_fn <- function(pik, aux = NULL, ...) {
  sondage::balanced_wor(pik, aux = aux)$sample
}

toy_spatial_balanced_fn <- function(pik, spread = NULL, ...) {
  if (is.null(spread) || !is.matrix(spread)) {
    stop("spread was not forwarded as a matrix")
  }
  order(spread[, 1]) |> head(round(sum(pik)))
}

test_that("the balanced type is stored as balanced_wor and read under both names", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  # sondage reads "balanced" as its type "balanced_wor".
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )
  expect_identical(
    custom_method_spec("balanced_test_cube")$type,
    "balanced_wor"
  )
  design <- sampling_design() |>
    draw(n = 10, method = "balanced_test_cube", mos = size)
  spec <- design$stages[[1]]$draw_spec
  expect_identical(spec$method_type, "balanced_wor")

  expect_identical(canonical_method_type("balanced"), "balanced_wor")
  expect_identical(canonical_method_type("wr"), "wr")
  expect_null(canonical_method_type(NULL))
  expect_false(is_balanced_type("wor"))
  expect_false(is_balanced_type(NULL))

  # A design that stored the earlier name is the same design.
  earlier <- spec
  earlier$method_type <- "balanced"
  for (one in list(spec, earlier)) {
    expect_true(is_balanced_method(one))
    expect_true(is_wor_method(one))
    expect_identical(encode_method(one)$family, "balanced")
    expect_identical(encode_method(one)$replacement, "without_replacement")
  }
  old_design <- design
  old_design$stages[[1]]$draw_spec <- earlier
  expect_identical(
    execute(old_design, custom_frame, seed = 42)$id,
    execute(design, custom_frame, seed = 42)$id
  )
})

test_that("custom balanced methods execute and match the built-in cube", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )

  s_custom <- sampling_design() |>
    draw(n = 10, method = "balanced_test_cube", mos = size) |>
    execute(custom_frame, seed = 42)
  s_builtin <- sampling_design() |>
    draw(n = 10, method = "cube", mos = size) |>
    execute(custom_frame, seed = 42)

  expect_identical(sort(s_custom$id), sort(s_builtin$id))
  expect_equal(s_custom$.weight, s_builtin$.weight)

  # aux balancing variables flow through
  s_aux <- sampling_design() |>
    draw(n = 10, method = "balanced_test_cube", mos = size, aux = prn_col) |>
    execute(custom_frame, seed = 7)
  s_aux_builtin <- sampling_design() |>
    draw(n = 10, method = "cube", mos = size, aux = prn_col) |>
    execute(custom_frame, seed = 7)
  expect_identical(sort(s_aux$id), sort(s_aux_builtin$id))
})

test_that("custom balanced methods support equal inclusion probabilities", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )

  s_custom <- sampling_design() |>
    draw(n = 10, method = "balanced_test_cube") |>
    execute(custom_frame, seed = 42)
  s_builtin <- sampling_design() |>
    draw(n = 10, method = "cube") |>
    execute(custom_frame, seed = 42)

  expect_identical(sort(s_custom$id), sort(s_builtin$id))
  expect_equal(s_custom$.weight, rep(10, 10))
})

test_that("clustered custom balanced methods receive aggregated aux", {
  on.exit(sondage::unregister_method("test_cluster_aux"), add = TRUE)
  received <- new.env(parent = emptyenv())
  capture_balanced_fn <- function(pik, aux = NULL, ...) {
    received$aux <- aux
    seq_len(as.integer(round(sum(pik))))
  }
  sondage::register_method(
    "test_cluster_aux",
    "balanced",
    sample_fn = capture_balanced_fn,
    supports_aux = TRUE,
    probabilities = "exact"
  )

  frame <- data.frame(
    id = seq_len(8),
    cluster = rep(letters[1:4], c(2, 3, 1, 2)),
    aux_value = c(1, 2, 10, 20, 30, 5, 7, 8)
  )

  sampling_design() |>
    cluster_by(cluster) |>
    draw(
      n = 2,
      method = "balanced_test_cluster_aux",
      aux = aux_value
    ) |>
    execute(frame, seed = 42)

  expect_equal(as.numeric(received$aux[, 1]), c(3, 60, 5, 15))
})

test_that("registered method prefixes agree with their declared family", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_test_cube"),
    "balanced_test_cube",
    class = "samplyr_error_unknown_method"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "balanced_test_wor", mos = size),
    "pps_test_wor",
    class = "samplyr_error_unknown_method"
  )
})

test_that("custom spatial balanced methods receive spread coordinates", {
  on.exit(sondage::unregister_method("test_spread"), add = TRUE)
  sondage::register_method(
    "test_spread",
    "balanced",
    sample_fn = toy_spatial_balanced_fn,
    supports_aux = FALSE,
    supports_spread = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(
      n = 10,
      method = "balanced_test_spread",
      mos = size,
      spread = c(size, prn_col)
    ) |>
    execute(custom_frame, seed = 42)

  expect_equal(nrow(result), 10)
  expected_ids <- custom_frame$id[order(custom_frame$size)[seq_len(10)]]
  expect_equal(sort(result$id), sort(expected_ids))
})

test_that("a method declaring aux and spread receives both", {
  on.exit(sondage::unregister_method("test_both"), add = TRUE)
  received <- NULL
  sondage::register_method(
    "test_both",
    "balanced",
    sample_fn = function(pik, aux = NULL, spread = NULL, ...) {
      received <<- list(aux = aux, spread = spread)
      order(spread[, 1])[seq_len(round(sum(pik)))]
    },
    supports_aux = TRUE,
    supports_spread = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )

  design <- sampling_design() |>
    draw(
      n = 10,
      method = "balanced_test_both",
      aux = size,
      spread = c(prn_col, id)
    )
  result <- execute(design, custom_frame, seed = 42)

  expect_equal(as.numeric(received$aux), custom_frame$size)
  expect_equal(
    unname(received$spread),
    unname(as.matrix(custom_frame[, c("prn_col", "id")]))
  )

  restored <- read_design(design_json(design))
  expect_identical(restored$stages[[1]]$draw_spec$aux, "size")
  expect_identical(
    restored$stages[[1]]$draw_spec$spread,
    c("prn_col", "id")
  )
})

test_that("a method declaring spread still requires coordinates", {
  on.exit(sondage::unregister_method("test_both"), add = TRUE)
  sondage::register_method(
    "test_both",
    "balanced",
    sample_fn = toy_spatial_balanced_fn,
    supports_spread = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "balanced_test_both", aux = size),
    "`spread` coordinates are required",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |> draw(n = 10, method = "balanced_test_both"),
    "`spread` coordinates are required",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |> draw(n = 10, method = "balanced_test_both"),
    "register the function again under another name",
    class = "samplyr_error_draw_method_argument"
  )

  builtin <- tryCatch(
    sampling_design() |> draw(n = 10, method = "lpm2"),
    samplyr_error_draw_method_argument = function(e) e
  )
  expect_s3_class(builtin, "samplyr_error_draw_method_argument")
  expect_match(conditionMessage(builtin), "`spread` coordinates are required")
  expect_no_match(conditionMessage(builtin), "register the function again")
})

test_that("a second registration without spread draws with aux alone", {
  on.exit(sondage::unregister_method("test_opt_spread"), add = TRUE)
  on.exit(sondage::unregister_method("test_opt_aux"), add = TRUE)
  received <- new.env()
  optional_spread_fn <- function(pik, aux = NULL, spread = NULL, ...) {
    received$aux <- aux
    received$spread <- spread
    sondage::balanced_wor(pik, aux = aux)$sample
  }
  sondage::register_method(
    "test_opt_spread",
    "balanced",
    sample_fn = optional_spread_fn,
    supports_spread = TRUE,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_opt_aux",
    "balanced",
    sample_fn = optional_spread_fn,
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "balanced_test_opt_spread", aux = size),
    "`spread` coordinates are required",
    class = "samplyr_error_draw_method_argument"
  )

  s_aux <- sampling_design() |>
    draw(n = 10, method = "balanced_test_opt_aux", aux = size) |>
    execute(custom_frame, seed = 42)
  expect_equal(as.numeric(received$aux), custom_frame$size)
  expect_null(received$spread)

  s_cube <- sampling_design() |>
    draw(n = 10, method = "cube", aux = size) |>
    execute(custom_frame, seed = 42)
  expect_identical(sort(s_aux$id), sort(s_cube$id))
  expect_equal(s_aux$.weight, s_cube$.weight)
})

test_that("a spread-only registration still does not accept aux", {
  on.exit(sondage::unregister_method("test_spread"), add = TRUE)
  sondage::register_method(
    "test_spread",
    "balanced",
    sample_fn = toy_spatial_balanced_fn,
    supports_aux = FALSE,
    supports_spread = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "balanced_test_spread", aux = size, spread = id),
    "are not supported with",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("a registered spatial method keeps the spread error", {
  on.exit(sondage::unregister_method("test_sp"), add = TRUE)
  sondage::register_method(
    "test_sp",
    "balanced",
    sample_fn = toy_spatial_balanced_fn,
    supports_spread = TRUE,
    joint_fn = toy_joint_fn,
    variance_family = "pps_brewer",
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "balanced_test_sp", mos = size, spread = prn_col) |>
    execute(custom_frame, seed = 1)

  expect_error(
    joint_expectation(s, custom_frame),
    "spatial spreading",
    class = "samplyr_error_joint_method_unsupported"
  )
  row <- joint_route_row(s, custom_frame)
  expect_identical(row$status, "unsupported")
  expect_match(row$note, "declared constraints")
})

strata_frame <- data.frame(
  id = seq_len(40),
  region = rep(c("a", "b"), each = 20),
  x = sin(seq_len(40)),
  lon = cos(seq_len(40)),
  u = seq(0.01, 0.8, length.out = 40)
)

# Takes the first `round(sum(pik))` units of each stratum.
toy_strata_fn <- function(pik, aux = NULL, strata = NULL, ...) {
  unlist(
    lapply(split(seq_along(pik), strata), function(i) {
      i[seq_len(round(sum(pik[i])))]
    }),
    use.names = FALSE
  )
}

register_toy_strata <- function(sample_fn = toy_strata_fn, ...) {
  sondage::register_method(
    "test_strata",
    "balanced",
    sample_fn = sample_fn,
    supports_strata = TRUE,
    variance_family = "unsupported",
    probabilities = "exact",
    ...
  )
}

test_that("a method declaring supports_strata draws all strata in one call", {
  on.exit(sondage::unregister_method("test_strata"), add = TRUE)
  calls <- list()
  register_toy_strata(function(pik, aux = NULL, strata = NULL, ...) {
    calls[[length(calls) + 1L]] <<- list(N = length(pik), strata = strata)
    toy_strata_fn(pik, aux, strata)
  })

  result <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 3, method = "balanced_test_strata", aux = x) |>
    execute(strata_frame, seed = 1)

  expect_length(calls, 1L)
  expect_identical(calls[[1]]$N, 40L)
  expect_identical(calls[[1]]$strata, rep(1:2, each = 20))
  expect_identical(sort(result$id), c(1:3, 21:23))
  expect_equal(result$.weight, rep(20 / 3, 6))
})

test_that("a method without supports_strata draws each stratum alone", {
  on.exit(sondage::unregister_method("test_plain"), add = TRUE)
  sizes <- integer(0)
  sondage::register_method(
    "test_plain",
    "balanced",
    sample_fn = function(pik, aux = NULL, ...) {
      sizes <<- c(sizes, length(pik))
      seq_len(round(sum(pik)))
    },
    variance_family = "unsupported",
    probabilities = "exact"
  )

  sampling_design() |>
    stratify_by(region) |>
    draw(n = 3, method = "balanced_test_plain") |>
    execute(strata_frame, seed = 1)

  expect_identical(sizes, c(20L, 20L))
})

test_that("the joint route forwards spread and prn in the executed order", {
  on.exit(sondage::unregister_method("test_strata"), add = TRUE)
  got <- NULL
  register_toy_strata(
    function(pik, aux = NULL, strata = NULL, spread = NULL, prn = NULL, ...) {
      got <<- list(spread = spread, prn = prn)
      toy_strata_fn(pik, aux, strata)
    },
    supports_spread = TRUE,
    supports_prn = TRUE
  )

  sampling_design() |>
    stratify_by(region) |>
    draw(
      n = 3,
      method = "balanced_test_strata",
      spread = lon,
      prn = u,
      control = desc(id)
    ) |>
    execute(strata_frame, seed = 1)

  executed <- c(20:1, 40:21)
  expect_equal(as.numeric(got$spread), strata_frame$lon[executed])
  expect_equal(got$prn, strata_frame$u[executed])
})

test_that("the joint route honors on_empty for a random-size method", {
  on.exit(sondage::unregister_method("test_strata"), add = TRUE)
  register_toy_strata(
    function(pik, aux = NULL, strata = NULL, ...) integer(0),
    fixed_size = FALSE
  )
  design <- function(on_empty) {
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = 0.2, method = "balanced_test_strata", on_empty = on_empty)
  }

  expect_error(
    execute(design("error"), strata_frame, seed = 1),
    class = "samplyr_error_empty_selection"
  )
  expect_identical(
    nrow(execute(design("silent"), strata_frame, seed = 1)),
    0L
  )
})

test_that("the joint route stops with an error on a fixed-size draw off a stratum's sample size", {
  on.exit(sondage::unregister_method("test_strata"), add = TRUE)
  register_toy_strata(function(pik, aux = NULL, strata = NULL, ...) {
    seq_len(round(sum(pik)))
  })

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 3, method = "balanced_test_strata") |>
      execute(strata_frame, seed = 1),
    "wrong number of units",
    class = "samplyr_error_method_failed"
  )
})

test_that("a design file keeps a method on the joint route", {
  on.exit(sondage::unregister_method("test_strata"), add = TRUE)
  n_calls <- 0L
  counted <- function(pik, aux = NULL, strata = NULL, ...) {
    n_calls <<- n_calls + 1L
    toy_strata_fn(pik, aux, strata)
  }
  register_toy_strata(counted)
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 3, method = "balanced_test_strata")

  restored <- read_design(design_json(design))
  expect_true(restored$stages[[1]]$draw_spec$method_supports_strata)
  execute(restored, strata_frame, seed = 1)
  expect_identical(n_calls, 1L)

  sondage::unregister_method("test_strata")
  sondage::register_method(
    "test_strata",
    "balanced",
    sample_fn = counted,
    supports_strata = FALSE,
    variance_family = "unsupported",
    probabilities = "exact"
  )
  expect_error(
    execute(restored, strata_frame, seed = 1),
    class = "samplyr_error_replay_method_mismatch"
  )
})

test_that("custom balanced methods are exported like the built-in cube", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )

  s_custom <- sampling_design() |>
    draw(n = 10, method = "balanced_test_cube", mos = size) |>
    execute(custom_frame, seed = 42)

  # Classified as PPS WOR (Brewer), not equal-probability SRS.
  spec <- get_design(s_custom)$stages[[1]]$draw_spec
  expect_identical(samplyr:::survey_stage_kind(spec), "pps_wor")

  s_builtin <- sampling_design() |>
    draw(n = 10, method = "cube", mos = size) |>
    execute(custom_frame, seed = 42)
  se_custom <- survey::SE(survey::svytotal(~id, as_svydesign(s_custom)))
  se_builtin <- survey::SE(survey::svytotal(~id, as_svydesign(s_builtin)))
  expect_equal(as.numeric(se_custom), as.numeric(se_builtin))
})

test_that("custom balanced methods respect the two-stage limit", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )

  three_stage <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    draw(n = 5, method = "balanced_test_cube", mos = size) |>
    add_stage() |>
    draw(n = 3, method = "balanced_test_cube", mos = size) |>
    add_stage() |>
    draw(n = 2, method = "balanced_test_cube", mos = size)

  expect_error(
    execute(three_stage, custom_frame, seed = 1),
    "At most two stages of a design can use a balanced method",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("custom balanced methods count as WOR for frac validation", {
  on.exit(sondage::unregister_method("test_cube"), add = TRUE)
  sondage::register_method(
    "test_cube",
    "balanced",
    sample_fn = toy_balanced_fn,
    probabilities = "exact"
  )

  # draw-time scalar frac check
  expect_error(
    sampling_design() |>
      draw(frac = 1.5, method = "balanced_test_cube", mos = size),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
  )

  # is_wor_method() classifies method_type "balanced" as WOR
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(
      frac = data.frame(region = c("North", "South"), frac = c(0.2, 0.2)),
      method = "balanced_test_cube",
      mos = size
    )
  expect_true(samplyr:::is_wor_method(design$stages[[1]]$draw_spec))

  # Mutating the draw_spec bypasses draw() and reaches the allocation check
  design$stages[[1]]$draw_spec$frac <- data.frame(
    region = c("North", "South"),
    frac = c(0.2, 1.1)
  )
  expect_error(
    execute(design, custom_frame, seed = 1),
    class = "samplyr_error_alloc_frac_wor_bounds"
  )
})

test_that("frac > 1 follows the declared type, not the method name", {
  on.exit(sondage::unregister_method("test_wr"), add = TRUE)
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wr",
    "wr",
    sample_fn = toy_wr_fn,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  # Custom WR methods allow frac > 1, like the built-in WR methods
  s <- sampling_design() |>
    draw(frac = 1.5, method = "pps_test_wr", mos = size) |>
    execute(custom_frame, seed = 4)
  expect_gt(nrow(s), nrow(custom_frame))
  expect_true(all(s$.fpc_1 == Inf))

  # Custom WOR methods still reject frac > 1
  expect_error(
    sampling_design() |> draw(frac = 1.5, method = "pps_test_wor", mos = size),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
  )

  # Built-in behavior unchanged on both sides
  expect_error(
    sampling_design() |> draw(frac = 1.5, method = "srswor"),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
  )
  s_builtin <- sampling_design() |>
    draw(frac = 1.5, method = "srswr") |>
    execute(custom_frame, seed = 4)
  expect_gt(nrow(s_builtin), nrow(custom_frame))
})

## Declared variance_family (sondage register_method)

test_that("draw() passes a declared variance_family to the draw_spec", {
  on.exit(sondage::unregister_method("test_pois"), add = TRUE)
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_pois",
    "wor",
    sample_fn = toy_prn_fn,
    fixed_size = FALSE,
    supports_prn = TRUE,
    variance_family = "poisson",
    probabilities = "exact"
  )
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )

  design <- sampling_design() |>
    draw(n = 20, method = "pps_test_pois", mos = size, prn = prn_col)
  expect_identical(design$stages[[1]]$draw_spec$method_variance, "poisson")

  # Undeclared methods have NULL: consumers fall back to inference
  design_undeclared <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size)
  expect_null(design_undeclared$stages[[1]]$draw_spec$method_variance)
})

test_that("method_variance round-trips through design serialization", {
  on.exit(sondage::unregister_method("test_pois"), add = TRUE)
  sondage::register_method(
    "test_pois",
    "wor",
    sample_fn = toy_prn_fn,
    fixed_size = FALSE,
    supports_prn = TRUE,
    variance_family = "poisson",
    probabilities = "exact"
  )

  design <- sampling_design() |>
    draw(n = 20, method = "pps_test_pois", mos = size, prn = prn_col)

  restored <- read_design(design_json(design))
  expect_identical(
    restored$stages[[1]]$draw_spec$method_variance,
    "poisson"
  )
})

test_that("a declared variance_family overrides stage-kind inference", {
  kind_for <- function(...) {
    samplyr:::survey_stage_kind(samplyr:::new_draw_spec(...))
  }

  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = TRUE,
      method_variance = "srs"
    ),
    "equal_wor"
  )
  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = TRUE,
      method_variance = "pps_brewer"
    ),
    "pps_wor"
  )
  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = FALSE,
      method_variance = "poisson"
    ),
    "rs_poisson"
  )
  expect_identical(
    kind_for(method = "pps_x", method_type = "wr", method_variance = "wr"),
    "wr"
  )
  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = TRUE,
      method_variance = "unsupported"
    ),
    "unsupported"
  )

  # An undeclared family falls back to type/fixed inference, and an
  # unknown one is an error, since an inference from it could be wrong.
  expect_identical(
    kind_for(method = "pps_x", method_type = "wor", method_fixed = TRUE),
    "pps_wor"
  )
  expect_error(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = TRUE,
      method_variance = "not_a_family"
    ),
    class = "samplyr_error_unknown_variance_family"
  )
})

test_that("declared poisson family exports like the built-in pps_poisson", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_pois"), add = TRUE)
  sondage::register_method(
    "test_pois",
    "wor",
    sample_fn = toy_prn_fn,
    fixed_size = FALSE,
    supports_prn = TRUE,
    variance_family = "poisson",
    probabilities = "exact"
  )

  # Same PRN column -> identical Poisson samples for clone and built-in
  s_custom <- sampling_design() |>
    draw(n = 20, method = "pps_test_pois", mos = size, prn = prn_col) |>
    execute(custom_frame, seed = 7)
  s_builtin <- sampling_design() |>
    draw(n = 20, method = "pps_poisson", mos = size, prn = prn_col) |>
    execute(custom_frame, seed = 7)
  expect_identical(sort(s_custom$id), sort(s_builtin$id))

  # The declaration gives exact Poisson linearization instead of an error
  se_custom <- as.numeric(
    survey::SE(survey::svytotal(~id, as_svydesign(s_custom)))
  )
  se_builtin <- as.numeric(
    survey::SE(survey::svytotal(~id, as_svydesign(s_builtin)))
  )
  expect_gt(se_custom, 0)
  expect_equal(se_custom, se_builtin, tolerance = 1e-10)
})

test_that("a declared unsupported family makes linearization an error and keeps bootstrap", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_unsup"), add = TRUE)
  # The declared family overrides the pps_wor inference for fixed-size WOR
  sondage::register_method(
    "test_unsup",
    "wor",
    sample_fn = toy_wor_fn,
    fixed_size = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )

  result <- sampling_design() |>
    draw(n = 20, method = "pps_test_unsup", mos = size) |>
    execute(custom_frame, seed = 8)

  expect_error(
    as_svydesign(result),
    class = "samplyr_error_variance_method_unsupported"
  )

  # Replicate escape hatch stays open
  rep_design <- as_svrepdesign(result, type = "subbootstrap", replicates = 20)
  expect_s3_class(rep_design, "svyrep.design")
})

test_that("declared srs family gets the equal-probability treatment", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_srs"), add = TRUE)
  # A constant mos gives equal pik, and the family declares SRS treatment
  toy_srs_fn <- function(pik, n = NULL, prn = NULL, ...) {
    sample.int(length(pik), size = n)
  }
  sondage::register_method(
    "test_srs",
    "wor",
    sample_fn = toy_srs_fn,
    fixed_size = TRUE,
    variance_family = "srs",
    probabilities = "exact"
  )

  frame_const <- transform(custom_frame, one = 1)
  result <- sampling_design() |>
    draw(n = 20, method = "pps_test_srs", mos = one) |>
    execute(frame_const, seed = 9)

  spec <- get_design(result)$stages[[1]]$draw_spec
  expect_identical(samplyr:::survey_stage_kind(spec), "equal_wor")

  # Count-scale FPC and no pps argument, like the built-in srswor
  svyd <- as_svydesign(result)
  expect_s3_class(svyd, "survey.design2")
  df <- as.data.frame(result)
  ref <- survey::svydesign(
    ids = ~1,
    weights = ~.weight_1,
    fpc = ~.fpc_1,
    data = df
  )
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~id, svyd))),
    as.numeric(survey::SE(survey::svytotal(~id, ref)))
  )
})

## The registration a restored design names

# `read_design()` does not re-run the `draw()` validators, so the design's
# recorded method metadata is a claim about a registry that may since have
# moved. Both paths that turn a design into a sample have to check it.

register_drift_method <- function(
  fn = toy_wor_fn,
  variance_family = "pps_brewer",
  probabilities = "exact",
  fixed_size = TRUE,
  type = "wor"
) {
  try(sondage::unregister_method("drift"), silent = TRUE)
  sondage::register_method(
    "drift",
    type,
    sample_fn = fn,
    fixed_size = fixed_size,
    variance_family = variance_family,
    probabilities = probabilities
  )
}

drift_design_file <- function() {
  path <- withr::local_tempfile(
    fileext = ".json",
    .local_envir = parent.frame()
  )
  design <- sampling_design() |>
    draw(n = 20, method = "pps_drift", mos = size)
  write_design(
    execute(design, custom_frame, seed = 4),
    path,
    frame = custom_frame
  )
  path
}

test_that("execute() stops with an error on a restored design whose method contract changed", {
  # The sample has the recorded variance_family, so a new one is an error.
  on.exit(try(sondage::unregister_method("drift"), silent = TRUE), add = TRUE)
  register_drift_method()
  path <- drift_design_file()

  register_drift_method(variance_family = "srs")
  expect_error(
    execute(read_design(path), custom_frame, seed = 4),
    class = "samplyr_error_replay_method_mismatch"
  )

  register_drift_method(fixed_size = FALSE, variance_family = "poisson")
  expect_error(
    execute(read_design(path), custom_frame, seed = 4),
    class = "samplyr_error_replay_method_mismatch"
  )
})

test_that("execute() warns, without an error, on implementation drift alone", {
  # The declared contract is still met, so the sample is valid.
  on.exit(try(sondage::unregister_method("drift"), silent = TRUE), add = TRUE)
  register_drift_method()
  path <- drift_design_file()

  # Same selection, different body, so only the implementation hash moves.
  register_drift_method(fn = function(pik, n = NULL, prn = NULL, ...) {
    utils::head(order(pik, decreasing = TRUE), n)
  })

  expect_warning(
    result <- execute(read_design(path), custom_frame, seed = 4),
    class = "samplyr_warning_method_implementation_drift"
  )
  expect_s3_class(result, "tbl_sample")
  expect_identical(nrow(result), 20L)
})

test_that("replay_design() still stops with an error on implementation drift", {
  # A replay reproduces one specific sample, so this drift is fatal.
  on.exit(try(sondage::unregister_method("drift"), silent = TRUE), add = TRUE)
  register_drift_method()
  path <- drift_design_file()

  # Same selection, different body, so only the implementation hash moves.
  register_drift_method(fn = function(pik, n = NULL, prn = NULL, ...) {
    utils::head(order(pik, decreasing = TRUE), n)
  })

  expect_error(
    replay_design(read_design(path), custom_frame),
    class = "samplyr_error_replay_method_mismatch"
  )
})

test_that("an unchanged registration passes both paths silently", {
  on.exit(try(sondage::unregister_method("drift"), silent = TRUE), add = TRUE)
  register_drift_method()
  path <- drift_design_file()

  expect_no_warning(
    expect_no_error(execute(read_design(path), custom_frame, seed = 4))
  )
  expect_no_warning(
    expect_no_error(replay_design(read_design(path), custom_frame))
  )
})

test_that("replay_design() stops with an error on a method that is no longer registered", {
  on.exit(try(sondage::unregister_method("drift"), silent = TRUE), add = TRUE)
  register_drift_method()
  path <- drift_design_file()

  sondage::unregister_method("drift")
  expect_error(
    replay_design(read_design(path), custom_frame),
    class = "samplyr_error_replay_method_unregistered"
  )
})

test_that("a plain error inside a stratum is reported verbatim", {
  on.exit(sondage::unregister_method("test_fail"), add = TRUE)
  sondage::register_method(
    "test_fail",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      stop("no {unit} to draw")
    },
    probabilities = "exact"
  )
  frame <- data.frame(s = rep(c("a", "b"), each = 5), size = 1:10)
  design <- sampling_design() |>
    stratify_by(s) |>
    draw(n = 2, method = "pps_test_fail", mos = size)
  err <- tryCatch(execute(design, frame, seed = 1), error = identity)
  expect_s3_class(err, "samplyr_error_method_failed")
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "no {unit} to draw", fixed = TRUE)
  expect_match(msg, "In stratum \"a\"", fixed = TRUE)
})

## Expected size of a custom random-size method

register_frac_rs <- function(env = parent.frame()) {
  sondage::register_method(
    "frac_rs",
    "wor",
    sample_fn = toy_random_wor_fn,
    joint_fn = toy_joint_fn,
    fixed_size = FALSE,
    probabilities = "exact",
    variance_family = "poisson"
  )
  withr::defer(sondage::unregister_method("frac_rs"), envir = env)
}

frac_rs_chances <- function(design, frame) {
  pools <- frame_summary(design, frame, detail = "pool")
  s <- execute(design, frame, seed = 1)
  list(
    n_target = pools$n_target,
    n_expected = pools$n_expected,
    chance = unique(pools$chance),
    drawn = unique(1 / s$.weight)
  )
}

test_that("a custom random-size frac keeps its expected size unrounded", {
  register_frac_rs()
  frame <- data.frame(id = 1:10, size = 1)
  take <- function(...) {
    frac_rs_chances(
      sampling_design() |> draw(..., method = "pps_frac_rs", mos = size),
      frame
    )
  }

  # Rounding gave 3 units and probability 0.3 while the target was 2.6.
  expect_equal(
    take(frac = 0.26),
    list(n_target = 2.6, n_expected = 2.6, chance = 0.26, drawn = 0.26)
  )
  # round governs fixed-size methods only.
  expect_equal(take(frac = 0.26, round = "down")$chance, 0.26)
  # Bounds act on the expectation.
  expect_equal(take(frac = 0.26, min_n = 1, max_n = 9)$chance, 0.26)
  expect_equal(take(frac = 0.26, min_n = 3)$chance, 0.3)
  expect_equal(take(frac = 0.26, max_n = 2)$chance, 0.2)
  # An expectation below one is not raised to one.
  pools <- frame_summary(
    sampling_design() |>
      draw(
        frac = 0.05,
        method = "pps_frac_rs",
        mos = size,
        on_empty = "silent"
      ),
    frame,
    detail = "pool"
  )
  expect_equal(c(pools$n_target, pools$n_expected), c(0.5, 0.5))

  strata <- frac_rs_chances(
    sampling_design() |>
      stratify_by(st) |>
      draw(frac = 0.26, method = "pps_frac_rs", mos = size),
    transform(frame, st = rep(c("a", "b"), each = 5))
  )
  expect_equal(strata$n_target, c(1.3, 1.3))
  expect_equal(strata$drawn, 0.26)
})

test_that("a custom random-size expectation survives capping and certainty", {
  register_frac_rs()
  frame <- data.frame(id = 1:10, size = c(rep(1, 9), 200))
  rest <- 1.6 / 9

  for (cert in list(NULL, 100)) {
    design <- sampling_design() |>
      draw(
        frac = 0.26,
        method = "pps_frac_rs",
        mos = size,
        certainty_size = cert
      )
    pools <- frame_summary(design, frame, detail = "pool")
    expect_equal(c(pools$n_target, pools$n_expected), c(2.6, 2.6))
    s <- execute(design, frame, seed = 3)
    expect_equal(1 / s$.weight[s$id == 10], 1)
    expect_equal(unique(1 / s$.weight[s$id != 10]), rest)
    expect_equal(diag(joint_expectation(s, frame)$stage_1), 1 / s$.weight)
  }
})

test_that("built-in methods keep their frac behavior", {
  frame <- data.frame(id = 1:10, size = 1)
  chances <- function(design) {
    unlist(frame_summary(design, frame, detail = "pool")[c(
      "n_target",
      "chance"
    )])
  }
  expect_equal(
    chances(sampling_design() |> draw(frac = 0.26, method = "bernoulli")),
    c(n_target = 2.6, chance = 0.26)
  )
  expect_equal(
    chances(
      sampling_design() |>
        draw(frac = 0.26, method = "pps_poisson", mos = size)
    ),
    c(n_target = 2.6, chance = 0.26)
  )
  expect_equal(
    chances(sampling_design() |> draw(frac = 0.26)),
    c(n_target = 3, chance = 0.3)
  )
})

## A fractional n is an expected size for random-size methods

test_that("random-size methods accept a fractional n as their expected size", {
  register_frac_rs()
  frame <- data.frame(id = 1:10, size = 1)
  designs <- list(
    sampling_design() |> draw(n = 2.6, method = "bernoulli"),
    sampling_design() |> draw(n = 2.6, method = "pps_poisson", mos = size),
    sampling_design() |> draw(n = 2.6, method = "pps_frac_rs", mos = size)
  )
  for (design in designs) {
    expect_equal(
      frac_rs_chances(design, frame),
      list(n_target = 2.6, n_expected = 2.6, chance = 0.26, drawn = 0.26)
    )
  }
  pools <- frame_summary(
    sampling_design() |>
      draw(n = 0.4, method = "bernoulli", on_empty = "silent"),
    frame,
    detail = "pool"
  )
  expect_equal(c(pools$n_target, pools$chance), c(0.4, 0.04))
})

test_that("a fractional n per parent expects the same size in every PSU", {
  # No single frac gives 2.6 in PSUs of 5, 10 and 20 units.
  frame <- data.frame(psu = rep(1:3, c(5, 10, 20)), id = 1:35)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2.6, method = "bernoulli")
  s <- execute(design, frame, seed = 1)
  expect_equal(
    c(tapply(s$.weight_1 / s$.weight, s$psu, unique)),
    c(`1` = 0.52, `2` = 0.26, `3` = 0.13)
  )
  pools <- frame_summary(design, frame, detail = "pool")
  expect_equal(pools$n_target[pools$stage == 2], rep(2.6, 3))
})

test_that("named and table n give fractional expected sizes per stratum", {
  register_frac_rs()
  frame <- data.frame(id = 1:30, st = rep(c("a", "b"), c(10, 20)), size = 1)
  for (n in list(
    c(a = 1.3, b = 2.6),
    data.frame(st = c("a", "b"), n = c(1.3, 2.6))
  )) {
    design <- sampling_design() |>
      stratify_by(st) |>
      draw(n = n, method = "pps_frac_rs", mos = size)
    pools <- frame_summary(design, frame, detail = "pool")
    expect_equal(pools$n_target, c(1.3, 2.6))
    s <- execute(design, frame, seed = 1)
    expect_equal(unname(c(tapply(1 / s$.weight, s$st, unique))), c(0.13, 0.13))
  }
})

test_that("a fractional n keeps certainty, joint probabilities and replay", {
  register_frac_rs()
  frame <- data.frame(id = 1:10, size = c(rep(1, 9), 200))
  design <- sampling_design() |>
    draw(n = 2.6, method = "pps_frac_rs", mos = size, certainty_size = 100)
  s <- execute(design, frame, seed = 3)
  expect_equal(1 / s$.weight[s$id == 10], 1)
  expect_equal(unique(1 / s$.weight[s$id != 10]), 1.6 / 9)
  expect_equal(diag(joint_expectation(s, frame)$stage_1), 1 / s$.weight)

  path <- tempfile(fileext = ".json")
  write_design(s, path, frame = frame)
  restored <- read_design(path)
  expect_identical(restored$stages[[1]]$draw_spec$n, 2.6)
  replayed <- expect_no_warning(replay_design(restored, frame))
  expect_identical(replayed$id, s$id)
  expect_equal(replayed$.weight, s$.weight)
})

test_that("fixed-size methods and allocation still require a whole number n", {
  frame <- data.frame(id = 1:30, st = rep(c("a", "b"), c(10, 20)))
  refused <- list(
    function() sampling_design() |> draw(n = 2.6),
    function() {
      sampling_design() |> stratify_by(st) |> draw(n = c(a = 1.3, b = 2))
    },
    function() {
      sampling_design() |>
        stratify_by(st) |>
        draw(n = data.frame(st = c("a", "b"), n = c(1.3, 2)))
    },
    function() {
      sampling_design() |>
        stratify_by(st, alloc = "proportional") |>
        draw(n = 2.6, method = "bernoulli")
    },
    function() {
      sampling_design() |>
        stratify_by(st, alloc = "proportional") |>
        draw(
          n = data.frame(st = c("a", "b"), n = c(1.3, 2)),
          method = "bernoulli"
        )
    }
  )
  for (f in refused) {
    cnd <- expect_error(f(), class = "samplyr_error_alloc_n_integer")
    expect_match(
      cli::ansi_strip(conditionMessage(cnd)),
      "can be fractional only for a random-size method without `alloc`",
      fixed = TRUE
    )
  }
})

## A variance family this version does not read

# sondage may add families before samplyr reads them. Every entry point
# must stop with an error rather than infer a variance from the method's
# type.

test_that("draw() stops with an error on a declared variance family it does not use", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    variance_family = "pps_brewer",
    probabilities = "exact"
  )
  real <- sondage::method_spec
  local_mocked_bindings(
    method_spec = function(name, dispatcher = NULL) {
      spec <- real(name, dispatcher)
      spec$variance_family <- "future_family"
      spec
    },
    .package = "sondage"
  )
  cnd <- expect_error(
    sampling_design() |> draw(n = 10, method = "pps_test_wor", mos = size),
    class = "samplyr_error_unknown_variance_family"
  )
  expect_match(
    conditionMessage(cnd),
    "sondage::unregister_method(\"test_wor\")",
    fixed = TRUE
  )
})

test_that("a design file with an unknown variance family is refused", {
  on.exit(sondage::unregister_method("test_wor"), add = TRUE)
  sondage::register_method(
    "test_wor",
    "wor",
    sample_fn = toy_wor_fn,
    variance_family = "pps_brewer",
    probabilities = "exact"
  )
  design <- sampling_design() |>
    draw(n = 10, method = "pps_test_wor", mos = size)
  path <- tempfile(fileext = ".json")
  write_design(design, path)
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  edited <- sub(
    '"variance_family": "pps_brewer"',
    '"variance_family": "future_family"',
    text,
    fixed = TRUE
  )
  expect_false(identical(edited, text))
  writeLines(edited, path)
  expect_error(
    read_design(path),
    class = "samplyr_error_design_file_unsupported"
  )
})

test_that("stage-kind inference stops with an error on an unknown family", {
  spec <- samplyr:::new_draw_spec(
    method = "pps_x",
    method_type = "wor",
    method_fixed = TRUE,
    method_variance = "future_family"
  )
  expect_error(
    samplyr:::survey_stage_kind(spec),
    class = "samplyr_error_unknown_variance_family"
  )
})

## The design classes sondage 0.15.0.9001 added

# A registered method of each new class gets the treatment of the built-ins
# of that class: systematic ones the systematic policy, balanced ones
# Brewer's approximation as the cube, and spatial and minimum-replacement
# ones the errors of lpm2 and pps_chromy.

toy_systematic_fn <- function(pik, n = NULL, prn = NULL, ...) {
  sondage::unequal_prob_wor(pik, method = "systematic")$sample
}

toy_pmr_fn <- function(hits, n = NULL, prn = NULL, ...) {
  sondage::unequal_prob_wr(hits, method = "systematic_mr")$sample
}

register_new_families <- function(env = parent.frame()) {
  sondage::register_method(
    "test_sys",
    "wor",
    sample_fn = toy_systematic_fn,
    variance_family = "systematic",
    probabilities = "exact"
  )
  sondage::register_method(
    "test_bal",
    "balanced",
    sample_fn = toy_balanced_fn,
    variance_family = "balanced",
    probabilities = "exact"
  )
  sondage::register_method(
    "test_spat",
    "balanced",
    sample_fn = toy_spatial_balanced_fn,
    supports_aux = FALSE,
    supports_spread = TRUE,
    variance_family = "spatial",
    probabilities = "exact"
  )
  sondage::register_method(
    "test_pmr",
    "wr",
    sample_fn = toy_pmr_fn,
    variance_family = "pmr",
    probabilities = "exact"
  )
  withr::defer(
    {
      for (m in c("test_sys", "test_bal", "test_spat", "test_pmr")) {
        sondage::unregister_method(m)
      }
    },
    envir = env
  )
}

new_family_samples <- function() {
  list(
    # Equal probabilities, through a constant measure of size.
    systematic_equal = sampling_design() |>
      draw(n = 10, method = "pps_test_sys", mos = one) |>
      execute(transform(custom_frame, one = 1), seed = 1),
    systematic_pps = sampling_design() |>
      draw(n = 10, method = "pps_test_sys", mos = size) |>
      execute(custom_frame, seed = 1),
    balanced = sampling_design() |>
      draw(n = 10, method = "balanced_test_bal", mos = size) |>
      execute(custom_frame, seed = 1),
    spatial = sampling_design() |>
      draw(
        n = 10,
        method = "balanced_test_spat",
        mos = size,
        spread = c(size, prn_col)
      ) |>
      execute(custom_frame, seed = 1),
    pmr = sampling_design() |>
      draw(n = 10, method = "pps_test_pmr", mos = size) |>
      execute(custom_frame, seed = 1)
  )
}

test_that("each new class maps to the stage kind of its built-ins", {
  kind_for <- function(...) {
    samplyr:::survey_stage_kind(samplyr:::new_draw_spec(...))
  }
  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wor",
      method_fixed = TRUE,
      method_variance = "systematic"
    ),
    "pps_wor"
  )
  expect_identical(
    kind_for(
      method = "balanced_x",
      method_type = "balanced",
      method_fixed = TRUE,
      method_variance = "balanced"
    ),
    "pps_wor"
  )
  expect_identical(
    kind_for(
      method = "balanced_x",
      method_type = "balanced",
      method_fixed = TRUE,
      method_variance = "spatial"
    ),
    "unsupported"
  )
  expect_identical(
    kind_for(
      method = "pps_x",
      method_type = "wr",
      method_fixed = TRUE,
      method_variance = "pmr"
    ),
    "wr"
  )
})

test_that("a registered systematic method has the systematic policy", {
  skip_if_not_installed("survey")
  register_new_families()
  samples <- new_family_samples()
  for (name in c("systematic_equal", "systematic_pps")) {
    expect_warning(
      d <- as_svydesign(samples[[name]]),
      class = "samplyr_warning_systematic_variance"
    )
    expect_identical(
      attr(d, "samplyr_systematic_variance")$approximation,
      "brewer",
      info = name
    )
    expect_warning(
      as_svrepdesign(samples[[name]], type = "fay_gen_rep"),
      class = "samplyr_warning_systematic_variance"
    )
  }
  # At equal probabilities Brewer's approximation is the SRSWOR form, as
  # `systematic` gets.
  s <- samples$systematic_equal
  fay <- suppressWarnings(
    as_svrepdesign(s, type = "fay_gen_rep"),
    classes = "samplyr_warning_systematic_variance"
  )
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~size, fay))),
    100^2 * (1 - 10 / 100) * stats::var(s$size) / 10
  )
})

test_that("a registered balanced method gets the cube's treatment", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  register_new_families()
  s <- new_family_samples()$balanced
  fay <- as_svrepdesign(s, type = "fay_gen_rep")
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~size, fay))),
    as.numeric(stats::vcov(survey::svytotal(
      ~size,
      as_svydesign(s)
    )))
  )
  expect_error(
    as_svrepdesign(s, type = "rwyb"),
    class = "samplyr_error_rwyb_method"
  )
})

test_that("registered spatial and minimum-replacement methods are treated as their built-ins are", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  register_new_families()
  samples <- new_family_samples()
  # A registered minimum-replacement method is read with replacement on
  # its extra hits, every hit here, since every expected hit count is below one.
  s <- samples$pmr
  expect_lt(max(1 / s$.weight), 1)
  boot <- as_svrepdesign(
    s,
    type = "gen_boot",
    variance_options = list(exact_vcov = TRUE)
  )
  z <- s$size * s$.weight
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~size, boot))),
    10 / 9 * sum((z - mean(z))^2)
  )
  for (name in c("spatial", "pmr")) {
    expect_error(
      as_svrepdesign(samples[[name]], type = "rwyb"),
      class = "samplyr_error_rwyb_method",
      info = name
    )
  }
  # A registered spatial method has the local mean form on its `spread`.
  s <- samples$spatial
  fay <- as_svrepdesign(s, type = "fay_gen_rep")
  z <- s$size * s$.weight
  d <- as.matrix(stats::dist(cbind(s$size, s$prn_col)))
  expected <- sum(vapply(
    seq_along(z),
    function(i) {
      others <- d[i, -i]
      group <- c(i, seq_along(z)[-i][others <= sort(others)[3]])
      m <- length(group)
      m / (m - 1) * (z[i] - mean(z[group]))^2
    },
    0
  ))
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~size, fay))), expected)
})

test_that("the report agrees with the exports for the new classes", {
  register_new_families()
  samples <- new_family_samples()
  status <- function(name, key) {
    report <- variance_estimators(get_design(samples[[name]]), custom_frame)
    report[report$call == sprintf("as_svrepdesign(x, type = \"%s\")", key), ]
  }
  row <- status("pmr", "gen_boot")
  expect_identical(row$status, "approximate")
  expect_match(row$note, "beyond the integer part", fixed = TRUE)
  row <- status("spatial", "gen_boot")
  expect_identical(row$status, "approximate")
  expect_match(row$note, "local mean", fixed = TRUE)
  row <- status("balanced", "fay_gen_rep")
  expect_identical(row$status, "approximate")
  row <- status("systematic_pps", "fay_gen_rep")
  expect_identical(row$status, "approximate")
  expect_match(row$class, "samplyr_warning_systematic_variance", fixed = TRUE)
})

## A registered method that selects a unit of inclusion probability zero

# sondage does not check the probabilities of the units a registered sample_fn
# returns, so a selected unit of probability zero would reach samplyr's weights
# as 1 / 0. Every entry point stops with an error before the weights are stored.

zero_chance_wor <- function(pik, n = NULL, prn = NULL, ...) {
  zero <- which(pik == 0)[1]
  others <- order(pik)
  others <- others[pik[others] > 0]
  c(zero, utils::head(others, round(sum(pik)) - 1L))
}

zero_chance_wr <- function(hits, n = NULL, prn = NULL, ...) {
  c(which(hits == 0)[1], rep(which(hits > 0)[1], n - 1L))
}

zero_chance_frame <- function() {
  data.frame(id = 1:8, size = c(0, 5, 3, 4, 6, 2, 5, 3), y = 1:8)
}

test_that("a selected unit of probability zero is an error, without replacement or with", {
  # sondage stops with an error first, and samplyr reports it as its own
  # error.
  on.exit(sondage::unregister_method("test_zero"), add = TRUE)
  on.exit(sondage::unregister_method("test_zero_wr"), add = TRUE)
  sondage::register_method(
    "test_zero",
    "wor",
    sample_fn = zero_chance_wor,
    probabilities = "exact"
  )
  sondage::register_method(
    "test_zero_wr",
    "wr",
    sample_fn = zero_chance_wr,
    probabilities = "exact"
  )
  for (method in c("pps_test_zero", "pps_test_zero_wr")) {
    err <- tryCatch(
      suppressWarnings(
        sampling_design() |>
          draw(n = 3, method = method, mos = size) |>
          execute(zero_chance_frame(), seed = 1),
        classes = "samplyr_warning_mos_zero"
      ),
      error = function(e) e
    )
    expect_s3_class(err, "samplyr_error_method_failed")
    expect_s3_class(err$parent, "sondage_error_invalid_sample")
  }
})

test_that("samplyr's own guard stops with an error on an infinite or missing weight", {
  # The second line of defense, for a selection that reached the weights
  # without sondage's check.
  expect_error(
    check_selected_chances(c(2, Inf), 1, "pps_x"),
    class = "samplyr_error_selected_weight_invalid"
  )
  expect_error(
    check_selected_chances(c(2, NA), 1, "srswor"),
    class = "samplyr_error_selected_weight_invalid"
  )
  expect_no_error(check_selected_chances(c(2, 1.5), 1, "srswor"))
})

test_that("a design file executed with a re-registered method is an error too", {
  on.exit(sondage::unregister_method("test_zero"), add = TRUE)
  sondage::register_method(
    "test_zero",
    "wor",
    sample_fn = toy_wor_fn,
    probabilities = "exact"
  )
  design <- sampling_design() |>
    draw(n = 3, method = "pps_test_zero", mos = size)
  s <- suppressWarnings(
    execute(design, zero_chance_frame(), seed = 1),
    classes = "samplyr_warning_mos_zero"
  )
  expect_true(all(is.finite(s$.weight)))
  path <- tempfile(fileext = ".json")
  write_design(design, path)
  sondage::unregister_method("test_zero")
  sondage::register_method(
    "test_zero",
    "wor",
    sample_fn = zero_chance_wor,
    probabilities = "exact"
  )
  expect_error(
    suppressWarnings(
      execute(read_design(path), zero_chance_frame(), seed = 1),
      classes = c(
        "samplyr_warning_method_implementation_drift",
        "samplyr_warning_mos_zero"
      )
    ),
    class = "samplyr_error_method_failed"
  )
  expect_error(
    replay_design(s, zero_chance_frame()),
    class = "samplyr_error_replay_method_mismatch"
  )
})

## A registered balanced method that also takes coordinates got the form of its
## family with the spread ignored. No variance of a sample both balanced and
## spread is derived, so every export with a form stops with an error.
test_that("a draw both balanced and spread is an error for every family", {
  skip_if_slow()
  skip_if_not_installed("survey")
  sondage::register_method(
    "test_balspread",
    "balanced",
    sample_fn = function(pik, aux = NULL, spread = NULL, ...) {
      sondage::balanced_wor(pik, aux = aux)$sample
    },
    supports_spread = TRUE,
    variance_family = "balanced",
    probabilities = "exact"
  )
  on.exit(sondage::unregister_method("test_balspread"), add = TRUE)
  design <- sampling_design() |>
    draw(
      n = 10,
      method = "balanced_test_balspread",
      aux = c(size),
      spread = c(size, prn_col)
    )
  s <- execute(design, custom_frame, seed = 1)
  class <- "samplyr_error_variance_method_unsupported"
  expect_error(as_svydesign(s), class = class)
  for (type in c("gen_boot", "fay_gen_rep")) {
    expect_error(as_svrepdesign(s, type = type), class = class)
  }
  calls <- c(
    "as_svydesign(x)",
    'as_svrepdesign(x, type = "gen_boot")',
    'as_svrepdesign(x, type = "fay_gen_rep")'
  )
  for (report in list(
    variance_estimators(s),
    variance_estimators(design, custom_frame)
  )) {
    rows <- match(calls, report$call)
    expect_identical(report$status[rows], rep("unsupported", 3L))
    expect_identical(report$class[rows], rep(class, 3L))
  }
  # The generic bootstrap does not read the design's constraints.
  expect_s3_class(
    as_svrepdesign(s, type = "subbootstrap"),
    "svyrep.design"
  )
})

test_that("an unsupported family is reported before hits are checked", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_multi"), add = TRUE)
  sondage::register_method(
    "test_multi",
    "wr",
    sample_fn = function(hits, n = NULL, prn = NULL, ...) {
      sample.int(length(hits), n, replace = TRUE, prob = hits)
    },
    variance_family = "unsupported",
    probabilities = "exact"
  )
  frame <- data.frame(
    id = 1:10,
    size = c(40, 3, 5, 2, 6, 4, 30, 10, 12, 8),
    y = (1:10)^2
  )
  design <- sampling_design() |>
    draw(n = 6, method = "pps_test_multi", mos = size)
  # Expected hits above 1 with the sizes of the frame, and 0.6 with equal
  # sizes.
  expected <- list(max = 6 * 40 / 120, equal = 0.6)
  for (case in names(expected)) {
    units <- frame
    if (case == "equal") {
      units$size <- rep(1, 10)
    }
    one <- execute(design, units, seed = 1)
    expect_equal(max(1 / one$.weight), expected[[case]], info = case)
    err <- expect_error(
      as_svrepdesign(one, type = "gen_boot"),
      class = "samplyr_error_variance_method_unsupported"
    )
    expect_match(conditionMessage(err), "subbootstrap", fixed = TRUE)
    expect_s3_class(
      as_svrepdesign(one, type = "subbootstrap"),
      "svyrep.design"
    )
    two <- sampling_design() |> draw(n = 4) |> execute(one, seed = 2)
    err <- expect_error(
      as_svrepdesign(two, type = "gen_boot"),
      class = "samplyr_error_variance_method_unsupported"
    )
    expect_no_match(conditionMessage(err), "subbootstrap", fixed = TRUE)
    expect_match(conditionMessage(err), "ultimate-cluster", fixed = TRUE)
  }
})

test_that("the subbootstrap is not advised for a two-phase sample", {
  skip_if_not_installed("survey")
  on.exit(sondage::unregister_method("test_both_spread"), add = TRUE)
  sondage::register_method(
    "test_both_spread",
    "balanced",
    sample_fn = function(pik, aux = NULL, spread = NULL, ...) {
      sample.int(length(pik), round(sum(pik)))
    },
    supports_aux = TRUE,
    supports_spread = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )
  frame <- data.frame(
    psu = rep(1:40, each = 2),
    size = rep(11:50, each = 2),
    y = 1:80
  )
  first <- sampling_design() |>
    draw(
      n = 30,
      method = "balanced_test_both_spread",
      aux = size,
      spread = c(psu, y)
    ) |>
    execute(frame, seed = 5)
  err <- expect_error(
    as_svrepdesign(first, type = "fay_gen_rep"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_match(conditionMessage(err), "subbootstrap", fixed = TRUE)
  second <- sampling_design() |> draw(n = 10) |> execute(first, seed = 8)
  err <- expect_error(
    as_svrepdesign(second, type = "fay_gen_rep"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_no_match(conditionMessage(err), "subbootstrap", fixed = TRUE)
  expect_error(
    as_svrepdesign(second, type = "subbootstrap"),
    class = "samplyr_error_svrep_twophase_unsupported"
  )
})
