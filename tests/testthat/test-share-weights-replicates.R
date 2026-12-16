## Replicate weights for a shared-weight sample

# Weight sharing is linear, so the recorded operator applies to replicate
# weights as to the base weights. It cannot act on replicates built from the
# target rows, because those rows were never sampled.

gwsm_rep_source <- function(seed = 1) {
  frame <- data.frame(unit = 1:40, st = rep(1:2, each = 20))
  sampling_design() |>
    stratify_by(st) |>
    # Unequal stratum fractions, so a row paired with a wrong weight shows.
    draw(n = c("1" = 8, "2" = 4)) |>
    execute(frame, seed = seed)
}

gwsm_rep_targets <- function() {
  set.seed(9)
  data.frame(pid = 1:80, hh = rep(1:40, each = 2), y = stats::rnorm(80, 5))
}

gwsm_rep_links <- function() {
  data.frame(unit = rep(1:40, each = 2), pid = 1:80)
}

gwsm_rep_shared <- function(source = gwsm_rep_source()) {
  share_weights(
    source,
    targets = gwsm_rep_targets(),
    links = gwsm_rep_links(),
    by = c(unit = "unit"),
    to = c(pid = "pid"),
    within = hh,
    multiplicity = complete_links()
  )
}

## The operator inside the replication

test_that("the operator applied to a replicate matrix equals a hand-coded loop", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  record <- attr(shared, "metadata")$weight_share
  source_rep <- as_svrepdesign(record$source_sample, type = "JKn")
  analysis <- stats::weights(source_rep, type = "analysis")

  loop <- vapply(
    seq_len(ncol(analysis)),
    function(i) apply_share_operator(record$operator, analysis[, i]),
    numeric(record$operator$n_target)
  )

  expect_equal(
    unname(apply_share_operator(record$operator, analysis)),
    loop
  )
})

test_that("the shared total is the Horvitz-Thompson total of a derived variable", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  record <- attr(shared, "metadata")$weight_share
  op <- record$operator

  dense <- matrix(0, nrow = op$n_target, ncol = op$n_source)
  for (k in seq_along(op$share)) {
    dense[op$target_row[k], op$source_row[k]] <- op$share[k]
  }
  source_weights <- record$source_sample$.weight
  derived <- as.vector(t(dense) %*% shared$y)

  expect_equal(
    sum(apply_share_operator(op, source_weights) * shared$y),
    sum(source_weights * derived)
  )
})

test_that("sharing inside the replication differs from sharing after it", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  rep_design <- as_svrepdesign(shared, type = "JKn")
  inside <- survey::SE(survey::svytotal(~y, rep_design))

  # Replicating target rows ignores that household members share one weight.
  d <- as.data.frame(rep_design$variables)
  d$w <- stats::weights(rep_design, type = "sampling")
  after_design <- survey::as.svrepdesign(
    survey::svydesign(ids = ~1, weights = ~w, data = d),
    type = "JK1"
  )
  after <- survey::SE(survey::svytotal(~y, after_design))

  expect_false(isTRUE(all.equal(inside, after)))
  # Pins the correct value, not only a difference.
  expect_equal(inside, 25.45372, tolerance = 1e-5)
})

## Contents of the exported object

test_that("as_svrepdesign() returns a replicate design over the target rows with the structure of the source design", {
  skip_if_not_installed("survey")
  source <- gwsm_rep_source()
  shared <- gwsm_rep_shared(source)
  source_rep <- as_svrepdesign(source, type = "JKn")
  rep_design <- as_svrepdesign(shared, type = "JKn")

  expect_s3_class(rep_design, "svyrep.design")
  expect_identical(nrow(rep_design$variables), nrow(shared))
  expect_identical(
    ncol(stats::weights(rep_design, type = "analysis")),
    ncol(stats::weights(source_rep, type = "analysis"))
  )
  # The replicate structure is the source design's.
  expect_identical(rep_design$scale, source_rep$scale)
  expect_equal(rep_design$rscales, source_rep$rscales)
  expect_identical(rep_design$mse, source_rep$mse)
})

test_that("the base weights of the export are the shared weights", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  rep_design <- as_svrepdesign(shared, type = "JKn")

  expect_equal(
    unname(stats::weights(rep_design, type = "sampling")),
    shared$.weight
  )
  # 40 households of two people, estimated exactly under this design.
  expect_equal(sum(stats::weights(rep_design, type = "sampling")), 80)
})

test_that("as_svrepdesign() records the weight sharing in the design", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  rep_design <- as_svrepdesign(shared, type = "JKn")
  note <- attr(rep_design, "samplyr_weight_share")

  expect_identical(note$algorithm, "generalized_weight_share")
  expect_identical(note$within_mode, "cluster")
  expect_identical(note$n_source_rows, 12L)
})

test_that("the srvyr replicate conversion returns the same design", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  shared <- gwsm_rep_shared()

  tbl <- srvyr::as_survey_rep(shared, type = "JKn")
  expect_s3_class(tbl, "tbl_svy")
  expect_equal(
    survey::SE(survey::svytotal(~y, as_svrepdesign(shared, type = "JKn"))),
    survey::SE(survey::svytotal(~y, tbl))
  )
})

## Alignment

test_that("a reordered target sample is exported after realignment on the keys", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  reordered <- shared[rev(seq_len(nrow(shared))), ]

  straight <- as_svrepdesign(shared, type = "JKn")
  shuffled <- as_svrepdesign(reordered, type = "JKn")

  # The operator is positional, so the export realigns rows by key.
  expect_equal(
    survey::SE(survey::svytotal(~y, straight)),
    survey::SE(survey::svytotal(~y, shuffled))
  )
  # Compared per unit, since a sorted comparison misses misattached weights.
  by_pid <- function(d) {
    stats::setNames(
      stats::weights(d, type = "sampling"),
      as.character(d$variables$pid)
    )
  }
  straight_w <- by_pid(straight)
  expect_equal(by_pid(shuffled)[names(straight_w)], straight_w)
  expect_gt(length(unique(straight_w)), 1L)
})

test_that("the scale of a replicate type is kept when it is not 1", {
  skip_if_not_installed("survey")
  source <- gwsm_rep_source()
  shared <- gwsm_rep_shared(source)

  # JKn keeps scale at 1, so only bootstrap can show a preserved scale.
  source_rep <- as_svrepdesign(source, type = "bootstrap")
  rep_design <- as_svrepdesign(shared, type = "bootstrap")

  expect_false(isTRUE(all.equal(source_rep$scale, 1)))
  expect_identical(rep_design$scale, source_rep$scale)
})

test_that("an altered shared sample is rejected by the integrity check", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()

  # The shared sample has its own integrity record over the target rows.
  tampered <- shared
  tampered$.weight[1] <- tampered$.weight[1] * 2
  expect_error(
    as_svrepdesign(tampered, type = "JKn"),
    class = "samplyr_error_modified_sample"
  )

  dropped <- shared[-1, ]
  expect_error(
    as_svrepdesign(dropped, type = "JKn"),
    class = "samplyr_error_modified_sample"
  )
})

test_that("the integrity error does not recommend a call that is rejected", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()
  tampered <- shared
  tampered$.weight[1] <- tampered$.weight[1] * 2

  msg <- conditionMessage(tryCatch(
    as_svrepdesign(tampered, type = "JKn"),
    condition = function(e) e
  ))
  # A second phase is rejected for a shared sample, so the hint must not suggest one.
  expect_match(msg, "share_weights")
  expect_no_match(msg, "run a second phase")
})

test_that("an altered retained source is rejected by the alignment check", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()

  # The target rows are untouched, so the integrity record still verifies.
  meta <- attr(shared, "metadata")
  meta$weight_share$source_sample$.weight[1] <- 999
  attr(shared, "metadata") <- meta

  expect_silent(check_sample_unmodified(shared, "test"))
  expect_error(
    as_svrepdesign(shared, type = "JKn"),
    class = "samplyr_error_weight_share_misaligned"
  )
})

## Restrictions propagate from the source export

test_that("sharing makes no replicate method more exact", {
  skip_if_not_installed("survey")
  frame <- data.frame(unit = 1:40, st = rep(1:2, each = 20))
  source <- sampling_design() |>
    stratify_by(st) |>
    draw(n = c("1" = 8, "2" = 8), method = "systematic") |>
    execute(frame, seed = 1)
  targets <- data.frame(pid = 1:40, hh = 1:40, y = 1)
  links <- data.frame(unit = 1:40, pid = 1:40)
  shared <- share_weights(
    source,
    targets,
    links,
    by = c(unit = "unit"),
    to = c(pid = "pid"),
    within = hh,
    multiplicity = complete_links()
  )

  # No replicate type reproduces a systematic stage, shared or not.
  expect_error(
    as_svrepdesign(shared, type = "JKn", systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )
  expect_warning(
    as_svrepdesign(shared, type = "JKn", systematic_variance = "warn"),
    class = "samplyr_warning_systematic_variance"
  )
  # The acknowledgement is recorded on the exported object.
  quiet <- as_svrepdesign(
    shared,
    type = "JKn",
    systematic_variance = "approximate"
  )
  expect_false(is.null(attr(quiet, "samplyr_systematic_variance")))
})

test_that("both exports accept the result of share_weights(), by different constructions", {
  skip_if_not_installed("survey")
  shared <- gwsm_rep_shared()

  expect_no_error(as_svrepdesign(shared, type = "JKn"))
  # The linearized route expands the source-target contributions.
  linearized <- as_svydesign(shared)
  expect_gte(nrow(linearized$variables), nrow(shared))
  expect_equal(
    unname(coef(survey::svytotal(~y, linearized))),
    sum(shared$.weight * shared$y)
  )
})

test_that("an ordinary sample's replicate export is unchanged", {
  skip_if_not_installed("survey")
  source <- gwsm_rep_source()

  expect_identical(sample_weight_contract(source), "design")
  expect_no_error(as_svrepdesign(source, type = "JKn"))
  expect_null(attr(
    as_svrepdesign(source, type = "JKn"),
    "samplyr_weight_share"
  ))
})

test_that("RWYB Poisson factors propagate through the recorded sharing operator", {
  skip_if_not_installed("svrep", "0.9.1")
  source <- sampling_design() |>
    draw(frac = .5, method = "bernoulli") |>
    execute(data.frame(unit = 1:40), seed = 42)
  shared <- gwsm_rep_shared(source)
  record <- attr(shared, "metadata")$weight_share
  source_rep <- withr::with_seed(
    42,
    as_svrepdesign(source, type = "rwyb", replicates = 200)
  )
  result <- withr::with_seed(
    42,
    as_svrepdesign(shared, type = "rwyb", replicates = 200)
  )
  expect_equal(
    unname(stats::weights(result, type = "analysis")),
    unname(apply_share_operator(
      record$operator,
      stats::weights(source_rep, type = "analysis")
    ))
  )
  expect_equal(
    unname(stats::weights(result, type = "sampling")),
    shared$.weight
  )
})

# survey's jackknife gave the source census no replicate column, and the
# shared export failed in survey's constructor with "missing value where
# TRUE/FALSE needed".
test_that("the result of share_weights() on a census is exported with variance 0 for every type", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:8, g = rep(c("a", "b"), 4), y = 1:8)
  source <- execute(sampling_design() |> draw(frac = 1), frame, seed = 1)
  shared <- share_weights(
    source,
    targets = frame,
    links = data.frame(id = frame$id),
    by = c(id = "id"),
    to = c(id = "id"),
    within = NULL,
    multiplicity = complete_links()
  )
  checked <- character(0)
  for (type in c("auto", "JK1", "bootstrap", "rwyb")) {
    design <- if (type %in% c("bootstrap", "rwyb")) {
      as_svrepdesign(shared, type = type, replicates = 10)
    } else {
      as_svrepdesign(shared, type = type)
    }
    expect_equal(unname(coef(survey::svytotal(~y, design))), 36)
    expect_lt(as.numeric(stats::vcov(survey::svytotal(~y, design))), 1e-20)
    # Every weight is 1, so survey 4.5's calibrate() needs compress = FALSE.
    calibrated <- survey::calibrate(
      design,
      ~g,
      population = c(`(Intercept)` = 8, gb = 4),
      compress = FALSE
    )
    expect_lt(as.numeric(stats::vcov(survey::svytotal(~y, calibrated))), 1e-20)
    checked <- c(checked, type)
  }
  expect_setequal(checked, c("auto", "JK1", "bootstrap", "rwyb"))
})

test_that("as_svrepdesign() rejects the result of share_weights() with no rows", {
  skip_if_not_installed("survey")
  frame <- data.frame(s = 1:20)
  share <- function(source, links) {
    share_weights(
      source,
      targets = data.frame(t = 1:3),
      links = links,
      by = c(s = "s"),
      to = c(t = "t"),
      within = NULL,
      multiplicity = complete_links()
    )
  }
  designs <- list(
    sampling_design() |> draw(n = 10),
    sampling_design() |> draw(method = "bernoulli", frac = 0.5)
  )
  for (design in designs) {
    source <- execute(design, frame, seed = 1)
    # The links reach no selected source unit.
    shared <- share(source, data.frame(s = 30:32, t = 1:3))
    expect_identical(nrow(shared), 0L)
    cnd <- expect_error(
      as_svrepdesign(shared, type = "rwyb", replicates = 10),
      class = "samplyr_error_svrep_conversion_failed"
    )
    expect_match(conditionMessage(cnd), "Check that `by`", fixed = TRUE)
    # The recovery: links whose keys are the identifiers of the source units.
    linked <- share(source, data.frame(s = source$s[1:3], t = 1:3))
    expect_s3_class(
      as_svrepdesign(linked, type = "rwyb", replicates = 10),
      "svyrep.design"
    )
  }
  # The linearized export of the SRS source keeps the source units as rows.
  shared <- share(
    execute(designs[[1]], frame, seed = 1),
    data.frame(s = 30:32, t = 1:3)
  )
  expect_s3_class(
    suppressWarnings(
      as_svydesign(shared),
      classes = "samplyr_warning_export_empty_parent"
    ),
    "survey.design2"
  )
})
