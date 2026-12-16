## The linearized export of a weight-share transformation

# The oracle is sum_i w_i y_i = sum_j I(j in S) / pi_j * z_j, with
# z_j = sum_i L_ji / L_i * y_i, computed by exporting the source sample with z
# attached. The fixture links 15 of the 90 targets to two dwellings each.

linearized_targets <- function() {
  withr::with_seed(
    3,
    data.frame(
      person_id = 1:90,
      hh = rep(paste0("h", 1:45), each = 2),
      y = round(stats::rnorm(90, 100, 20), 3)
    )
  )
}

linearized_links <- function() {
  rbind(
    data.frame(dw_id = rep(1:45, each = 2), person_id = 1:90),
    # 15 people reached through a second dwelling as well.
    data.frame(dw_id = 46:60, person_id = 1:15)
  )
}

linearized_dwellings <- function() {
  data.frame(
    dw_id = 1:60,
    region = rep(c("n", "s"), each = 30),
    size = rep(c(2, 5, 3, 8, 4, 6), length.out = 60),
    blk = rep(paste0("b", 1:12), each = 5)
  )
}

linearized_shared <- function(source_sample, targets = linearized_targets()) {
  share_weights(
    source_sample,
    targets = targets,
    links = linearized_links(),
    by = c(dw_id = "dw_id"),
    to = c(person_id = "person_id"),
    within = hh,
    multiplicity = complete_links()
  )
}

# The identity, computed from the recorded operator and the source design.
linearized_oracle <- function(shared, source_sample, variable = "y") {
  operator <- attr(shared, "metadata")$weight_share$operator
  contributions <- operator$share * shared[[variable]][operator$target_row]
  totals <- rowsum(contributions, group = operator$source_row, reorder = FALSE)

  derived <- rep(0, nrow(source_sample))
  derived[as.integer(rownames(totals))] <- totals[, 1]
  source_sample$.derived <- derived
  suppressWarnings(
    survey::svytotal(~.derived, as_svydesign(source_sample), na.rm = TRUE),
    classes = "samplyr_warning_systematic_variance"
  )
}

expect_matches_oracle <- function(
  source_sample,
  targets = linearized_targets()
) {
  shared <- linearized_shared(source_sample, targets)
  got <- suppressWarnings(
    survey::svytotal(~y, as_svydesign(shared), na.rm = TRUE),
    classes = "samplyr_warning_systematic_variance"
  )
  want <- linearized_oracle(shared, source_sample)

  expect_equal(unname(coef(got)), unname(coef(want)))
  expect_equal(unname(survey::SE(got)), unname(survey::SE(want)))
  invisible(shared)
}

## The identity

test_that("the total from as_svydesign() is the Horvitz-Thompson total of the derived source variable", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6)) |>
    execute(linearized_dwellings(), seed = 7)

  shared <- expect_matches_oracle(source_sample)

  # The point estimate is the transformation's own weighted total.
  expect_equal(
    unname(coef(survey::svytotal(~y, as_svydesign(shared)))),
    sum(shared$.weight * shared$y)
  )
})

test_that("the identity holds for every source design accepted by as_svydesign()", {
  skip_if_not_installed("survey")
  dwellings <- linearized_dwellings()

  expect_matches_oracle(
    sampling_design() |> draw(n = 18) |> execute(dwellings, seed = 7)
  )
  expect_matches_oracle(
    sampling_design() |>
      draw(n = 18, method = "systematic") |>
      execute(dwellings, seed = 7)
  )
  expect_matches_oracle(
    sampling_design() |>
      add_stage() |>
      cluster_by(blk) |>
      draw(n = 6) |>
      add_stage() |>
      draw(n = 3) |>
      execute(dwellings, seed = 7)
  )
  # With replacement, a size measure included: the variance uses draw
  # identifiers, which the expansion keeps, not a structure over rows.
  expect_matches_oracle(
    sampling_design() |>
      draw(n = 18, method = "pps_multinomial", mos = size) |>
      execute(dwellings, seed = 7)
  )
})

test_that("a target linked to two source units is exported without a condition", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)
  operator <- attr(shared, "metadata")$weight_share$operator

  expect_gt(length(operator$share), nrow(shared))
  expect_gt(max(table(operator$target_row)), 1L)
  expect_identical(
    nrow(as_svydesign(shared)$variables),
    length(operator$share)
  )
})

## The ordering the export depends on

test_that("a source unit is one sampling unit, not one per contribution", {
  skip_if_not_installed("survey")
  # Per-contribution units would understate the variance without failing.
  source_sample <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6)) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)
  svy <- as_svydesign(shared)

  expect_identical(deparse(svy$call$ids), "~.source_unit")
  operator <- attr(shared, "metadata")$weight_share$operator
  expect_identical(
    svy$variables$.source_unit,
    source_sample$.sample_id[operator$source_row]
  )

  # Per-contribution units give a smaller SE on this fixture.
  wrong <- svy
  wrong$variables$.each <- seq_len(nrow(wrong$variables))
  by_row <- survey::svydesign(
    ids = ~.each,
    strata = ~region,
    weights = ~.weight,
    fpc = ~.fpc_1,
    data = wrong$variables,
    nest = TRUE
  )
  expect_lt(
    survey::SE(survey::svytotal(~y, by_row)),
    survey::SE(survey::svytotal(~y, svy))
  )
})

test_that("a source primary unit linked to no target is a zero row", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6)) |>
    execute(linearized_dwellings(), seed = 7)
  unlinked <- source_sample$dw_id[[1L]]
  links <- linearized_links()
  links <- links[links$dw_id != unlinked, , drop = FALSE]
  shared <- share_weights(
    source_sample,
    targets = linearized_targets(),
    links = links,
    by = c(dw_id = "dw_id"),
    to = c(person_id = "person_id"),
    within = hh,
    multiplicity = complete_links()
  )

  # Each dwelling is a primary unit, so the unlinked one keeps a zero row.
  cnd <- expect_warning(
    svy <- as_svydesign(shared),
    "na.rm = TRUE",
    fixed = TRUE,
    class = "samplyr_warning_export_empty_parent"
  )
  expect_identical(cnd$n_empty, 1L)
  zero <- svy$variables[weights(svy) == 0, , drop = FALSE]
  expect_identical(zero$dw_id, unlinked)
  expect_true(is.na(zero$person_id))
  got <- survey::svytotal(~y, svy, na.rm = TRUE)
  want <- linearized_oracle(shared, source_sample)
  expect_equal(unname(coef(got)), unname(coef(want)))
  expect_equal(unname(survey::SE(got)), unname(survey::SE(want)))
})

test_that("a source unit linked to no target inside a primary unit keeps a zero row", {
  skip_if_not_installed("survey")
  dwellings <- linearized_dwellings()
  links <- linearized_links()
  # The fourth dwelling of every block is empty.
  links <- links[links$dw_id %% 5L != 4L, , drop = FALSE]

  for (n_ssu in c(2L, 3L)) {
    source_sample <- sampling_design() |>
      stratify_by(region) |>
      cluster_by(blk) |>
      draw(n = 4) |>
      add_stage() |>
      cluster_by(dw_id) |>
      draw(n = n_ssu) |>
      execute(dwellings, seed = 2)
    shared <- share_weights(
      source_sample,
      targets = linearized_targets(),
      links = links,
      by = c(dw_id = "dw_id"),
      to = c(person_id = "person_id"),
      within = hh,
      multiplicity = complete_links()
    )
    unlinked <- !source_sample$dw_id %in% links$dw_id
    expect_true(any(unlinked))
    expect_true(all(
      source_sample$blk[unlinked] %in%
        source_sample$blk[!unlinked]
    ))

    cnd <- expect_warning(
      svy <- as_svydesign(shared),
      "na.rm = TRUE",
      fixed = TRUE,
      class = "samplyr_warning_export_empty_parent"
    )
    expect_identical(cnd$n_empty, sum(unlinked))
    expect_identical(sum(weights(svy) == 0), sum(unlinked))
    got <- survey::svytotal(~y, svy, na.rm = TRUE)
    want <- linearized_oracle(shared, source_sample)
    expect_equal(unname(coef(got)), unname(coef(want)))
    expect_equal(unname(survey::SE(got)), unname(survey::SE(want)))
  }
})

test_that("the weight of a contribution is the coefficient times the source weight", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)
  operator <- attr(shared, "metadata")$weight_share$operator

  expect_equal(
    as_svydesign(shared)$variables$.weight,
    operator$share * source_sample$.weight[operator$source_row]
  )
  expect_equal(
    sum(as_svydesign(shared)$variables$.weight),
    sum(shared$.weight)
  )
})

test_that("the denominator of a mean is the sum of the shared weights", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)

  expect_equal(
    unname(coef(survey::svymean(~y, as_svydesign(shared)))),
    sum(shared$.weight * shared$y) / sum(shared$.weight)
  )
})

## Rejected sources

test_that("a source design whose variance is indexed by its rows is rejected", {
  skip_if_not_installed("survey")
  # Pairwise and random-size variances do not survive one row becoming several.
  dwellings <- linearized_dwellings()

  designs <- list(
    sampling_design() |> draw(n = 18, method = "pps_brewer", mos = size),
    sampling_design() |> draw(n = 18, method = "pps_poisson", mos = size),
    sampling_design() |> draw(frac = 0.3, method = "bernoulli")
  )
  kinds <- c(
    "a stage with an unequal-probability variance without replacement",
    "a first stage of random size",
    "a first stage of random size"
  )
  for (i in seq_along(designs)) {
    shared <- linearized_shared(execute(designs[[i]], dwellings, seed = 7))
    expect_error(
      as_svydesign(shared),
      paste("source design has", kinds[[i]]),
      class = "samplyr_error_share_weights_source_design"
    )
  }

  # The export named in the error accepts the unequal-probability case.
  unequal <- linearized_shared(
    sampling_design() |>
      draw(n = 18, method = "pps_brewer", mos = size) |>
      execute(dwellings, seed = 7)
  )
  expect_no_error(
    suppressWarnings(
      as_svrepdesign(unequal, type = "subbootstrap"),
      classes = "samplyr_warning_replicate_wr_first_stage"
    )
  )
})

test_that("a source with a later Poisson stage is rejected by as_svydesign()", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    add_stage() |>
    cluster_by(blk) |>
    draw(n = 6) |>
    add_stage() |>
    draw(frac = 0.6, method = "bernoulli") |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)
  err <- expect_error(
    as_svydesign(shared),
    class = "samplyr_error_multistage_poisson_later"
  )
  expect_identical(conditionCall(err)[[1L]], quote(as_svydesign))
})

test_that("a source unit found empty keeps its zero row", {
  skip_if_not_installed("survey")
  # Block b1 has no dwellings in the register, so it has no row.
  dwellings <- linearized_dwellings()
  blocks <- unique(dwellings[c("blk", "region")])
  source_sample <- sampling_design() |>
    cluster_by(blk) |>
    draw(n = 6) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent") |>
    execute(list(blocks, dwellings[dwellings$blk != "b1", ]), seed = 1)
  expect_false("b1" %in% source_sample$blk)
  shared <- expect_matches_oracle(source_sample)

  # Its row has no target, and the replicates keep it in the source design.
  data <- as_svydesign(shared)$variables
  expect_identical(data$blk[is.na(data$person_id)], "b1")
  operator <- attr(shared, "metadata")$weight_share$operator
  totals <- rowsum(
    operator$share * shared$y[operator$target_row],
    group = operator$source_row,
    reorder = FALSE
  )
  source_sample$.derived <- 0
  source_sample$.derived[as.integer(rownames(totals))] <- totals[, 1]
  # survey drops the second stage's correction, and reports it.
  got <- suppressWarnings(
    as_svrepdesign(shared, type = "JK1"),
    classes = "simpleWarning"
  )
  source_rep <- suppressWarnings(
    as_svrepdesign(source_sample, type = "JK1"),
    classes = "simpleWarning"
  )
  expect_identical(nrow(source_rep$variables), nrow(source_sample) + 1L)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, got, na.rm = TRUE))),
    as.vector(survey::SE(
      survey::svytotal(~.derived, source_rep, na.rm = TRUE)
    ))
  )
})

test_that("pps is rejected, because it is indexed by the rows of the source sample", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)

  expect_error(
    as_svydesign(shared, pps = "anything"),
    class = "samplyr_error_share_weights_pps"
  )
})

test_that("arguments forwarded to survey are checked as on every other path", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)

  expect_error(
    as_svydesign(shared, nesst = TRUE),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(shared, ids = ~1),
    class = "samplyr_error_derived_argument"
  )
  expect_error(
    as_svydesign(shared, 5),
    class = "samplyr_error_unnamed_argument"
  )
  expect_s3_class(as_svydesign(shared, check.strata = FALSE), "survey.design2")
  skip_if_not_installed("srvyr")
  expect_error(
    srvyr::as_survey_design(shared, nesst = TRUE),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("the error for a two-phase source recommends the types that accept it", {
  skip_if_not_installed("survey")

  # Both phases declare the dwelling as their unit, so the bridge exists.
  phase1 <- sampling_design() |>
    cluster_by(dw_id) |>
    draw(n = 40) |>
    execute(linearized_dwellings(), seed = 11)
  phase2 <- sampling_design() |>
    cluster_by(dw_id) |>
    draw(n = 18) |>
    execute(phase1, seed = 12)
  shared <- linearized_shared(phase2)

  # The linearized export and the bootstrap reject it, and each error
  # recommends the generalized replicate types, which accept it.
  linear <- tryCatch(as_svydesign(shared), error = identity)
  boot <- tryCatch(
    as_svrepdesign(shared, type = "bootstrap", replicates = 10),
    error = identity
  )
  for (cnd in list(linear, boot)) {
    expect_s3_class(cnd, "samplyr_error_share_weights_twophase_source")
    expect_match(conditionMessage(cnd), "when the source sample is a two-phase")
    expect_match(conditionMessage(cnd), "gen_boot", fixed = TRUE)
    expect_no_match(conditionMessage(cnd), "Use `as_svydesign()`", fixed = TRUE)
  }
  expect_match(conditionMessage(boot), "type = \"bootstrap\"", fixed = TRUE)
  expect_no_match(conditionMessage(linear), "master sample", fixed = TRUE)
  expect_no_match(conditionMessage(boot), "master sample", fixed = TRUE)
  auto <- tryCatch(as_svrepdesign(shared), error = identity)
  expect_match(
    conditionMessage(auto),
    "with the default replicate type cannot export",
    fixed = TRUE
  )
  for (type in c("gen_boot", "fay_gen_rep")) {
    expect_s3_class(as_svrepdesign(shared, type = type), "svyrep.design")
  }

  # The advice it gives instead has to work.
  from_phase1 <- linearized_shared(phase1)
  expect_s3_class(as_svydesign(from_phase1), "survey.design")

  # The ordinary two-phase route keeps its own class and its own advice.
  expect_error(
    as_svrepdesign(phase2, type = "bootstrap", replicates = 10),
    class = "samplyr_error_svrep_twophase_unsupported"
  )
  expect_s3_class(as_svydesign(phase2), "twophase2")
})

test_that("a target column cannot have the name of a source design column", {
  skip_if_not_installed("survey")
  # These names contain the strata, units or counts of the source selection.
  targets <- linearized_targets()
  targets$region <- "n"

  source_sample <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6)) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample, targets)

  expect_error(
    as_svydesign(shared),
    class = "samplyr_error_share_weights_columns"
  )
})

test_that("a target column with a samplyr-like name is exported", {
  skip_if_not_installed("survey")
  # Only the names execute() writes are samplyr's, and share_weights()
  # refuses them in targets. The replicate export already had the others.
  source_sample <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6)) |>
    execute(linearized_dwellings(), seed = 7)
  targets <- linearized_targets()
  targets$.weight_adj <- seq_len(nrow(targets)) + 0.5
  targets$.fpc_note <- rev(seq_len(nrow(targets))) + 0.25
  shared <- linearized_shared(source_sample, targets)
  svy <- as_svydesign(shared)
  operator <- attr(shared, "metadata")$weight_share$operator
  for (nm in c(".weight_adj", ".fpc_note")) {
    expect_identical(
      svy$variables[[nm]],
      shared[[nm]][operator$target_row],
      info = nm
    )
  }
})

test_that("generated source columns never overwrite a user column", {
  skip_if_not_installed("survey")
  # Each generated name is given to a source column, then to a target column.
  element <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 12, s = 6))
  two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(blk) |>
    draw(n = 6) |>
    add_stage() |>
    stratify_by(region) |>
    draw(n = 2)
  with_replacement <- sampling_design() |>
    draw(n = 20, method = "srswr")
  cases <- list(
    list(design = element, generated = ".source_unit"),
    list(design = with_replacement, generated = ".fpc_inf_1"),
    list(design = two_stage, generated = c(".id_1", ".id_2", ".strata_all_1"))
  )

  for (case in cases) {
    source_sample <- execute(case$design, linearized_dwellings(), seed = 7)
    shared <- linearized_shared(source_sample)
    clean <- as_svydesign(shared)
    expect_setequal(
      setdiff(
        names(clean$variables),
        union(names(source_sample), names(shared))
      ),
      case$generated
    )
    reference <- survey::svytotal(~y, clean)

    for (nm in case$generated) {
      user_source <- source_sample
      user_source[[nm]] <- seq_len(nrow(user_source)) + 0.5
      shared <- linearized_shared(user_source)
      svy <- as_svydesign(shared)
      operator <- attr(shared, "metadata")$weight_share$operator
      expect_identical(
        svy$variables[[nm]],
        user_source[[nm]][operator$source_row],
        info = nm
      )
      total <- survey::svytotal(~y, svy)
      expect_equal(coef(total), coef(reference), info = nm)
      expect_equal(vcov(total), vcov(reference), info = nm)

      targets <- linearized_targets()
      targets[[nm]] <- seq_len(nrow(targets)) + 0.5
      shared <- linearized_shared(source_sample, targets)
      svy <- as_svydesign(shared)
      expect_equal(
        unname(coef(survey::svytotal(stats::reformulate(nm), svy))),
        sum(shared$.weight * shared[[nm]]),
        info = nm
      )
      total <- survey::svytotal(~y, svy)
      expect_equal(coef(total), coef(reference), info = nm)
      expect_equal(vcov(total), vcov(reference), info = nm)
    }
  }
})

test_that("as_svydesign() rejects a stack with a shared component", {
  skip_if_not_installed("survey")
  # survey::multiframe() reads one selection probability per row.
  targets <- linearized_targets()
  targets$in_reached <- TRUE
  targets$in_list <- rep(c(TRUE, FALSE, TRUE), 30)

  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample, targets)
  listed <- sampling_design() |>
    draw(n = 20) |>
    execute(targets[targets$in_list, , drop = FALSE], seed = 9)

  frames <- stack_frames(
    reached = shared,
    list = listed,
    membership = c(reached = "in_reached", list = "in_list"),
    key = person_id
  )
  expect_error(
    as_svydesign(frames),
    regexp = "one selection probability",
    class = "samplyr_error_survey_weight_contract"
  )
})

## Contents of the export

test_that("the transformation and its coverage are stored in the exported design", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)
  svy <- as_svydesign(shared)

  record <- attr(svy, "samplyr_weight_share")
  expect_identical(record$algorithm, "generalized_weight_share")
  expect_identical(record$n_source_rows, nrow(source_sample))
  expect_identical(
    record$n_contributions,
    length(attr(shared, "metadata")$weight_share$operator$share)
  )
  expect_false(is_null(attr(svy, "samplyr_weight_share_coverage")))
})

test_that("as_svydesign() records the systematic approximation recorded by the export of the source", {
  skip_if_not_installed("survey")
  frame <- data.frame(unit = 1:40, st = rep(1:2, each = 20), x = rep(1:4, 10))
  designs <- list(
    pps_systematic_mr = sampling_design() |>
      stratify_by(st) |>
      draw(n = c("1" = 8, "2" = 8), method = "pps_systematic_mr", mos = x),
    systematic = sampling_design() |>
      stratify_by(st) |>
      draw(n = c("1" = 8, "2" = 8), method = "systematic")
  )
  expected <- c(pps_systematic_mr = "with_replacement", systematic = "srswor")
  for (method in names(designs)) {
    source <- execute(designs[[method]], frame, seed = 1)
    shared <- share_weights(
      source,
      data.frame(pid = 1:40, hh = 1:40, y = 1),
      data.frame(unit = 1:40, pid = 1:40),
      by = c(unit = "unit"),
      to = c(pid = "pid"),
      within = hh,
      multiplicity = complete_links()
    )
    record <- function(x) {
      attr(
        as_svydesign(x, systematic_variance = "approximate"),
        "samplyr_systematic_variance"
      )
    }
    expect_identical(record(shared), record(source), label = method)
    expect_identical(
      record(shared)$approximation,
      expected[[method]],
      label = method
    )
  }
})

test_that("a modified result is rejected before the export is built", {
  skip_if_not_installed("survey")
  source_sample <- sampling_design() |>
    draw(n = 18) |>
    execute(linearized_dwellings(), seed = 7)
  shared <- linearized_shared(source_sample)

  tampered <- shared
  tampered$.weight <- tampered$.weight * 2
  expect_error(as_svydesign(tampered), class = "samplyr_error")

  # The integrity record does not cover the source, so the alignment check rejects it.
  altered <- shared
  metadata <- attr(altered, "metadata")
  metadata$weight_share$source_sample$.weight[[1]] <- 999
  attr(altered, "metadata") <- metadata

  expect_silent(check_sample_unmodified(altered, "test"))
  expect_error(
    as_svydesign(altered),
    class = "samplyr_error_weight_share_misaligned"
  )

  # Reordering is recoverable, and gives the same numbers.
  reordered <- shared[rev(seq_len(nrow(shared))), ]
  expect_equal(
    unname(coef(survey::svytotal(~y, as_svydesign(reordered)))),
    unname(coef(survey::svytotal(~y, as_svydesign(shared))))
  )
  expect_equal(
    unname(survey::SE(survey::svytotal(~y, as_svydesign(reordered)))),
    unname(survey::SE(survey::svytotal(~y, as_svydesign(shared))))
  )
})

test_that("a source with take-all strata of one unit is exported with variance 0", {
  skip_if_not_installed("survey")
  # Each dwelling is a separate take-all stratum: the shared total is
  # exact, as the census of the source is.
  dwellings <- linearized_dwellings()
  dwellings$st <- paste0("s", seq_len(nrow(dwellings)))
  source <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 1) |>
    execute(dwellings, seed = 1)
  shared <- share_weights(
    source,
    targets = linearized_targets(),
    links = linearized_links(),
    by = c(dw_id = "dw_id"),
    to = c(person_id = "person_id"),
    within = hh,
    multiplicity = complete_links()
  )
  svy <- as_svydesign(shared)
  total <- survey::svytotal(~y, svy)
  expect_equal(as.vector(survey::SE(total)), 0)
  expect_equal(unname(stats::coef(total)), sum(shared$.weight * shared$y))
})

# The generalized types list the source's rows in draw order, and the
# share operator uses them in recorded order. Matched by position, a
# reversed source gave its targets other units' weights.
test_that("a reordered source gives the same shared weights for every replicate type", {
  skip_if_slow()
  skip_if_not_installed("survey")
  source <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 4, s = 12)) |>
    execute(linearized_dwellings(), seed = 5)
  expect_false(isTRUE(all.equal(source$.weight[1], source$.weight[16])))
  reversed <- source[rev(seq_len(nrow(source))), ]
  fit <- function(src, type) {
    shared <- linearized_shared(src)
    design <- if (identical(type, "linear")) {
      as_svydesign(shared)
    } else {
      args <- switch(
        type,
        gen_boot = list(replicates = 50, variance_options = list(seed = 3)),
        list()
      )
      do.call(as_svrepdesign, c(list(shared, type = type), args))
    }
    e <- survey::svytotal(~y, design, na.rm = TRUE)
    c(unname(coef(e)), as.numeric(survey::SE(e)))
  }
  want <- unname(coef(linearized_oracle(
    linearized_shared(source),
    source
  )))
  checked <- character(0)
  for (type in c("linear", "JKn", "gen_boot", "fay_gen_rep")) {
    drawn <- fit(source, type)
    expect_equal(drawn[1], want, info = type)
    expect_equal(fit(reversed, type), drawn, info = type)
    checked <- c(checked, type)
  }
  expect_setequal(checked, c("linear", "JKn", "gen_boot", "fay_gen_rep"))
  # A reordered two-phase source as well.
  phase1 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(n = 6, s = 20)) |>
    execute(linearized_dwellings(), seed = 11)
  phase2 <- sampling_design() |> draw(n = 14) |> execute(phase1, seed = 12)
  expect_equal(
    fit(phase2[rev(seq_len(nrow(phase2))), ], "fay_gen_rep"),
    fit(phase2, "fay_gen_rep")
  )
})

test_that("a source row not listed exactly once in the generalized export is rejected", {
  source <- data.frame(.sample_id = c(3L, 1L, 2L))
  listed <- function(ids) list(variables = data.frame(.sample_id = ids))
  rows <- samplyr:::share_source_rows
  expect_identical(rows(source, listed(1:3), 3L, "fay_gen_rep"), c(3L, 1L, 2L))
  # Zero rows follow the source rows and are not matched.
  expect_identical(
    rows(source, listed(c(1:3, NA)), 3L, "gen_boot"),
    c(3L, 1L, 2L)
  )
  for (ids in list(c(1L, 2L, 4L), c(1L, 2L, 3L, 3L), NULL)) {
    expect_error(
      rows(source, listed(ids), 3L, "gen_boot"),
      class = "samplyr_error_weight_share_misaligned"
    )
  }
  # The other types keep the source's order, and so does a source whose
  # ids do not identify its rows.
  expect_identical(rows(source, listed(c(1L, 2L, 4L)), 3L, "JKn"), 1:3)
  expect_identical(
    rows(data.frame(.sample_id = c(1L, 1L, 2L)), listed(1:3), 3L, "gen_boot"),
    1:3
  )
})

test_that("as_svrepdesign() accepts generalized replicate types for weights shared from a two-phase source", {
  # WS9: the target's replicate variance is the source's for the derived
  # variable, survey's two-phase variance, as SRS then SRS has a PSD form.
  skip_if_not_installed("survey")
  phase1 <- sampling_design() |>
    cluster_by(dw_id) |>
    draw(n = 40) |>
    execute(linearized_dwellings(), seed = 11)
  phase2 <- sampling_design() |>
    cluster_by(dw_id) |>
    draw(n = 18) |>
    execute(phase1, seed = 12)
  shared <- linearized_shared(phase2)
  operator <- attr(shared, "metadata")$weight_share$operator
  totals <- rowsum(
    operator$share * shared$y[operator$target_row],
    group = operator$source_row,
    reorder = FALSE
  )
  derived <- rep(0, nrow(phase2))
  derived[as.integer(rownames(totals))] <- totals[, 1]
  phase2$.derived <- derived
  fay <- as_svrepdesign(shared, type = "fay_gen_rep")
  got <- survey::svytotal(~y, fay, na.rm = TRUE)
  want <- survey::svytotal(~.derived, as_svydesign(phase2))
  expect_equal(unname(coef(got)), unname(coef(want)))
  expect_equal(
    as.numeric(survey::SE(got)),
    as.numeric(survey::SE(want)),
    tolerance = 1e-10
  )
  # The other types still reject a two-phase source.
  expect_error(
    as_svrepdesign(shared, type = "bootstrap", replicates = 10),
    class = "samplyr_error_share_weights_twophase_source"
  )
})
