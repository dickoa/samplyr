## The report against what the exports raise

ve_check <- function(
  label,
  design,
  frame,
  seeds = 1:2,
  report = variance_estimators(design, frame)
) {
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  for (seed in seeds) {
    sample <- suppressMessages(
      suppressWarnings(
        execute(design, frame, seed = seed),
        classes = "samplyr_warning_empty_parent"
      ),
      classes = c(
        "samplyr_message_certainty_selected",
        "samplyr_message_singleton_pool"
      )
    )
    for (i in seq_along(keys)) {
      row <- report[i, ]
      if (row$status == "not_applicable" || keys[i] == "random_groups") {
        next
      }
      outcome <- ve_outcome(keys[i], sample, frame)
      why <- ve_disagreement(row, outcome)
      if (!is_null(why)) {
        problems <- c(
          problems,
          paste0(label, " seed ", seed, " ", keys[i], ": ", why)
        )
      }
    }
  }
  problems
}

test_that("every single-phase row agrees with what its export raises", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_frame()
  designs <- ve_designs()
  problems <- unlist(Map(
    ve_check,
    names(designs),
    designs,
    MoreArgs = list(frame = frame)
  ))
  expect_identical(problems, character(0))
})

test_that("the report made without a frame agrees too", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_frame()
  # Only the frame shows that a systematic stage selects every unit, or one
  # unit per pool, or that a size covers every unit.
  designs <- ve_designs()
  designs[c(
    "systematic_census",
    "systematic_one",
    "pps_systematic_one",
    "systematic_mr_one",
    "systematic_one_per_psu",
    "systematic_certain_plus_one",
    "pps_census"
  )] <- NULL
  problems <- unlist(Map(
    function(label, design) {
      ve_check(label, design, frame, report = variance_estimators(design))
    },
    names(designs),
    designs
  ))
  expect_identical(problems, character(0))
})

## The report of an executed sample

## An executed sample has its frame digest, so what the digest determines is
## a status and no longer a risk. The exports are the reference.
test_that("the report of an executed sample agrees with its exports at every digest level", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_frame()
  designs <- ve_designs()
  designs[c(
    "systematic_census",
    "systematic_one",
    "pps_systematic_one",
    "systematic_mr_one",
    "systematic_one_per_psu",
    "systematic_certain_plus_one",
    "pps_census"
  )] <- NULL
  designs$cps <- sampling_design() |>
    draw(n = 6, method = "pps_cps", mos = mos)
  # A summary keeps the cluster stage's probabilities and summarizes the element
  # stage's, so the record of the second joint stage is used.
  designs$cps_two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_cps", mos = mos) |>
    add_stage() |>
    draw(n = 2, method = "pps_cps", mos = x)
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  checked <- character(0)
  for (label in names(designs)) {
    for (level in c("none", "summary", "full")) {
      sample <- suppressMessages(
        execute(designs[[label]], frame, seed = 1, frame_digest = level),
        classes = "samplyr_message_singleton_pool"
      )
      report <- variance_estimators(sample)
      for (i in seq_along(keys)) {
        row <- report[i, ]
        # The joint row's matrix is computed from the frame here, and
        # random groups need a replicated execution.
        if (
          row$status == "not_applicable" ||
            keys[i] %in% c("joint", "random_groups")
        ) {
          next
        }
        why <- ve_disagreement(row, ve_outcome(keys[i], sample, frame))
        if (!is_null(why)) {
          problems <- c(problems, paste(label, level, keys[i], why))
        }
      }
      checked <- c(checked, paste(label, level))
    }
  }
  expect_identical(problems, character(0))
  expect_setequal(
    checked,
    as.vector(outer(names(designs), c("none", "summary", "full"), paste))
  )
})

## The report of a sample, alone and with its frame

# Cases whose verdict turns on what a stratum drew, each on a separate frame.
ve_sample_cases <- function() {
  strata <- function(st, vg = NULL, y = seq_along(st)) {
    f <- data.frame(id = seq_along(st), st = st, y = y)
    if (!is_null(vg)) {
      f$vg <- vg
    }
    f
  }
  psus <- data.frame(
    h = rep(c("A", "B"), c(4, 16)),
    psu = rep(1:6, c(2, 2, 4, 4, 4, 4)),
    y = 1:20
  )
  later <- expand.grid(k = 1:3, sst = 1:4, ea = 1:6)
  later$region <- ifelse(later$ea <= 3, "n", "s")
  later$pair <- (later$sst + 1) %/% 2
  later$y <- seq_len(nrow(later)) %% 9
  list(
    odd_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 3)), c(rep("p", 8), NA, NA, NA))
    ),
    even_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 2)),
      strata(rep(c("A", "B", "C"), c(4, 4, 2)), c(rep("p", 8), "x", "q"))
    ),
    pooled_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = 1),
      strata(rep(c("A", "B"), each = 4), "p")
    ),
    odd_take = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 2, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 6)))
    ),
    lone_stratum = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 1)),
      strata(rep(c("A", "B"), each = 4))
    ),
    srs_ten = list(
      sampling_design() |> draw(n = 10),
      strata(rep("A", 100))
    ),
    certain_psu_one_below = list(
      sampling_design() |>
        stratify_by(h) |>
        cluster_by(psu) |>
        draw(n = c(A = 2, B = 2)) |>
        add_stage() |>
        draw(frac = 0.5),
      psus
    ),
    later_declared = list(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    ),
    later_stratified = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 3) |>
        add_stage() |>
        stratify_by(sst) |>
        draw(n = 1),
      later
    ),
    later_declared_census = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(frac = 1) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    ),
    # Partial samples: the exports use the stages drawn so far.
    partial_before_bernoulli = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 3) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1L
    ),
    partial_before_declared = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 4) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later,
      stages = 1L
    ),
    partial_census_first = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 6) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1L
    ),
    partial_two_of_three = list(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        cluster_by(sst) |>
        draw(n = 2) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1:2
    )
  )
}

# Every case of the grid and of ve_sample_cases(), as design and frame.
ve_sweep_cases <- function() {
  grid <- lapply(ve_designs(), function(d) list(d, ve_frame()))
  c(grid, ve_sample_cases())
}

# One row per case, digest level, route and estimator: the report's status,
# class, decider and the classes its risks name, with what the export
# raised. The joint row and random groups are left out, as above.
ve_sample_sweep <- function(
  cases = ve_sweep_cases(),
  levels = c("none", "summary", "full")
) {
  quiet <- function(expr) {
    suppressMessages(expr, classes = "samplyr_message_singleton_pool")
  }
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  rows <- list()
  for (label in names(cases)) {
    design <- cases[[label]][[1]]
    frame <- cases[[label]][[2]]
    stages <- cases[[label]][["stages"]]
    for (level in levels) {
      sample <- quiet(execute(
        design,
        frame,
        stages = stages,
        seed = 1,
        frame_digest = level
      ))
      reports <- list(
        sample = quiet(variance_estimators(sample)),
        sample_frame = quiet(variance_estimators(sample, frame))
      )
      for (i in seq_along(keys)) {
        if (keys[i] %in% c("joint", "random_groups")) {
          next
        }
        outcome <- NULL
        for (route in names(reports)) {
          row <- reports[[route]][i, ]
          if (row$status == "not_applicable") {
            next
          }
          outcome <- outcome %||% ve_outcome(keys[i], sample, frame)
          why <- ve_disagreement(row, outcome)
          rows[[length(rows) + 1L]] <- data.frame(
            case = label,
            level = level,
            route = route,
            key = keys[i],
            status = row$status,
            class = row$class,
            determined_by = row$determined_by,
            risk = paste(ve_allowed(row), collapse = " "),
            risk_text = row$sample_risk,
            export_error = outcome$error,
            export_warnings = paste(outcome$warnings, collapse = " "),
            disagreement = why %||% NA_character_
          )
        }
      }
    }
  }
  do.call(rbind, rows)
}

# Only a sample without a digest still disagrees with its exports: the
# sample alone does not show a census or one unit per stratum, and states
# the warnings of a stage that draws. The set is exact, so a fix shrinks
# it and a new entry is a regression.
#
# Warnings an export raised that its row reports as a risk form an exact
# set as well: a row that stops stating a warning it states now is a
# regression. Only a sample without a digest has them.
test_that("a sample's report agrees with its exports, alone and with its frame", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  sweep <- ve_sample_sweep()
  bad <- sweep[!is.na(sweep$disagreement), ]
  no_digest <- c(
    "partial_census_first sample subbootstrap",
    "pps_census sample bootstrap",
    "pps_census sample BRR",
    "pps_census sample Fay",
    "pps_census sample JKn",
    "pps_census sample mrbbootstrap",
    "pps_census sample subbootstrap",
    "pps_systematic_one sample linearization",
    "systematic_census sample bootstrap",
    "systematic_census sample BRR",
    "systematic_census sample Fay",
    "systematic_census sample fay_gen_rep",
    "systematic_census sample gen_boot",
    "systematic_census sample linearization",
    "systematic_census sample mrbbootstrap",
    "systematic_census sample rwyb",
    "systematic_census sample subbootstrap",
    "systematic_certain_plus_one sample linearization",
    "systematic_mr_one sample linearization",
    "systematic_one sample linearization",
    "systematic_one_per_psu sample bootstrap",
    "systematic_one_per_psu sample JKn",
    "systematic_one_per_psu sample linearization",
    "systematic_one_per_psu sample subbootstrap"
  )
  expect_setequal(
    paste(bad$case, bad$route, bad$key, bad$level),
    paste(no_digest, "none")
  )
  st <- function(x) ifelse(is.na(x), "", x)
  unstated <- is.na(sweep$export_error) &
    mapply(
      function(class, raised) {
        raised <- strsplit(st(raised), " ", fixed = TRUE)[[1]]
        length(setdiff(raised, strsplit(st(class), ", ", fixed = TRUE)[[1]])) >
          0L
      },
      sweep$class,
      sweep$export_warnings
    )
  u <- sweep[unstated, ]
  expect_setequal(
    paste(u$case, u$route, u$key, u$level),
    paste(
      c(
        "certain_psu_one_below sample linearization",
        "certainty sample linearization",
        "certainty_one_below sample linearization",
        "certainty_then_pps sample bootstrap",
        "certainty_then_pps sample BRR",
        "certainty_then_pps sample Fay",
        "certainty_then_pps sample JKn",
        "certainty_then_pps sample subbootstrap",
        "later_stratified sample linearization",
        "lone_stratum sample linearization",
        "one_per_psu sample linearization",
        "one_per_stratum sample linearization",
        "pps_systematic_one sample linearization",
        "singleton_stratum sample linearization",
        "systematic_certain_plus_one sample linearization",
        "systematic_mr_one sample linearization",
        "systematic_one sample linearization",
        "systematic_one_per_psu sample linearization",
        # The numbers of units that scale the bootstrap require the digest.
        "two_per_stratum sample bootstrap",
        "two_stage sample bootstrap",
        "one_per_psu sample bootstrap",
        "systematic_one_per_psu sample bootstrap",
        "multinomial_certainty sample bootstrap",
        "chromy_certainty_two_stage sample bootstrap",
        "systematic_mr_certainty sample bootstrap",
        "stratum_taken_whole sample bootstrap",
        "odd_take sample bootstrap",
        "later_declared sample bootstrap",
        "later_stratified sample bootstrap",
        "partial_before_bernoulli sample bootstrap",
        "partial_before_declared sample bootstrap",
        "partial_two_of_three sample bootstrap"
      ),
      "none"
    )
  )
  expect_setequal(
    unique(paste(sweep$case, sweep$level, sweep$route)),
    as.vector(outer(
      outer(names(ve_sweep_cases()), c("none", "summary", "full"), paste),
      c("sample", "sample_frame"),
      paste
    ))
  )
})

# Declared variance strata are read from the sample's rows. A stratum of
# three selected in full with a collapsed pair cannot be split into
# half-samples, and collapsed strata give no stratum of one, at stage 1 and
# within each selected parent at stage 2.
test_that("the facts fixed by the draws of a sample are determined by the sample alone", {
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(expr, classes = "samplyr_message_singleton_pool")
  }
  cases <- ve_sample_cases()
  drawn <- function(case, ...) {
    quiet(execute(cases[[case]][[1]], cases[[case]][[2]], seed = 1, ...))
  }
  row <- function(sample, estimator) {
    report <- quiet(variance_estimators(sample))
    report[report$estimator == estimator, ]
  }
  # A stratum drawing three units cannot be split into half-samples.
  r <- row(drawn("odd_take"), "Balanced repeated replication")
  expect_identical(r$status, "unsupported")
  expect_identical(r$class, "samplyr_error_svrep_conversion_failed")
  expect_identical(r$determined_by, "sample")
  expect_error(
    quiet(as_svrepdesign(drawn("odd_take"), type = "BRR")),
    class = "samplyr_error_svrep_conversion_failed"
  )
  # Ten units from one stratum give no stratum of one to warn about.
  report <- quiet(variance_estimators(drawn("srs_ten")))
  expect_false(any(grepl("one sampled unit", report$sample_risk)))
  # A stratum that drew one unit is one the export warns about.
  r <- row(drawn("lone_stratum"), "Taylor linearization")
  expect_identical(r$status, "approximate")
  expect_identical(r$class, "samplyr_warning_lonely_psu")
  expect_identical(r$determined_by, "sample")
  # A PSU taken with certainty that keeps one stage-2 unit is a stratum of
  # one for the generalized replicates.
  s <- drawn("certain_psu_one_below")
  r <- row(s, "Fay's generalized replication")
  expect_identical(r$status, "unsupported")
  expect_identical(r$class, "samplyr_error_variance_singleton")
  expect_identical(r$determined_by, "sample")
  expect_error(
    quiet(as_svrepdesign(s, type = "fay_gen_rep")),
    class = "samplyr_error_variance_singleton"
  )
  # The small PSUs take one unit at stage 2, and the sample selected none of
  # them, so no stratum of one is left.
  s <- quiet(execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 2) |>
      add_stage() |>
      draw(frac = 0.5),
    data.frame(psu = rep(1:6, c(2, 2, 4, 4, 4, 4)), y = 1:20),
    seed = 4
  ))
  expect_true(all(s$psu > 2))
  report <- quiet(variance_estimators(s))
  expect_identical(
    report$status[
      report$estimator %in%
        c(
          "Taylor linearization",
          "Fay's generalized replication"
        )
    ],
    c("supported", "supported")
  )
  r <- row(drawn("odd_census_beside_pair"), "Balanced repeated replication")
  expect_identical(r$status, "unsupported")
  expect_identical(r$class, "samplyr_error_svrep_conversion_failed")
  expect_identical(r$determined_by, "sample")
  for (case in c("pooled_pair", "later_declared")) {
    report <- quiet(variance_estimators(drawn(case)))
    expect_false(
      any(grepl("one sampled unit", report$sample_risk)),
      label = case
    )
  }
  # A stage drawn with minimum replacement and no certainty rule has no
  # certainty unit, so its strata of one are determined too.
  s <- quiet(execute(ve_designs()$systematic_mr_one, ve_frame(), seed = 1))
  r <- row(s, "Taylor linearization")
  expect_identical(r$status, "approximate")
  expect_identical(r$class, "samplyr_warning_lonely_psu")
  expect_identical(r$determined_by, "sample")
  # Without a digest the draws are not read, and the rejection stays a risk.
  r <- row(
    drawn("odd_take", frame_digest = "none"),
    "Balanced repeated replication"
  )
  expect_identical(r$status, "approximate")
  expect_match(
    r$sample_risk,
    "samplyr_error_svrep_conversion_failed",
    fixed = TRUE
  )
  # survey's Poisson design uses no stratum's spread, so a stratum of one
  # unit is no risk there.
  s <- quiet(execute(
    sampling_design() |>
      stratify_by(st) |>
      draw(frac = 0.3, method = "bernoulli"),
    data.frame(st = rep(c("A", "B"), each = 20), y = 1:40),
    seed = 1
  ))
  r <- row(s, "Taylor linearization")
  expect_false(grepl("samplyr_warning_lonely_psu", r$sample_risk %|% ""))
})

test_that("the frame determines a stage-2 stratum of one unit under a PSU selected in full", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  # Stratum A's two PSUs are selected in full and keep one stage-2 unit each.
  case <- ve_sample_cases()$certain_psu_one_below
  report <- variance_estimators(case[[1]], case[[2]])
  s <- execute(case[[1]], case[[2]], seed = 1)
  expected <- list(
    linearization = c("approximate", "samplyr_warning_lonely_psu"),
    mrbbootstrap = c("unsupported", "samplyr_error_svrep_conversion_failed"),
    rwyb = c("unsupported", "samplyr_error_rwyb_singleton"),
    fay_gen_rep = c("unsupported", "samplyr_error_variance_singleton")
  )
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  for (key in names(expected)) {
    row <- report[match(key, keys), ]
    expect_identical(c(row$status, row$class), expected[[key]], label = key)
    expect_identical(row$determined_by, "frame", label = key)
    outcome <- ve_outcome(key, s, case[[2]])
    raised <- c(outcome$error, outcome$warnings)
    expect_true(expected[[key]][2] %in% raised, label = key)
  }
  # Under PSUs that a draw may not select, a stratum of one stays a risk.
  report <- variance_estimators(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 2) |>
      add_stage() |>
      draw(frac = 0.5),
    data.frame(psu = rep(1:6, c(2, 2, 4, 4, 4, 4)), y = 1:20)
  )
  expect_identical(report$status[1], "supported")
  expect_match(report$sample_risk[1], "can have one sampled unit")
})

test_that("JK1 applies to a first stage without strata, for any strata at a later stage", {
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(
      suppressWarnings(
        expr,
        classes = "samplyr_warning_replicate_first_stage_fpc"
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  case <- ve_sample_cases()$later_stratified
  s <- quiet(execute(case[[1]], case[[2]], seed = 1))
  vcov_of <- function(design) {
    stats::vcov(survey::svytotal(~y, design))[1]
  }
  # Oracle: survey's JK1 on the first stage alone, read from the sample's
  # own columns.
  rows <- as.data.frame(s)
  first <- survey::svydesign(
    ids = ~ea,
    weights = ~.weight,
    fpc = ~.fpc_1,
    data = rows
  )
  target <- vcov_of(quiet(survey::as.svrepdesign(first, type = "JK1")))
  expect_equal(vcov_of(quiet(as_svrepdesign(s, type = "JK1"))), target)
  auto <- quiet(as_svrepdesign(s, type = "auto"))
  expect_identical(auto$type, "JK1")
  expect_equal(vcov_of(auto), target)
  # JKn needs a stratified first stage, as without the stage-2 strata.
  expect_error(
    quiet(as_svrepdesign(s, type = "JKn")),
    class = "samplyr_error_svrep_conversion_failed"
  )
  for (report in list(
    quiet(variance_estimators(s)),
    quiet(variance_estimators(case[[1]], case[[2]]))
  )) {
    status <- report$status[match(
      c('as_svrepdesign(x, type = "JK1")', 'as_svrepdesign(x, type = "JKn")'),
      report$call
    )]
    expect_identical(status, c("approximate", "unsupported"))
  }
})

test_that("BRR and Fay require a stratified first stage, for any strata at a later stage", {
  skip_if_slow()
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(expr, classes = "samplyr_message_singleton_pool")
  }
  later <- ve_sample_cases()$later_stratified[[2]]
  # An even number of first-stage units: survey would pair them as one
  # stratum if the later strata reached it.
  for (method in c("srswor", "srswr")) {
    for (n in c(2L, 4L)) {
      d <- sampling_design() |>
        cluster_by(ea) |>
        draw(n = n, method = method) |>
        add_stage() |>
        stratify_by(sst) |>
        draw(n = 1)
      s <- quiet(execute(d, later, seed = 1))
      label <- paste(method, n)
      for (type in c("BRR", "Fay")) {
        expect_error(
          quiet(as_svrepdesign(s, type = type)),
          "unstratified",
          class = "samplyr_error_svrep_conversion_failed",
          label = paste(label, type)
        )
      }
      for (report in list(
        quiet(variance_estimators(s)),
        quiet(variance_estimators(d, later))
      )) {
        rows <- match(
          c(
            'as_svrepdesign(x, type = "BRR")',
            'as_svrepdesign(x, type = "Fay")'
          ),
          report$call
        )
        expect_identical(
          report$status[rows],
          rep("unsupported", 2L),
          label = label
        )
        expect_identical(
          report$class[rows],
          rep("samplyr_error_svrep_conversion_failed", 2L),
          label = label
        )
      }
    }
  }
})

test_that("a spatially balanced stage is unsupported as a method without variance form", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:60, x = (1:60 %% 7) / 7, z = (1:60 %% 11) / 11)
  frame$size <- 10 + frame$id %% 5
  frame$y <- frame$size * 2
  design <- sampling_design() |>
    draw(n = 12, method = "scps", mos = size, spread = c(x, z))
  s <- execute(design, frame, seed = 3)
  class <- "samplyr_error_variance_method_unsupported"
  calls <- c("as_svydesign(x)", 'as_svrepdesign(x, type = "JK1")')
  for (report in list(
    variance_estimators(s),
    variance_estimators(design, frame)
  )) {
    expect_identical(report$class[match(calls, report$call)], rep(class, 2L))
  }
  expect_error(as_svydesign(s), class = class)
  expect_error(as_svrepdesign(s, type = "JK1"), class = class)
})

test_that("a partial sample is reported for the stages it has drawn", {
  skip_if_not_installed("survey")
  cases <- ve_sample_cases()
  vcov_of <- function(design) {
    stats::vcov(survey::svytotal(~y, design))[1]
  }
  case <- cases$partial_before_bernoulli
  s <- execute(case[[1]], case[[2]], stages = case$stages, seed = 13)
  # Oracle: survey's one-stage design built from the sample's columns.
  rows <- as.data.frame(s)
  first <- survey::svydesign(
    ids = ~ea,
    weights = ~.weight,
    fpc = ~.fpc_1,
    data = rows
  )
  expect_equal(vcov_of(as_svydesign(s)), vcov_of(first))
  expect_equal(
    vcov_of(as_svrepdesign(s, type = "JK1")),
    vcov_of(survey::as.svrepdesign(first, type = "JK1"))
  )
  calls <- c("as_svydesign(x)", 'as_svrepdesign(x, type = "JK1")')
  for (report in list(
    variance_estimators(s),
    variance_estimators(s, case[[2]])
  )) {
    rows <- match(calls, report$call)
    expect_identical(report$status[rows], c("supported", "supported"))
  }
  # The design's report still covers its Bernoulli stage.
  report <- variance_estimators(case[[1]], case[[2]])
  rows <- match(calls, report$call)
  expect_identical(report$status[rows], c("unsupported", "unsupported"))
  expect_identical(
    report$class[rows],
    c(
      "samplyr_error_multistage_poisson_later",
      "samplyr_error_poisson_replicates"
    )
  )
  # A declared grouping at a stage not yet drawn is not reported.
  case <- cases$partial_before_declared
  notes <- function(stages) {
    s <- execute(case[[1]], case[[2]], stages = stages, seed = 1)
    unlist(variance_estimators(s)$note)
  }
  grouping <- "variance strata of stage 2"
  expect_true(any(grepl(grouping, notes(NULL), fixed = TRUE)))
  expect_false(any(grepl(grouping, notes(case$stages), fixed = TRUE)))
  # The registers of every stage give the drawn stage its register.
  s <- execute(case[[1]], case[[2]], stages = case$stages, seed = 1)
  eas <- unique(case[[2]]["ea"])
  expect_identical(
    variance_estimators(s, list(eas, case[[2]])),
    variance_estimators(s, list(eas))
  )
  expect_error(
    variance_estimators(s, list(eas, case[[2]], case[[2]])),
    class = "samplyr_error_frame_count"
  )
})

test_that("the status of a method with exact joint probabilities is determined by the digest of the sample", {
  skip_if_not_installed("survey")
  frame <- ve_frame()
  generalized <- c("Generalized bootstrap", "Fay's generalized replication")
  expected <- list(
    none = list("unsupported", "samplyr_error_no_digest", "sample"),
    summary = list(
      "unsupported",
      "samplyr_error_variance_joint_unavailable",
      "sample"
    ),
    full = list("supported", NA_character_, "design")
  )
  for (method in c("pps_cps", "pps_sampford")) {
    design <- sampling_design() |> draw(n = 6, method = method, mos = mos)
    # A design has no digest yet, so the need stays a risk.
    of_design <- variance_estimators(design)
    of_design <- of_design[of_design$estimator %in% generalized, ]
    expect_identical(of_design$status, rep("supported", 2))
    expect_match(
      of_design$sample_risk,
      "samplyr_error_variance_joint_unavailable",
      fixed = TRUE
    )
    for (level in names(expected)) {
      s <- execute(design, frame, seed = 1, frame_digest = level)
      rows <- variance_estimators(s)
      rows <- rows[rows$estimator %in% generalized, ]
      label <- paste(method, level)
      expect_identical(
        rows$status,
        rep(expected[[level]][[1]], 2),
        label = label
      )
      expect_identical(
        rows$class,
        rep(expected[[level]][[2]], 2),
        label = label
      )
      expect_identical(
        rows$determined_by,
        rep(expected[[level]][[3]], 2),
        label = label
      )
      # The need is no longer listed among the risks.
      expect_false(
        any(grepl("variance_joint_unavailable", rows$sample_risk)),
        label = label
      )
      outcome <- tryCatch(
        {
          as_svrepdesign(s, type = "fay_gen_rep")
          NA_character_
        },
        samplyr_error = function(e) class(e)[1L]
      )
      expect_identical(outcome, expected[[level]][[2]], label = label)
    }
  }
})

test_that("the joint-probability risk names the phase of its stage", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    psu = rep(1:40, each = 2),
    size = rep(11:50, each = 2),
    y = 1:80
  )
  first <- sampling_design() |> draw(n = 40) |> execute(frame, seed = 5)
  cps <- sampling_design() |> draw(n = 10, method = "pps_cps", mos = size)
  risk <- function(r) r$sample_risk[r$estimator == "Generalized bootstrap"]
  expect_match(
    risk(variance_estimators(cps, first)),
    paste(
      "Computing the joint probabilities of stage 1 of phase 2 requires",
      "the inclusion probability of every unit"
    ),
    fixed = TRUE
  )
  expect_match(
    risk(variance_estimators(cps)),
    "Computing the joint probabilities of stage 1 requires",
    fixed = TRUE
  )
  # The joint probabilities of pps_sps are approximations, so the export
  # error does not call them exact.
  clusters <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 30) |>
    execute(frame, seed = 5)
  sps <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size) |>
    execute(clusters, seed = 8, frame_digest = "summary")
  err <- expect_error(
    as_svrepdesign(sps, type = "fay_gen_rep"),
    class = "samplyr_error_variance_joint_unavailable"
  )
  expect_match(
    conditionMessage(err),
    "Stage 1's joint probabilities cannot be computed",
    fixed = TRUE
  )
})

test_that("a summary digest suffices for clusters and constant probabilities", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    psu = rep(1:20, each = 2),
    size = rep(11:30, each = 2),
    y = 1:40
  )
  generalized <- c("Generalized bootstrap", "Fay's generalized replication")
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_cps", mos = size)
  # A summary digest stores the probability of every cluster, so the design
  # has no risk.
  of_design <- variance_estimators(design)
  of_design <- of_design[of_design$estimator %in% generalized, ]
  expect_false(any(grepl("variance_joint_unavailable", of_design$sample_risk)))

  totals <- lapply(c("summary", "full"), function(level) {
    s <- execute(design, frame, seed = 1, frame_digest = level)
    rows <- variance_estimators(s)
    rows <- rows[rows$estimator %in% generalized, ]
    expect_identical(rows$status, rep("supported", 2), label = level)
    survey::svytotal(~y, as_svrepdesign(s, type = "fay_gen_rep"))
  })
  expect_identical(coef(totals[[1]]), coef(totals[[2]]))
  expect_identical(survey::SE(totals[[1]]), survey::SE(totals[[2]]))

  # The probabilities of an element stage can vary within a pool, which
  # only the frame determines.
  element <- sampling_design() |> draw(n = 6, method = "pps_cps", mos = size)
  risk <- variance_estimators(element)
  risk <- risk$sample_risk[risk$estimator == "Generalized bootstrap"]
  expect_match(
    risk,
    "When the probabilities vary within a pool of an element stage",
    fixed = TRUE
  )
  # A summary digest stores constant probabilities, and varying ones only
  # as a summary.
  frame$equal <- 1
  status <- function(mos, level) {
    s <- sampling_design() |>
      draw(n = 6, method = "pps_cps", mos = {{ mos }}) |>
      execute(frame, seed = 1, frame_digest = level)
    rows <- variance_estimators(s)
    rows$status[rows$estimator %in% generalized]
  }
  expect_identical(status(equal, "summary"), rep("supported", 2))
  expect_identical(status(size, "summary"), rep("unsupported", 2))
  expect_identical(status(size, "full"), rep("supported", 2))
})

test_that("an empty sample is unsupported in every row that names an export", {
  skip_if_not_installed("survey")
  frame <- ve_frame()
  design <- sampling_design() |>
    draw(frac = 0.0001, method = "bernoulli", on_empty = "silent")
  s <- execute(design, frame, seed = 1)
  expect_identical(nrow(s), 0L)
  report <- variance_estimators(s)
  named <- report$status != "not_applicable"
  expect_gt(sum(named), 10L)
  expect_identical(unique(report$status[named]), "unsupported")
  expect_identical(
    unique(report$class[named]),
    "samplyr_error_survey_empty_sample"
  )
  expect_identical(unique(report$determined_by[named]), "sample")
  # The design's own report is unchanged by what one sample drew.
  expect_false(
    "samplyr_error_survey_empty_sample" %in%
      variance_estimators(design)$class
  )
})

test_that("the report gives the zero row of an empty candidate unit in the registers", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  schools <- data.frame(school = 1:6, st = rep(c("a", "b"), each = 3))
  classes <- data.frame(school = rep(1:5, each = 2), class = 1:10)
  frames <- list(schools, classes)
  design_for <- function(on_empty) {
    sampling_design() |>
      add_stage() |>
      stratify_by(st) |>
      cluster_by(school) |>
      draw(n = 2) |>
      add_stage() |>
      cluster_by(class) |>
      draw(n = 1, on_empty = on_empty)
  }
  # A selected school with no class exports as a zero row, so no estimator
  # is rejected for it. The export says so under "warn".
  loud <- variance_estimators(design_for("warn"), frames)
  expect_match(
    loud$sample_risk[1],
    paste(
      "1 candidate unit has nothing to sample at stage 2, and a selected",
      "one is exported as a zero row, so estimates require `na.rm = TRUE`",
      "(samplyr_warning_export_empty_parent)"
    ),
    fixed = TRUE
  )
  quiet <- variance_estimators(design_for("silent"), frames)
  expect_false(any(grepl("zero row", quiet$sample_risk, fixed = TRUE)))
  expect_identical(quiet$status, loud$status)
  for (on_empty in c("warn", "silent")) {
    expect_identical(
      ve_check(on_empty, design_for(on_empty), frames, seeds = 1:6),
      character(0)
    )
  }
  # A sample that drew the empty school is not rejected for it, and exports.
  # Its three schools keep one class each, which the export warns about.
  sample <- suppressWarnings(
    execute(design_for("warn"), frames, seed = 3),
    classes = "samplyr_warning_empty_parent"
  )
  expect_false(is.null(vanished_primary_units(sample)))
  report <- variance_estimators(sample)
  expect_identical(report$status[1], "approximate")
  expect_identical(report$class[1], "samplyr_warning_lonely_psu")
  expect_identical(report$determined_by[1], "sample")
  # Of the three schools it selected, one has nothing at stage 2.
  expect_match(
    report$sample_risk[1],
    "1 candidate unit has nothing to sample at stage 2",
    fixed = TRUE
  )
  expect_true(
    "samplyr_warning_lonely_psu" %in%
      ve_outcome("linearization", sample, frames)$warnings
  )
  expect_s3_class(
    suppressWarnings(
      as_svydesign(sample),
      classes = c(
        "samplyr_warning_export_empty_parent",
        "samplyr_warning_lonely_psu"
      )
    ),
    "survey.design"
  )
})

test_that("an empty unit below a primary unit is reported with on_empty = \"silent\"", {
  schools <- data.frame(school = 1:6, st = rep(c("a", "b"), each = 3))
  classes <- data.frame(school = rep(1:6, each = 2), class = 1:12)
  # Class 1 has no pupil.
  pupils <- data.frame(class = rep(2:12, each = 3), pupil = 1:33)
  pupils$school <- classes$school[match(pupils$class, classes$class)]
  frames <- list(schools, classes, pupils)
  design_for <- function(on_empty) {
    sampling_design() |>
      add_stage() |>
      stratify_by(st) |>
      cluster_by(school) |>
      draw(n = 2) |>
      add_stage() |>
      cluster_by(class) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 2, on_empty = on_empty)
  }
  note <- paste(
    "1 candidate unit has nothing to sample at stage 3, and a selected one",
    "has no row, so survey computes the within-unit variance of its parent",
    "without it"
  )
  # The export warns of it under "warn" alone.
  loud <- variance_estimators(design_for("warn"), frames)
  expect_identical(
    loud$sample_risk[1],
    paste0(note, " (samplyr_warning_export_empty_parent)")
  )
  quiet <- variance_estimators(design_for("silent"), frames)
  expect_identical(quiet$sample_risk[1], note)
  expect_identical(quiet$status, loud$status)
})

test_that("registers missing a column get the error given by execute()", {
  schools <- data.frame(school = 1:6, st = rep(c("a", "b"), each = 3))
  classes <- data.frame(school = rep(1:6, each = 2), class = 1:12, sz = 1:12)
  pupils <- data.frame(class = 1:12, pupil = 1:12)
  pupils$school <- classes$school
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(school) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(class) |>
    draw(n = 2, method = "pps_brewer", mos = sz) |>
    add_stage() |>
    draw(n = 1)
  expect_no_error(variance_estimators(design, list(schools, classes, pupils)))

  no_school <- pupils[c("class", "pupil")]
  no_mos <- classes[c("school", "class")]
  for (frames in list(
    list(
      frames = list(schools, classes, no_school),
      class = "samplyr_error_frame_missing_ancestry"
    ),
    list(
      frames = list(schools, no_mos, pupils),
      class = "samplyr_error_frame_missing_vars"
    )
  )) {
    expect_error(execute(design, frames$frames, seed = 1), class = frames$class)
    expect_error(
      variance_estimators(design, frames$frames),
      class = frames$class
    )
  }

  # A single frame may cover the first stages only.
  first <- variance_estimators(design, schools)
  expect_identical(first, variance_estimators(design, list(schools)))
  expect_identical(nrow(first), nrow(variance_estimators(design)))
})

ve_check_twophase <- function(label, design1, design2, frame, seeds = 1:2) {
  phase1 <- suppressMessages(
    execute(design1, frame, seed = 11),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_singleton_pool"
    )
  )
  report <- variance_estimators(design2, phase1)
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  for (seed in seeds) {
    sample <- suppressMessages(
      execute(design2, phase1, seed = seed),
      classes = "samplyr_message_singleton_pool"
    )
    # A subsample within phase 1's final pools exports as phase 1's design.
    composed <- samplyr:::composed_subsample(sample)
    for (i in seq_along(keys)) {
      if (keys[i] == "random_groups" || report$status[i] == "not_applicable") {
        next
      }
      # Its stage-1 matrix is the phase-1 sample's.
      outcome <- if (is.null(composed)) {
        ve_outcome(keys[i], sample, NULL, twophase = TRUE)
      } else {
        ve_outcome(keys[i], sample, frame, joint_source = phase1)
      }
      why <- ve_disagreement(report[i, ], outcome)
      if (!is_null(why)) {
        problems <- c(
          problems,
          paste0(label, " seed ", seed, " ", keys[i], ": ", why)
        )
      }
    }
  }
  problems
}

## Each phase's record determines whether its exact joint probabilities are
## kept. The report used neither, and called the generalized replicates
## supported where the export rejected a summarized phase.
test_that("the report of a two-phase sample agrees with its exports at every digest level", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(id = 1:80, size = 1:80, y = sin(1:80)^2)
  srs <- function(n) sampling_design() |> draw(n = n)
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  checked <- character(0)
  for (method in c("pps_cps", "pps_sampford")) {
    pps <- function(n) {
      sampling_design() |> draw(n = n, method = method, mos = size)
    }
    for (phase in 1:2) {
      for (level in c("summary", "full")) {
        design1 <- if (phase == 1) pps(40) else srs(40)
        design2 <- if (phase == 2) pps(16) else srs(16)
        s1 <- execute(
          design1,
          frame,
          seed = 4,
          frame_digest = if (phase == 1) level else "full"
        )
        s2 <- execute(
          design2,
          s1,
          seed = 6,
          frame_digest = if (phase == 2) level else "full"
        )
        reports <- list(
          sample = variance_estimators(s2),
          design = variance_estimators(design2, s1)
        )
        for (from in names(reports)) {
          report <- reports[[from]]
          for (i in seq_along(keys)) {
            if (
              report$status[i] == "not_applicable" ||
                keys[i] %in% c("joint", "random_groups")
            ) {
              next
            }
            why <- ve_disagreement(
              report[i, ],
              ve_outcome(keys[i], s2, NULL, twophase = TRUE)
            )
            if (!is_null(why)) {
              problems <- c(
                problems,
                paste(method, phase, level, from, keys[i], why)
              )
            }
          }
          label <- paste(method, phase, level, from)
          generalized <- report$status[keys %in% c("gen_boot", "fay_gen_rep")]
          # A summarized phase 1 is rejected from either report, and a
          # summarized phase 2 from its sample only.
          refused <- level == "summary" && (phase == 1 || from == "sample")
          expect_identical(
            generalized,
            rep(if (refused) "unsupported" else "supported", 2),
            info = label
          )
          checked <- c(checked, label)
        }
      }
    }
  }
  expect_identical(problems, character(0))
  expect_length(unique(checked), 16L)
})

## A Brewer, SPS or Pareto phase 2 reads its pairs from the record as cps
## and Sampford do. The report checked the record for those two only.
test_that("a second phase of the joint kind is unsupported with a summarized digest", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(id = 1:80, size = 1:80, y = sin(1:80)^2)
  s1 <- execute(
    sampling_design() |> draw(n = 40),
    frame,
    seed = 4,
    frame_digest = "full"
  )
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  generalized <- keys %in% c("gen_boot", "fay_gen_rep")
  problems <- character(0)
  for (method in c("pps_brewer", "pps_sps", "pps_pareto")) {
    design2 <- sampling_design() |> draw(n = 16, method = method, mos = size)
    for (level in c("summary", "full")) {
      s2 <- execute(design2, s1, seed = 6, frame_digest = level)
      reports <- list(
        sample = variance_estimators(s2),
        design = variance_estimators(design2, s1)
      )
      for (from in names(reports)) {
        report <- reports[[from]]
        for (i in which(generalized)) {
          why <- ve_disagreement(
            report[i, ],
            ve_outcome(keys[i], s2, NULL, twophase = TRUE)
          )
          if (!is_null(why)) {
            problems <- c(problems, paste(method, level, from, keys[i], why))
          }
        }
        refused <- level == "summary" && from == "sample"
        expect_identical(
          report$status[generalized],
          rep(if (refused) "unsupported" else "approximate", 2L),
          info = paste(method, level, from)
        )
        if (refused) {
          expect_identical(
            report$class[generalized],
            rep("samplyr_error_variance_joint_unavailable", 2L)
          )
        }
      }
    }
  }
  expect_identical(problems, character(0))
})

## Phase 1 of a two-phase export uses the forms of a single phase. The
## report kept only its rejections, so an approximation there went unsaid.
test_that("a two-phase report includes the approximations of the first phase", {
  skip_if_slow()
  skip_if_not_installed("survey")
  sondage::register_method(
    "ve_spat",
    "balanced",
    sample_fn = function(pik, spread = NULL, ...) {
      order(spread[, 1])[seq_len(round(sum(pik)))]
    },
    supports_aux = FALSE,
    supports_spread = TRUE,
    variance_family = "spatial",
    probabilities = "exact"
  )
  withr::defer(sondage::unregister_method("ve_spat"))
  frame <- data.frame(
    id = 1:80,
    x = (1:80 %% 9) / 9,
    z = (1:80 %% 7) / 7,
    size = 5 + 1:80 %% 6,
    y = 1:80
  )
  generalized <- c(
    'as_svrepdesign(x, type = "gen_boot")',
    'as_svrepdesign(x, type = "fay_gen_rep")'
  )
  phase1 <- list(
    scps = list(
      sampling_design() |>
        draw(n = 40, method = "scps", mos = size, spread = c(x, z)),
      "local mean"
    ),
    registered = list(
      sampling_design() |>
        draw(n = 40, method = "balanced_ve_spat", spread = c(x, z)),
      "local mean"
    ),
    brewer = list(
      sampling_design() |> draw(n = 40, method = "pps_brewer", mos = size),
      "Brewer's approximation"
    )
  )
  for (case in names(phase1)) {
    s1 <- execute(phase1[[case]][[1]], frame, seed = 1)
    s2 <- execute(sampling_design() |> draw(n = 16), s1, seed = 2)
    for (report in list(
      variance_estimators(s2),
      variance_estimators(sampling_design() |> draw(n = 16), s1)
    )) {
      rows <- match(generalized, report$call)
      expect_identical(report$status[rows], rep("approximate", 2L), info = case)
      for (i in rows) {
        expect_true(
          any(grepl(phase1[[case]][[2]], unlist(report$note[i]), fixed = TRUE)),
          info = case
        )
      }
    }
    # The export builds phase 1 with that form.
    expect_s3_class(
      as_svrepdesign(s2, type = "fay_gen_rep"),
      "svyrep.design"
    )
  }
})

## In a second phase of elements across the clusters of phase 1, the stage-1
## term is not on the pair form. The sum is projected on most samples, far
## above the design's variance. The report called it supported.
test_that("elements sampled across first-phase clusters make the form approximate", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:240,
    psu = rep(1:24, each = 10),
    y = rep(10 * sin(1:24), each = 10) + (1:240) %% 7
  )
  srs <- function(n) sampling_design() |> draw(n = n)
  two_stage <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 4)
  cases <- list(
    one_stage = list(
      sampling_design() |> cluster_by(psu) |> draw(n = 8),
      srs(20),
      "approximate"
    ),
    two_stage = list(two_stage, srs(12), "approximate"),
    within = list(
      two_stage,
      sampling_design() |> stratify_by(psu) |> draw(n = 2),
      "supported"
    ),
    whole_units = list(
      sampling_design() |> cluster_by(psu) |> draw(n = 8),
      sampling_design() |> cluster_by(psu) |> draw(n = 4),
      "supported"
    ),
    elements = list(srs(80), srs(20), "supported")
  )
  call <- 'as_svrepdesign(x, type = "fay_gen_rep")'
  projected <- 0L
  for (case in names(cases)) {
    s1 <- execute(cases[[case]][[1]], frame, seed = 1)
    s2 <- execute(cases[[case]][[2]], s1, seed = 2)
    for (report in list(
      variance_estimators(s2),
      variance_estimators(cases[[case]][[2]], s1)
    )) {
      expect_identical(
        report$status[report$call == call],
        cases[[case]][[3]],
        info = case
      )
    }
    if (cases[[case]][[3]] == "approximate") {
      # The export projects the indefinite sum on these samples.
      expect_error(
        as_svrepdesign(
          s2,
          type = "fay_gen_rep",
          variance_options = list(psd = "no_projection")
        ),
        class = "samplyr_error_variance_indefinite"
      )
      projected <- projected + 1L
    }
  }
  expect_identical(projected, 2L)
})

test_that("every two-phase row agrees with what its export raises", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_frame()
  clusters <- sampling_design() |> cluster_by(cluster) |> draw(n = 8)
  # Phase 1 is drawn on clusters, so phase 2 declares the row-level unit.
  cases <- list(
    within = list(
      clusters,
      sampling_design() |> stratify_by(cluster) |> cluster_by(id) |> draw(n = 2)
    ),
    across = list(
      clusters,
      sampling_design() |> cluster_by(id) |> draw(n = 10)
    ),
    pps_phase1 = list(
      sampling_design() |>
        cluster_by(cluster) |>
        draw(n = 8, method = "pps_brewer", mos = mos),
      sampling_design() |> stratify_by(cluster) |> cluster_by(id) |> draw(n = 2)
    ),
    no_bridge = list(
      sampling_design() |> draw(n = 40),
      sampling_design() |> draw(n = 10)
    ),
    unit_bridge = list(
      sampling_design() |> cluster_by(id) |> draw(n = 40),
      sampling_design() |> draw(n = 10)
    ),
    sampford = list(
      clusters,
      sampling_design() |>
        stratify_by(stratum) |>
        cluster_by(id) |>
        draw(n = 3, method = "pps_sampford", mos = x)
    ),
    brewer = list(
      clusters,
      sampling_design() |>
        cluster_by(id) |>
        draw(n = 6, method = "pps_brewer", mos = x)
    ),
    pps_systematic = list(
      clusters,
      sampling_design() |>
        cluster_by(id) |>
        draw(n = 6, method = "pps_systematic", mos = x)
    ),
    poisson = list(
      clusters,
      sampling_design() |>
        cluster_by(id) |>
        draw(frac = 0.3, method = "bernoulli")
    ),
    systematic_one_phase1 = list(
      sampling_design() |>
        stratify_by(stratum) |>
        cluster_by(cluster) |>
        draw(n = 1, method = "systematic"),
      sampling_design() |> stratify_by(cluster) |> cluster_by(id) |> draw(n = 2)
    ),
    systematic_one_phase2 = list(
      clusters,
      sampling_design() |>
        stratify_by(cluster) |>
        cluster_by(id) |>
        draw(n = 1, method = "systematic")
    ),
    # Phase 1 declares its rows, and phase 2 clusters above them.
    whole_units = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8) |>
        add_stage() |>
        cluster_by(id) |>
        draw(n = 3),
      sampling_design() |> cluster_by(cluster) |> draw(n = 4)
    ),
    units_then_rows = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8) |>
        add_stage() |>
        cluster_by(id) |>
        draw(n = 3),
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 4) |>
        add_stage() |>
        cluster_by(id) |>
        draw(n = 2)
    ),
    # Exported as phase 1's design, each hit being a final pool.
    within_hits = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8, method = "pps_multinomial", mos = mos) |>
        add_stage() |>
        draw(n = 3),
      sampling_design() |>
        stratify_by(cluster, .phase1_draw_1) |>
        draw(n = 2)
    ),
    systematic_phase1 = list(
      sampling_design() |>
        cluster_by(cluster) |>
        draw(n = 8, method = "systematic"),
      sampling_design() |> stratify_by(cluster) |> cluster_by(id) |> draw(n = 2)
    ),
    two_stage_phase2 = list(
      clusters,
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 4) |>
        add_stage() |>
        cluster_by(id) |>
        draw(n = 2)
    ),
    wr_phase1 = list(
      sampling_design() |> cluster_by(cluster) |> draw(n = 8, method = "srswr"),
      sampling_design() |> cluster_by(id) |> draw(n = 10)
    ),
    scps_phase1 = list(
      sampling_design() |>
        draw(n = 40, method = "scps", mos = mos, spread = c(lon, lat)),
      sampling_design() |> draw(n = 10)
    ),
    lpm2_phase2 = list(
      sampling_design() |> draw(n = 40),
      sampling_design() |> draw(n = 10, method = "lpm2", spread = c(lon, lat))
    ),
    # A subsample within each final-stage pool exports as phase 1's design.
    within_pools = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8, method = "pps_brewer", mos = mos) |>
        add_stage() |>
        draw(n = 4),
      sampling_design() |> stratify_by(cluster) |> draw(n = 2)
    )
  )
  problems <- unlist(Map(
    function(label, case) {
      ve_check_twophase(label, case[[1]], case[[2]], frame)
    },
    names(cases),
    cases
  ))
  expect_identical(problems, character(0))
})

test_that("a drawn phase 2 determines the one-unit status of the generalized replicates", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  phase1 <- execute(
    sampling_design() |> cluster_by(id) |> draw(n = 20),
    data.frame(id = 1:40, y = 1:40),
    seed = 3
  )
  # Pools of 1 to 5 units, the pool of one selected in full.
  phase1$g <- rep(1:6, times = c(1, 2, 3, 4, 5, 5))
  draw2 <- function(n) {
    execute(
      sampling_design() |>
        stratify_by(g) |>
        cluster_by(id) |>
        draw(n = stats::setNames(n, 1:6)),
      phase1,
      seed = 4
    )
  }
  one <- draw2(rep(1, 6))
  two <- draw2(c(1, 2, 2, 2, 2, 2))
  checked <- character()
  for (type in c("gen_boot", "fay_gen_rep")) {
    rows <- variance_estimators(one)
    row <- rows[
      rows$call == paste0("as_svrepdesign(x, type = \"", type, "\")"),
    ]
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, "samplyr_error_variance_singleton")
    expect_match(row$note, "^5 second-phase strata")
    expect_error(
      as_svrepdesign(one, type = type),
      class = "samplyr_error_variance_singleton"
    )
    rows <- variance_estimators(two)
    row <- rows[
      rows$call == paste0("as_svrepdesign(x, type = \"", type, "\")"),
    ]
    expect_false(grepl("variance_singleton", paste(row$class, row$sample_risk)))
    expect_no_error(as_svrepdesign(two, type = type))
    checked <- c(checked, type)
  }
  expect_setequal(checked, c("gen_boot", "fay_gen_rep"))
})

test_that("the random-groups row follows the replicated execution", {
  skip_if_not_installed("survey")
  frame <- ve_frame()
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 3, method = "pps_brewer", mos = mos)
  report <- variance_estimators(design, frame)
  expect_identical(report$status[11], "supported")
  replicated <- execute(design, frame, seed = 1, reps = 3)
  expect_s3_class(
    as_svrepdesign(replicated, type = "random_groups"),
    "svyrep.design"
  )

  phase1 <- execute(
    sampling_design() |> cluster_by(cluster) |> draw(n = 8),
    frame,
    seed = 2
  )
  phase2 <- sampling_design() |> stratify_by(cluster) |> draw(n = 2)
  report <- variance_estimators(phase2, phase1)
  expect_identical(report$class[11], "samplyr_error_random_groups_shared")
  expect_error(
    as_svrepdesign(
      execute(phase2, phase1, seed = 3, reps = 3),
      type = "random_groups"
    ),
    class = "samplyr_error_random_groups_shared"
  )
})

## The report itself

test_that("each design of the corpus has the statuses implied by its methods", {
  skip_if_slow()
  frame <- ve_frame()
  designs <- ve_designs()
  short <- function(status) {
    c(
      supported = "S",
      approximate = "A",
      unsupported = "U",
      not_applicable = "-"
    )[status]
  }
  got <- vapply(
    designs,
    function(design) {
      paste(short(variance_estimators(design, frame)$status), collapse = "")
    },
    ""
  )
  # Columns: linearization, joint, JK1, JKn, BRR, Fay, bootstrap,
  # subbootstrap, mrbbootstrap, rwyb, random groups, gen_boot, fay_gen_rep.
  expect_identical(
    got,
    c(
      srs = "S-SUUUSASSSSS",
      stratified = "S-USAASASSSSS",
      two_per_stratum = "S-USAAAASSSSS",
      two_stage = "S-UAUUAASSSSS",
      one_per_psu = "A-UAUUAAUUSUU",
      # The rescaled bootstrap reads a PPS first stage with replacement, and
      # the multistage one has no single fraction to read in its strata.
      brewer = "AAUAAAAAUASAA",
      brewer_two_stage = "AUUAAAAAUASAA",
      sampford_clusters = "AUUAAAAAUASSS",
      pps_systematic = "AAUAAAAAUASAA",
      systematic = "A-AUUUAAAASAA",
      # A census adds no variance, and BRR, Fay and the rescaled bootstrap
      # keep its rows at their full weight.
      systematic_census = "S-UUSSSSSSSSS",
      bernoulli = "S-UUUUUUUSSSS",
      pps_poisson = "SSUUUUUUUSSSS",
      poisson_clusters = "U-UUUUUUUSSSS",
      later_poisson = "U-UUUUUUUSSSS",
      srswr = "S-SUUUSSSSSSS",
      multinomial_two_stage = "S-SUUUSSSSSSS",
      # Every replicate type reads minimum replacement as with replacement.
      chromy = "A-AUUUAAAUSAA",
      # One random start: no replicate type reproduces it.
      systematic_mr = "A-AUUUAAAUSAA",
      systematic_mr_two_stage = "A-UAAAAAAUSAA",
      cube = "AAUAAAAASUSAA",
      # The generalized replicates use the local mean form.
      lpm2 = "U-UUUUUAAUSAA",
      scps = "UUUUUUUAUUSAA",
      singleton_stratum = "A-UUUUUUUUSUU",
      sps = "AAUAAAAAUUSAA",
      certainty = "AUUUUUUUUUSUU",
      # A draw of one per pool is rejected or approximated as its non-systematic
      # counterpart is, for its lonely strata.
      systematic_one = "A-UUUUUUUUSUU",
      pps_systematic_one = "AUUUUUUUUUSUU",
      systematic_mr_one = "A-UUUUUUUUSUU",
      systematic_one_per_psu = "A-UAUUAAUUSUU",
      systematic_certain_plus_one = "AUUUUUUUUUSUU",
      # A certainty unit selected once is a take-all stratum of the stage.
      multinomial_certainty = "S-USUUASSSSSS",
      # The frame of its certain PSU shows an odd first-stage sample size that
      # BRR and Fay cannot pair.
      chromy_certainty_two_stage = "A-UAUUAAUUSAA",
      systematic_mr_certainty = "A-UAUUAAAUSAA",
      census = "S-SUUUSSSSSSS",
      # survey's JKn stops on a stratified census.
      stratified_census = "S-UUSSSSSSSSS",
      stratified_census_clusters = "S-UUSSSSSSSSS",
      # A first stage selected in full above a later stage is a set of certainty
      # units, which stratifies it for JK1.
      census_two_stage = "S-USSSSSSSSSS",
      census_then_srs = "S-USSSSSSSSSS",
      stratum_taken_whole = "S-USAAAASSSSS",
      pps_census = "AAUSSSSSSASAA",
      # Stage 2 inside a certainty PSU is read as drawn with replacement when
      # a stage below samples or stage 2 is PPS.
      census_then_two_stages = "S-UAAAAASSSSS",
      census_then_pps = "A-UAAAAAUASAA",
      certainty_then_pps = "AUUAAAAAUASAA",
      one_per_stratum = "A-UUUUUUUUSUU",
      # One unit outside certainty in a stratum gives a matrix no variance.
      certainty_one_below = "AUUUUUUUUUSUU"
    )
  )
})

test_that("the report has one row per estimator and fixed columns", {
  report <- variance_estimators(sampling_design() |> draw(n = 5))
  expect_named(
    report,
    c(
      "estimator",
      "call",
      "status",
      "determined_by",
      "phase",
      "stage",
      "class",
      "note",
      "sample_risk"
    )
  )
  expect_identical(
    report$call[c(1, 3, 10)],
    c(
      "as_svydesign(x)",
      "as_svrepdesign(x, type = \"JK1\")",
      "as_svrepdesign(x, type = \"rwyb\")"
    )
  )
  expect_type(report$stage, "integer")
  expect_type(report$phase, "integer")
})

test_that("a frame determines what the design alone does not", {
  frame <- ve_frame()
  design <- ve_designs()$singleton_stratum
  alone <- variance_estimators(design)
  resolved <- variance_estimators(design, frame)
  expect_identical(alone$status[1], "supported")
  expect_match(alone$sample_risk[1], "samplyr_warning_lonely_psu", fixed = TRUE)
  expect_identical(resolved$status[1], "approximate")
  expect_identical(resolved$determined_by[1], "frame")
  expect_identical(resolved$class[1], "samplyr_warning_lonely_psu")
  expect_match(
    resolved$note[1],
    "At stage 1, 1 stratum has a single unit",
    fixed = TRUE
  )
  withr::local_options(survey.lonely.psu = "adjust")
  expect_identical(variance_estimators(design, frame)$status[1], "supported")
})

test_that("the JKn row follows survey.lonely.psu on a stratum of one unit", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea = 1:16, h = rep(c("B", "C"), each = 8L))
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:80, y = 1:80)
  lone_stratum <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(B = 1, C = 4)) |>
    add_stage() |>
    draw(n = 3) |>
    execute(list(frame, listing), seed = 12)
  # A PSU taken with certainty keeps one stage-two unit.
  frame2 <- data.frame(ea = 1:9, size = c(60, rep(5, 8)))
  listing2 <- data.frame(ea = rep(frame2$ea, each = 5L), hh = 1:45, y = 1:45)
  lone_unit <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_brewer", mos = size, certainty_size = 50) |>
    add_stage() |>
    draw(n = 1) |>
    execute(list(frame2, listing2), seed = 3)
  samples <- list(stratum = lone_stratum, unit = lone_unit)
  policies <- c("fail", "adjust", "average", "remove", "certainty")
  for (case in names(samples)) {
    s <- samples[[case]]
    for (policy in policies) {
      withr::local_options(survey.lonely.psu = policy)
      report <- suppressWarnings(variance_estimators(s))
      row <- report[report$estimator == "Stratified jackknife (JKn)", ]
      exported <- tryCatch(
        {
          suppressWarnings(as_svrepdesign(s, type = "JKn"))
          TRUE
        },
        samplyr_error_svrep_conversion_failed = function(e) FALSE
      )
      label <- paste(case, policy)
      expect_identical(exported, policy != "fail", info = label)
      expect_identical(row$status == "unsupported", !exported, info = label)
      sub <- report$status[report$estimator == "Rescaled bootstrap"]
      expect_identical(sub, "unsupported", info = label)
    }
  }
})

test_that("for a sample without a digest, the report names the first-stage warning of the export", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea = 1:24, h = rep(c("A", "B", "C"), each = 8L))
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:120)
  layout <- function(n) {
    sampling_design() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 3)
  }
  # A stratum selected in full, by Inf or by its size, against a stage scaled by
  # its correction.
  designs <- list(
    census_inf = layout(c(A = Inf, B = 4, C = 4)),
    census_size = layout(c(A = 8, B = 4, C = 4)),
    fpc_scaled = layout(4)
  )
  expected <- c(
    census_inf = "samplyr_warning_replicate_wr_first_stage",
    census_size = "samplyr_warning_replicate_wr_first_stage",
    fpc_scaled = "samplyr_warning_replicate_first_stage_fpc"
  )
  for (case in names(designs)) {
    for (digest in c("none", "summary")) {
      s <- execute(
        designs[[case]],
        list(frame, listing),
        seed = 5,
        frame_digest = digest
      )
      report <- variance_estimators(s)
      for (type in c("JKn", "bootstrap")) {
        estimator <- c(
          JKn = "Stratified jackknife (JKn)",
          bootstrap = "Bootstrap"
        )
        row <- report[report$estimator == estimator[[type]], ]
        warned <- character()
        withCallingHandlers(
          as_svrepdesign(s, type = type, replicates = replicates_for(type, 20)),
          samplyr_warning = function(w) {
            warned <<- c(warned, class(w)[1])
            invokeRestart("muffleWarning")
          },
          warning = function(w) invokeRestart("muffleWarning")
        )
        label <- paste(case, digest, type)
        classes <- strsplit(row$class, ", ", fixed = TRUE)[[1]]
        # Without a digest, the scale of the bootstrap is reported as a risk.
        scale <- if (type == "bootstrap") "samplyr_warning_bootstrap_scale"
        expect_setequal(warned, c(expected[[case]], scale))
        expect_setequal(
          classes,
          c(expected[[case]], if (digest == "summary") scale)
        )
        if (type == "bootstrap" && digest == "none") {
          expect_match(row$sample_risk, scale, fixed = TRUE, info = label)
        }
      }
    }
  }
})

test_that("a primary unit empty below counts in the pools selected in full", {
  skip_if_not_installed("survey")
  # Stratum A has one EA, selected in full. With an empty listing, a selected
  # EA has no rows, and the export uses its zero row.
  frame <- data.frame(ea = 1:17, h = c("A", rep(c("B", "C"), each = 8L)))
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85)
  design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    draw(n = 3, on_empty = "silent")
  listings <- list(
    empty_certainty = subset(listing, ea != 1L),
    empty_drawn = subset(listing, ea == 1L),
    complete = listing
  )
  estimator <- c(JKn = "Stratified jackknife (JKn)", bootstrap = "Bootstrap")
  wr <- "samplyr_warning_replicate_wr_first_stage"
  for (layout in names(listings)) {
    for (digest in c("none", "summary")) {
      s <- suppressWarnings(execute(
        design,
        list(frame, listings[[layout]]),
        seed = 12,
        frame_digest = digest
      ))
      report <- variance_estimators(s)
      for (type in names(estimator)) {
        label <- paste(layout, digest, type)
        row <- report[report$estimator == estimator[[type]], ]
        warned <- character()
        withCallingHandlers(
          as_svrepdesign(s, type = type, replicates = replicates_for(type, 20)),
          samplyr_warning = function(w) {
            warned <<- c(warned, class(w)[1])
            invokeRestart("muffleWarning")
          },
          warning = function(w) invokeRestart("muffleWarning")
        )
        # Strata of 4, 4 and 3 units give the bootstrap another scale. An empty
        # EA of A leaves two strata of 4 units, which it scales correctly.
        scale <- if (type == "bootstrap" && layout != "empty_certainty") {
          "samplyr_warning_bootstrap_scale"
        }
        expect_setequal(warned, c(wr, scale))
        expect_identical(row$status, "approximate", info = label)
        expect_setequal(
          strsplit(row$class, ", ", fixed = TRUE)[[1]],
          c(wr, if (digest == "summary") scale)
        )
        # The pool selected in full determines the row, and the sample shows it.
        expect_identical(row$determined_by, "sample", info = label)
      }
    }
  }
  # A frame determines the warning. With a design alone, it depends on the
  # frame, which may show B and C selected in full too.
  by_frame <- variance_estimators(design, frame = list(frame, listing))
  by_design <- variance_estimators(design)
  for (type in names(estimator)) {
    row <- by_frame[by_frame$estimator == estimator[[type]], ]
    expect_setequal(
      strsplit(row$class, ", ", fixed = TRUE)[[1]],
      c(wr, if (type == "bootstrap") "samplyr_warning_bootstrap_scale")
    )
    expect_identical(row$determined_by, "frame")
    row <- by_design[by_design$estimator == estimator[[type]], ]
    expect_identical(row$class, NA_character_)
    expect_match(row$sample_risk, wr, fixed = TRUE)
  }
})

test_that("an empty primary unit counts in its collapsed variance stratum", {
  skip_if_not_installed("survey")
  # B and C share a variance stratum, A keeps its own. Read in collapsed strata,
  # the first stage is with replacement already, so the export does not warn.
  frame <- data.frame(
    ea = 1:17,
    h = c("A", rep(c("B", "C"), each = 8L)),
    v = c("A", rep("BC", 16L))
  )
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85)
  design <- sampling_design() |>
    stratify_by(h, variance_strata = v) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    draw(n = 3, on_empty = "silent")
  listings <- list(
    empty_certainty = subset(listing, ea != 1L),
    empty_drawn = subset(listing, ea == 1L)
  )
  for (layout in names(listings)) {
    for (digest in c("none", "summary")) {
      s <- suppressWarnings(execute(
        design,
        list(frame, listings[[layout]]),
        seed = 12,
        frame_digest = digest
      ))
      report <- variance_estimators(s)
      for (type in c("JKn", "bootstrap", "subbootstrap")) {
        label <- paste(layout, digest, type)
        row <- report[report$estimator == ve_labels[[type]], ]
        outcome <- ve_outcome(type, s, NULL)
        # The households of A are a stratum of 3 units, BC one of 8 EAs.
        scale <- if (type == "bootstrap" && layout == "empty_drawn") {
          "samplyr_warning_bootstrap_scale"
        }
        expect_identical(outcome$warnings, scale %||% character(0))
        # The collapsed strata are an approximation the export does not warn of.
        expect_identical(row$status, "approximate", info = label)
        expect_identical(row$class, NA_character_, info = label)
        # The empty EAs have no variance stratum in the sample, so the report
        # gives the scale as a risk.
        if (!is_null(scale)) {
          expect_match(row$sample_risk, scale, fixed = TRUE, info = label)
        }
      }
    }
  }
})

test_that("a later stage that is empty in every selected unit adds no variance", {
  skip_if_not_installed("survey")
  # Every selected EA has an empty listing, so with the export's zero rows,
  # stage 2 is a census and no correction scales it.
  frame <- data.frame(ea = 1:16, h = rep(c("B", "C"), each = 8L))
  listing <- data.frame(ea = rep(frame$ea, each = 6L), hh = 1:96)
  listing$block <- (listing$hh - 1L) %/% 3L
  designs <- list(
    unstratified = sampling_design() |>
      cluster_by(ea) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 3, on_empty = "silent"),
    stratified = sampling_design() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 3, on_empty = "silent")
  )
  fpc <- "samplyr_warning_replicate_first_stage_fpc"
  for (name in names(designs)) {
    selected <- execute(designs[[name]], frame, stages = 1, seed = 12)$ea
    layouts <- list(
      all_empty = subset(listing, !ea %in% selected),
      one_kept = subset(listing, !ea %in% selected[-1])
    )
    for (layout in names(layouts)) {
      for (digest in c("none", "summary")) {
        s <- suppressWarnings(execute(
          designs[[name]],
          list(frame, layouts[[layout]]),
          seed = 12,
          frame_digest = digest
        ))
        report <- variance_estimators(s)
        types <- if (name == "unstratified") "JK1" else "JKn"
        for (type in c(types, "bootstrap")) {
          label <- paste(name, layout, digest, type)
          row <- report[report$estimator == ve_labels[[type]], ]
          outcome <- withr::with_seed(1, ve_outcome(type, s, NULL))
          expect_identical(outcome$error, NA_character_, info = label)
          stated <- fpc %in% ve_allowed(row)
          expect_identical(stated, layout == "one_kept", info = label)
          expect_identical(fpc %in% outcome$warnings, stated, info = label)
        }
      }
    }
  }
  # A stage 2 that still samples keeps the warning when stage 3 is empty.
  three <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2, on_empty = "silent")
  s <- suppressWarnings(execute(
    three,
    list(frame, listing, listing[0, ]),
    seed = 12
  ))
  expect_identical(nrow(s), 0L)
  row <- variance_estimators(s)
  row <- row[row$estimator == "Bootstrap", ]
  expect_identical(row$class, fpc)
  outcome <- withr::with_seed(1, ve_outcome("bootstrap", s, NULL))
  expect_true(fpc %in% outcome$warnings)
})

test_that("a stratum declared for selection in full sets the first-stage advice", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea = 1:17, h = c("A", rep(c("B", "C"), each = 8L)))
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85)
  layout <- function(n) {
    sampling_design() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 3)
  }
  wr <- "samplyr_warning_replicate_wr_first_stage"
  fpc <- "samplyr_warning_replicate_first_stage_fpc"
  # A is selected in full, so the jackknife and the bootstrap rebuild the first
  # stage and read B and C as drawn with replacement when they sample.
  mixed <- layout(c(A = Inf, B = 4, C = 4))
  # Every declared pool is selected in full: no first-stage warning applies.
  whole <- layout(c(A = Inf, B = Inf, C = Inf))
  for (type in c("JKn", "bootstrap")) {
    # B and C may select their pools in full too, which only the frame shows.
    row <- variance_estimators(mixed)
    row <- row[row$estimator == ve_labels[[type]], ]
    expect_identical(row$status, "supported", info = type)
    expect_match(row$sample_risk, wr, fixed = TRUE, info = type)
    expect_false(fpc %in% ve_allowed(row), info = type)
    row <- variance_estimators(whole)
    row <- row[row$estimator == ve_labels[[type]], ]
    expect_false(wr %in% ve_allowed(row), info = type)
    expect_false(fpc %in% ve_allowed(row), info = type)
  }
  # The frame determines the rest: B and C of four EAs each are selected in full
  # too.
  frames <- list(
    sampled = frame,
    whole = subset(frame, ea %in% c(1L, 2:5, 10:13))
  )
  for (name in names(frames)) {
    hh <- subset(listing, ea %in% frames[[name]]$ea)
    report <- variance_estimators(mixed, frame = list(frames[[name]], hh))
    s <- execute(mixed, list(frames[[name]], hh), seed = 12)
    for (type in c("JKn", "bootstrap")) {
      label <- paste(name, type)
      row <- report[report$estimator == ve_labels[[type]], ]
      outcome <- withr::with_seed(1, ve_outcome(type, s, NULL))
      expect_identical(
        wr %in% outcome$warnings,
        name == "sampled",
        info = label
      )
      expect_null(ve_disagreement(row, outcome), info = label)
    }
  }
  s <- execute(whole, list(frame, listing), seed = 12)
  outcome <- withr::with_seed(1, ve_outcome("bootstrap", s, NULL))
  expect_false(any(c(wr, fpc) %in% outcome$warnings))
  # Stage 2 inside the EA selected in full is a risk when a stage below samples.
  three <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  row <- variance_estimators(three)
  row <- row[row$estimator == "Bootstrap", ]
  expect_match(
    row$sample_risk,
    "samplyr_warning_replicate_certainty_stage_wr",
    fixed = TRUE
  )
})

test_that("for a sample without a digest, stage 2 treated as drawn with replacement is a risk", {
  skip_if_not_installed("survey")
  # Stage 2 inside the EA of stratum A, selected in full, keeps no correction,
  # since stage 3 samples inside its units.
  frame <- data.frame(ea = 1:17, h = c("A", rep(c("B", "C"), each = 8L)))
  listing <- data.frame(ea = rep(frame$ea, each = 6L), hh = 1:102)
  listing$block <- (listing$hh - 1L) %/% 2L
  design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  certainty_wr <- "samplyr_warning_replicate_certainty_stage_wr"
  for (digest in c("none", "summary")) {
    s <- execute(
      design,
      list(frame, listing, listing),
      seed = 1,
      frame_digest = digest
    )
    report <- variance_estimators(s)
    for (type in c("JKn", "bootstrap", "BRR")) {
      label <- paste(digest, type)
      row <- report[report$estimator == ve_labels[[type]], ]
      outcome <- ve_outcome(type, s, NULL)
      expect_true(certainty_wr %in% outcome$warnings, info = label)
      expect_true(certainty_wr %in% ve_allowed(row), info = label)
      expect_null(ve_disagreement(row, outcome), info = label)
    }
  }
})

test_that("a later-phase sample is assessed with its earlier phase", {
  frame <- ve_frame()
  phase1 <- execute(
    sampling_design() |> cluster_by(cluster) |> draw(n = 8),
    frame,
    seed = 1
  )
  design2 <- sampling_design() |> cluster_by(id) |> draw(n = 10)
  phase2 <- execute(design2, phase1, seed = 2)
  from_sample <- variance_estimators(phase2)
  from_design <- variance_estimators(design2, phase1)
  # An SRS phase 2 requires no joint probabilities from the digest.
  expect_false(any(grepl(
    "variance_joint_unavailable",
    from_design$sample_risk,
    fixed = TRUE
  )))
  # The record of the sample determines the risk of the design report for
  # the strata of phase 2, and nothing else differs.
  single_risk <- paste(
    " The export stops with an error on a second-phase stratum with one",
    "sampled unit (samplyr_error_variance_singleton)."
  )
  expect_identical(
    from_sample$sample_risk,
    sub(single_risk, "", from_design$sample_risk, fixed = TRUE)
  )
  expect_true(any(grepl(single_risk, from_design$sample_risk, fixed = TRUE)))
  from_sample$sample_risk <- NULL
  from_design$sample_risk <- NULL
  # A phase 2 drawn once is no replicated execution, which only it shows.
  other <- from_sample$estimator != "Random groups"
  expect_identical(from_sample[other, ], from_design[other, ])
  expect_identical(
    from_sample$class[!other],
    "samplyr_error_random_groups_input"
  )
  expect_identical(
    variance_estimators(phase2)$class[3],
    "samplyr_error_svrep_twophase_unsupported"
  )

  phase3 <- execute(sampling_design() |> draw(n = 4), phase2, seed = 3)
  report <- variance_estimators(sampling_design() |> draw(n = 2), phase3)
  expect_identical(
    unique(report$class),
    "samplyr_error_survey_multiphase_unsupported"
  )
})

test_that("a second phase given as a design has the digest risk of its stage only", {
  frame <- data.frame(
    psu = rep(1:40, each = 2),
    size = rep(11:50, each = 2),
    y = 1:80
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 30) |>
    execute(frame, seed = 5)
  generalized <- c("Generalized bootstrap", "Fay's generalized replication")
  joint_risk <- function(design2) {
    report <- variance_estimators(design2, phase1)
    grepl(
      "variance_joint_unavailable",
      report$sample_risk[report$estimator %in% generalized],
      fixed = TRUE
    )
  }
  # A summary or full digest records the probability of every cluster.
  clustered <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 10, method = "pps_cps", mos = size)
  expect_identical(joint_risk(clustered), c(FALSE, FALSE))
  # The probabilities of an element stage can vary within a pool.
  element <- sampling_design() |> draw(n = 10, method = "pps_cps", mos = size)
  expect_identical(joint_risk(element), c(TRUE, TRUE))
})

test_that("variance_estimators() requires a design or a sample", {
  expect_error(
    variance_estimators(data.frame(x = 1)),
    class = "samplyr_error_design_expected"
  )
  expect_error(
    variance_estimators(sampling_design()),
    class = "samplyr_error_stage_incomplete"
  )
})

test_that("a systematic stage where every unit is selected is exempt when the frame is given", {
  frame <- ve_frame()
  design <- ve_designs()$systematic_census
  expect_identical(variance_estimators(design)$status[1], "approximate")
  expect_match(
    variance_estimators(design)$note[1],
    "which can be checked with `frame`",
    fixed = TRUE
  )
  expect_identical(variance_estimators(design, frame)$status[1], "supported")
  skip_if_not_installed("survey")
  expect_no_warning(as_svydesign(execute(design, frame, seed = 1)))
})

test_that("a systematic draw of one unit per pool is not reported as systematic", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- ve_frame()
  designs <- ve_designs()
  one <- c(
    "systematic_one",
    "pps_systematic_one",
    "systematic_mr_one",
    "systematic_one_per_psu",
    "systematic_certain_plus_one"
  )
  # The same designs drawing two units per pool keep the warning.
  two <- list(
    systematic_two = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "systematic"),
    systematic_mr_two = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_systematic_mr", mos = mos),
    systematic_two_per_psu = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3) |>
      add_stage() |>
      draw(n = 2, method = "systematic"),
    systematic_certain_plus_two = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_systematic", mos = mos, certainty_size = 55)
  )
  cases <- c(designs[one], two)
  checked <- character(0)
  for (label in names(cases)) {
    design <- cases[[label]]
    systematic <- label %in% names(two)
    stated <- variance_estimators(design, frame)$class
    expect_identical(
      any(grepl("samplyr_warning_systematic_variance", stated)),
      systematic,
      info = label
    )
    for (seed in 1:3) {
      sample <- suppressMessages(
        execute(design, frame, seed = seed),
        classes = "samplyr_message_singleton_pool"
      )
      raised <- character(0)
      withCallingHandlers(
        as_svydesign(sample),
        warning = function(w) {
          raised <<- c(raised, class(w)[1])
          invokeRestart("muffleWarning")
        }
      )
      expect_identical(
        "samplyr_warning_systematic_variance" %in% raised,
        systematic,
        info = paste(label, seed)
      )
      if (!systematic) {
        # The policy that stops with an error has nothing to reject.
        expect_no_error(suppressWarnings(
          as_svydesign(sample, systematic_variance = "error"),
          classes = "samplyr_warning_lonely_psu"
        ))
        expect_setequal(unique(raised), "samplyr_warning_lonely_psu")
      }
    }
    checked <- c(checked, label)
  }
  expect_setequal(checked, c(one, names(two)))
})

test_that("a two-phase systematic draw of one per pool is not reported as systematic", {
  skip_if_not_installed("survey")
  frame <- ve_frame()
  clusters <- execute(
    sampling_design() |> cluster_by(cluster) |> draw(n = 8),
    frame,
    seed = 11
  )
  checked <- character(0)
  for (n in 1:2) {
    design2 <- sampling_design() |>
      stratify_by(cluster) |>
      cluster_by(id) |>
      draw(n = n, method = "systematic")
    stated <- variance_estimators(design2, clusters)$class[1]
    sample <- suppressMessages(
      execute(design2, clusters, seed = 1),
      classes = "samplyr_message_singleton_pool"
    )
    raised <- character(0)
    withCallingHandlers(
      as_svydesign(sample),
      warning = function(w) {
        raised <<- c(raised, class(w)[1])
        invokeRestart("muffleWarning")
      }
    )
    systematic <- n == 2L
    expect_identical(
      grepl("samplyr_warning_systematic_variance", stated),
      systematic,
      info = paste("n =", n)
    )
    expect_identical(
      "samplyr_warning_systematic_variance" %in% raised,
      systematic,
      info = paste("n =", n)
    )
    checked <- c(checked, paste("n =", n))
  }
  expect_setequal(checked, c("n = 1", "n = 2"))
})

test_that("a phase 1 drawn with minimum replacement is reported as drawn with replacement", {
  skip_if_not_installed("survey")
  # Hits of one unit are dependent, so independent draws approximate the
  # variance for any phases. Only the report states it, as for one phase.
  frame <- data.frame(id = 1:30, mos = c(1:29, 60), y = (1:30)^2)
  checked <- character(0)
  for (method in pmr_methods) {
    phase1 <- execute(
      sampling_design() |> draw(n = 12, method = method, mos = mos),
      frame,
      seed = 1
    )
    phase2 <- execute(
      sampling_design() |> draw(n = 6),
      phase1,
      seed = 2
    )
    alone <- variance_estimators(phase1)
    both <- variance_estimators(phase2)
    expect_identical(alone$status[1], "approximate", info = method)
    expect_identical(both$status[1], "approximate", info = method)
    # The finding names the phase-1 stage, as the single-phase one names it.
    expect_match(
      both$note[1],
      "treated as drawn with replacement",
      fixed = TRUE,
      info = method
    )
    expect_match(
      alone$note[1],
      "treated as drawn with replacement",
      fixed = TRUE,
      info = method
    )
    # An approximation, not a rejection: the export still builds.
    expect_s3_class(
      suppressWarnings(
        as_svydesign(phase2),
        classes = "samplyr_warning_systematic_variance"
      ),
      "twophase2"
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("pps_chromy", "pps_systematic_mr"))
})

## A stage of certainty units only

ve_certain_frame <- function() {
  data.frame(id = 1:30, mos = rep(1, 30), y = (1:30)^2)
}

# Every unit at or above `certainty_size` is selected with certainty, so a
# size of 1 selects all 30. With n = 12 the certainties exceed the sample size.
ve_certain_design <- function(method, n = 30) {
  sampling_design() |>
    draw(
      n = n,
      method = method,
      mos = mos,
      certainty_size = 1,
      certainty_overflow = if (n < 30) "allow" else "error"
    )
}

ve_export <- function(expr) {
  warned <- character(0)
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warned <<- c(warned, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warned = warned)
}

test_that("a stage of certainty units only adds no variance and no approximation", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- ve_certain_frame()
  checked <- character(0)
  for (method in pmr_methods) {
    for (n in c(30, 12)) {
      label <- paste(method, "n =", n)
      design <- ve_certain_design(method, n)
      phase1 <- execute(design, frame, seed = 1)
      # The premise: every unit was recorded as taken with certainty.
      expect_true(all(phase1$.certainty_1), label = label)
      expect_identical(nrow(phase1), 30L, label = label)

      # One phase: the stage adds nothing (rung 1, closed form).
      alone <- ve_export(as_svydesign(phase1))
      expect_lt(
        abs(as.numeric(vcov(survey::svytotal(~y, alone$value)))),
        1e-6,
        label = label
      )
      expect_false(
        "samplyr_warning_systematic_variance" %in% alone$warned,
        label = label
      )
      expect_identical(
        variance_estimators(phase1)$status[1],
        "supported",
        label = label
      )
      expect_identical(
        variance_estimators(design, frame)$status[1],
        "supported",
        label = label
      )

      # Two phases: the variance is phase 2's SRSWOR of 6 from 30 (rung 1).
      phase2 <- execute(
        sampling_design() |> draw(n = 6),
        phase1,
        seed = 2
      )
      both <- ve_export(as_svydesign(phase2))
      closed <- 30^2 * (1 - 6 / 30) * stats::var(phase2$y) / 6
      expect_equal(
        as.numeric(vcov(survey::svytotal(~y, both$value))),
        closed,
        tolerance = 1e-10,
        label = label
      )
      expect_false(
        "samplyr_warning_systematic_variance" %in% both$warned,
        label = label
      )
      expect_identical(
        variance_estimators(phase2)$status[1],
        "supported",
        label = label
      )

      # No approximation to reject.
      expect_no_error(as_svydesign(phase1, systematic_variance = "error"))
      expect_no_error(as_svydesign(phase2, systematic_variance = "error"))
      checked <- c(checked, label)
    }
  }
  expect_setequal(
    checked,
    c(
      "pps_chromy n = 30",
      "pps_chromy n = 12",
      "pps_systematic_mr n = 30",
      "pps_systematic_mr n = 12"
    )
  )
})

test_that("hits not recorded as certain are still treated as drawn with replacement", {
  skip_if_not_installed("survey")
  # Every unit without a certainty rule counts as draws, and a mix has random
  # hits, so both stay approximated, alone and as phase 1.
  frames <- list(
    census = ve_certain_frame(),
    mixed = data.frame(id = 1:30, mos = c(rep(1, 25), rep(50, 5)), y = (1:30)^2)
  )
  checked <- character(0)
  for (method in pmr_methods) {
    for (case in names(frames)) {
      label <- paste(method, case)
      design <- if (identical(case, "census")) {
        sampling_design() |> draw(n = 30, method = method, mos = mos)
      } else {
        sampling_design() |>
          draw(n = 12, method = method, mos = mos, certainty_size = 50)
      }
      phase1 <- execute(design, frames[[case]], seed = 1)
      expect_false(all(phase1$.certainty_1), label = label)
      phase2 <- execute(
        sampling_design() |> draw(n = 6),
        phase1,
        seed = 2
      )
      expect_identical(
        variance_estimators(phase1)$status[1],
        "approximate",
        label = label
      )
      expect_identical(
        variance_estimators(design, frames[[case]])$status[1],
        "approximate",
        label = label
      )
      expect_identical(
        variance_estimators(phase2)$status[1],
        "approximate",
        label = label
      )
      checked <- c(checked, label)
    }
  }
  expect_length(checked, 4L)
})

test_that("each replicate type of a stage of certainty units behaves as reported", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_certain_frame()
  types <- c(
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap"
  )
  checked <- character(0)
  for (method in pmr_methods) {
    design <- ve_certain_design(method)
    sample <- execute(design, frame, seed = 1)
    report <- variance_estimators(design, frame)
    for (type in types) {
      label <- paste(method, type)
      row <- report[
        report$call == paste0("as_svrepdesign(x, type = \"", type, "\")"),
      ]
      expect_identical(nrow(row), 1L, label = label)
      raised <- tryCatch(
        ve_export(as_svrepdesign(
          sample,
          type = type,
          replicates = replicates_for(type, 20)
        )),
        samplyr_error = function(e) e
      )
      if (inherits(raised, "error")) {
        expect_identical(row$status, "unsupported", label = label)
        expect_true(
          grepl(class(raised)[1], row$class, fixed = TRUE),
          label = label
        )
      } else {
        expect_identical(row$status, "supported", label = label)
        expect_length(
          setdiff(raised$warned, "samplyr_warning_systematic_variance"),
          0L
        )
        expect_false(
          "samplyr_warning_systematic_variance" %in% raised$warned,
          label = label
        )
        expect_lt(
          abs(as.numeric(vcov(survey::svytotal(~y, raised$value)))),
          1e-6,
          label = label
        )
      }
      checked <- c(checked, label)
    }
  }
  expect_length(checked, 2L * length(types))
})

test_that("the facts of a phase 2 within the pools of an all-certain phase 1 are kept", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frames <- list(
    certain = data.frame(
      psu = rep(1:2, each = 6),
      hh = rep(1:6, 2),
      m = 9,
      y = c(1, 2, 4, 8, 16, 32, 3, 6, 9, 12, 18, 36)
    ),
    mixed = data.frame(
      psu = rep(1:6, each = 6),
      hh = rep(1:6, 6),
      m = rep(c(9, 9, 1, 2, 1, 2), each = 6),
      y = (1:36)^1.5
    )
  )
  checked <- character(0)
  for (method in pmr_methods) {
    for (case in names(frames)) {
      label <- paste(method, case)
      n <- if (identical(case, "certain")) 2 else 4
      phase1 <- execute(
        sampling_design() |>
          cluster_by(psu) |>
          draw(n = n, method = method, mos = m, certainty_size = 9) |>
          add_stage() |>
          draw(n = 4),
        frames[[case]],
        seed = 1
      )
      phase2 <- execute(
        sampling_design() |> stratify_by(psu) |> draw(n = 2),
        phase1,
        seed = 2
      )
      # The premise: phase 2 is composed with phase 1's design.
      expect_false(is.null(composed_subsample(phase2)), label = label)
      report <- variance_estimators(phase2)
      if (identical(case, "certain")) {
        expect_true(all(phase1$.certainty_1), label = label)
        # Each certain PSU is a stratum of 2 drawn from 6 (rung 1).
        closed <- sum(vapply(
          split(phase2$y, phase2$psu),
          function(y) {
            6^2 * (1 - 2 / 6) * stats::var(y) / 2
          },
          numeric(1)
        ))
        for (policy in c("warn", "error")) {
          lin <- ve_export(as_svydesign(phase2, systematic_variance = policy))
          expect_equal(
            as.numeric(vcov(survey::svytotal(~y, lin$value))),
            closed,
            tolerance = 1e-10,
            label = label
          )
          expect_length(lin$warned, 0L)
          jkn <- ve_export(as_svrepdesign(
            phase2,
            type = "JKn",
            systematic_variance = policy
          ))
          expect_false(
            "samplyr_warning_systematic_variance" %in% jkn$warned,
            label = label
          )
          expect_equal(
            as.numeric(vcov(survey::svytotal(~y, jkn$value))),
            closed,
            tolerance = 1e-10,
            label = label
          )
        }
        expect_identical(report$status[1], "supported", label = label)
        expect_identical(
          report$status[report$call == "as_svrepdesign(x, type = \"JKn\")"],
          "supported",
          label = label
        )
      } else {
        # Random hits at stage 1 keep the with-replacement reading.
        expect_false(all(phase1$.certainty_1), label = label)
        expect_identical(report$status[1], "approximate", label = label)
        if (identical(method, "pps_systematic_mr")) {
          expect_error(
            as_svydesign(
              phase2,
              systematic_variance = "error"
            ),
            class = "samplyr_error_systematic_variance"
          )
        }
      }
      checked <- c(checked, label)
    }
  }
  expect_length(checked, 4L)
})

test_that("a frame given to the report takes precedence over the certainty recorded in a sample", {
  frame_a <- data.frame(id = 1:30, m = 1, y = (1:30)^2)
  frame_b <- frame_a
  frame_b$m[1:15] <- 0.5
  checked <- character(0)
  for (method in pmr_methods) {
    design <- sampling_design() |>
      draw(n = 30, method = method, mos = m, certainty_size = 1)
    sample_a <- execute(design, frame_a, seed = 1)
    expect_true(all(sample_a$.certainty_1), label = method)
    status <- function(x, frame = NULL) {
      variance_estimators(x, frame)$status[1]
    }
    expect_identical(status(sample_a), "supported", label = method)
    expect_identical(status(sample_a, frame_a), "supported", label = method)
    # In frame B, 15 units are left to a random draw, as the design implies.
    expect_identical(status(design, frame_b), "approximate", label = method)
    expect_identical(
      status(sample_a, frame_b),
      status(design, frame_b),
      label = method
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, pmr_methods)
})

test_that("with stages, the certainty of every executed stage is used", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  # Random PSUs 3 and 5 lose every row to stage 2, so the rows show only
  # certain PSUs while the record shows the random hits.
  psus <- data.frame(psu = 1:6, size = c(100, 100, 1, 1, 1, 1))
  hh <- expand.grid(psu = c(1L, 2L, 6L), id = 1:6)
  hh$y <- hh$psu * hh$id
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(
      n = 4,
      method = "pps_systematic_mr",
      mos = size,
      certainty_size = 50
    ) |>
    add_stage() |>
    draw(n = 4, on_empty = "silent")
  sample <- execute(design, psus, hh, seed = 1)
  expect_true(all(sample$.certainty_1))
  empty <- do.call(rbind, lapply(sample_empty_parents(sample), `[[`, "rows"))
  expect_identical(sort(empty$psu), c(3L, 5L))
  expect_false(any(empty$.certainty_1))
  for (stages in list(NULL, 1L)) {
    label <- paste("stages", format(stages %||% "all"))
    lin <- ve_export(as_svydesign(sample, stages = stages))
    expect_true(
      "samplyr_warning_systematic_variance" %in% lin$warned,
      label = label
    )
    expect_error(
      as_svydesign(
        sample,
        stages = stages,
        systematic_variance = "error"
      ),
      class = "samplyr_error_systematic_variance"
    )
    expect_error(
      as_svrepdesign(
        sample,
        stages = stages,
        type = "JKn",
        systematic_variance = "error"
      ),
      class = "samplyr_error_systematic_variance"
    )
  }
  expect_identical(variance_estimators(sample)$status[1], "approximate")

  # A stage-1 census promotes stage 2, whose units are all certain, so the
  # truncated export approximates no systematic stage.
  frame <- expand.grid(psu = 1:2, ssu = 1:4, hh = 1:6)
  frame$m <- 1
  frame$y <- with(frame, (3 * psu + 5 * ssu + hh)^2)
  promoted <- sampling_design() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(n = 4, method = "pps_systematic_mr", mos = m, certainty_size = 1) |>
    add_stage() |>
    draw(n = 3)
  x <- execute(promoted, frame, seed = 1)
  expect_true(all(x$.certainty_2))
  units <- stage_export_units(
    as.data.frame(x),
    promoted,
    1:3,
    1L,
    notify = FALSE
  )
  expect_identical(units$promoted_stage, 2L)
  for (stages in list(NULL, 1L)) {
    label <- paste("promoted, stages", format(stages %||% "all"))
    lin <- ve_export(as_svydesign(
      x,
      stages = stages,
      systematic_variance = "error"
    ))
    expect_false(
      "samplyr_warning_systematic_variance" %in% lin$warned,
      label = label
    )
    jkn <- ve_export(as_svrepdesign(
      x,
      stages = stages,
      type = "JKn",
      systematic_variance = "error"
    ))
    expect_false(
      "samplyr_warning_systematic_variance" %in% jkn$warned,
      label = label
    )
  }
})

# Stage 1 selects every PSU. Stage 2 selects every SSU with certainty
# ("certain"), those of stratum 1 as a stratum ("stratum") or with random
# hits in one pool ("pool"), or none ("random"). "census" selects every SSU
# without replacement, the shape stage 2 represents when its units are all
# certain.
test_that("a certainty unit of a stage 2 drawn with replacement in a certainty PSU is a census", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- expand.grid(psu = 1:3, ssu = 1:6, hh = 1:4)
  frame$g <- ifelse(frame$ssu <= 2, 1, 2)
  frame$y <- with(frame, (psu * 7 + ssu * 3 + hh)^2)
  stage2 <- function(d, method, case) {
    if (identical(case, "census")) {
      return(draw(d, frac = 1))
    }
    d <- if (identical(case, "stratum")) stratify_by(d, g) else d
    n <- switch(
      case,
      certain = 6,
      stratum = c(`1` = 2, `2` = 3),
      pool = 4,
      random = 3
    )
    draw(d, n = n, method = method, mos = m, certainty_size = 10)
  }
  mos <- list(
    certain = 10,
    stratum = ifelse(frame$g == 1, 10, 1),
    pool = ifelse(frame$g == 1, 10, 1),
    random = 1,
    census = 1
  )
  types <- c("JK1", "JKn", "BRR", "Fay", "bootstrap", "subbootstrap")
  key <- "samplyr_warning_replicate_certainty_stage_wr"
  has_key <- function(class) !is.na(class) && grepl(key, class, fixed = TRUE)
  checked <- character(0)
  for (method in pmr_methods) {
    for (case in names(mos)) {
      for (below in c(TRUE, FALSE)) {
        label <- paste(
          method,
          case,
          if (below) "sampled below" else "no stage 3"
        )
        f <- frame
        f$m <- mos[[case]]
        design <- sampling_design() |>
          cluster_by(psu) |>
          draw(frac = 1) |>
          add_stage() |>
          cluster_by(ssu)
        design <- stage2(design, method, case)
        if (below) {
          design <- design |> add_stage() |> draw(n = 2)
        } else {
          f <- f[f$hh == 1, ]
        }
        x <- execute(design, f, seed = 1)
        flag <- if (".certainty_2" %in% names(x)) {
          x[[".certainty_2"]]
        } else {
          rep(FALSE, nrow(x))
        }
        certain <- as.vector(tapply(flag %in% TRUE, x$g, all))
        expect_identical(
          certain,
          switch(
            case,
            certain = c(TRUE, TRUE),
            stratum = ,
            pool = c(TRUE, FALSE),
            c(FALSE, FALSE)
          ),
          label = label
        )
        # The export warns exactly when a stage below samples inside a
        # pool of certainty units.
        expected <- below && !identical(case, "random")
        on_frame <- variance_estimators(design, f)
        on_sample <- variance_estimators(x)
        for (type in types) {
          call <- paste0("as_svrepdesign(x, type = \"", type, "\")")
          tl <- paste(label, type)
          args <- list(x, type = type)
          if (type %in% c("bootstrap", "subbootstrap")) {
            args$replicates <- 20
          }
          out <- tryCatch(
            ve_export(do.call(as_svrepdesign, args)),
            samplyr_error = function(e) e
          )
          row <- on_frame[on_frame$call == call, ]
          if (inherits(out, "error")) {
            expect_identical(row$status, "unsupported", label = tl)
            next
          }
          expect_identical(key %in% out$warned, expected, label = tl)
          expect_identical(has_key(row$class), expected, label = tl)
          # The sample's digest shows the pools of certainty units, also
          # with random hits, as the frame does.
          sample_row <- on_sample[on_sample$call == call, ]
          expect_identical(has_key(sample_row$class), expected, label = tl)
          if (!below && case %in% c("certain", "census")) {
            expect_lt(
              abs(as.numeric(vcov(survey::svytotal(~y, out$value)))),
              1e-6,
              label = tl
            )
          }
        }
        checked <- c(checked, label)
      }
    }
  }
  expect_length(checked, 2L * 5L * 2L)
})

test_that("a frame of primary units determines the first stage only", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  primary <- ve_frame()[c("id", "stratum", "cluster", "mos", "x", "y")]
  full <- primary
  full$segment <- full$x %% 2
  full$segment_mos <- ifelse(full$segment == 1, 3, 2)
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_systematic", mos = mos) |>
    add_stage() |>
    cluster_by(segment) |>
    draw(n = 1, method = "pps_brewer", mos = segment_mos) |>
    add_stage() |>
    draw(n = 2)
  report <- variance_estimators(design, primary)
  expect_identical(
    ve_check("primary frame", design, full, report = report),
    character(0)
  )
  # Stage 1 is read from the frame, the stages below from the design.
  expect_match(
    report$note[1],
    "stage 1 has no design-unbiased variance estimator. Its variance is approximated. ",
    fixed = TRUE
  )
  expect_match(
    variance_estimators(design)$note[1],
    "stage 1 has no design-unbiased variance estimator. Its variance is approximated, unless",
    fixed = TRUE
  )
  expect_identical(report$status[2], variance_estimators(design)$status[2])
  expect_match(
    report$sample_risk[1],
    "Pass a frame that covers every stage",
    fixed = TRUE
  )
  expect_error(
    variance_estimators(design, primary["stratum"]),
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("a certainty PSU with one unit below it is unsupported by the stratified types", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  primary <- ve_frame()[c("id", "stratum", "cluster", "mos", "x", "y")]
  full <- primary
  full$segment <- full$x %% 2
  full$segment_mos <- ifelse(full$segment == 1, 3, 2)
  # Three of six clusters per stratum puts the largest one at certainty.
  segments <- function(take) {
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_systematic", mos = mos) |>
      add_stage() |>
      cluster_by(segment) |>
      draw(n = take, method = "pps_brewer", mos = segment_mos) |>
      add_stage() |>
      draw(n = 2)
  }
  elements <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 3, method = "pps_systematic", mos = mos) |>
    add_stage() |>
    draw(n = 1)
  cases <- list(
    one_segment = segments(1),
    two_segments = segments(2),
    one_element = elements
  )
  for (label in names(cases)) {
    expect_identical(ve_check(label, cases[[label]], full), character(0))
  }
  expect_identical(
    ve_check(
      "primary frame",
      segments(1),
      full,
      report = variance_estimators(segments(1), primary)
    ),
    character(0)
  )

  stratified <- c(4, 5, 6, 8)
  report <- variance_estimators(segments(1), full)
  expect_identical(report$status[stratified], rep("unsupported", 4))
  expect_match(
    report$note[4],
    "In 4 stage-2 pools under a PSU selected with certainty, a single unit",
    fixed = TRUE
  )
  # The bootstrap reads such a PSU as a stratum of its one stage-2 unit,
  # which keeps its weight in every replicate.
  expect_identical(report$status[c(7, 9)], c("unsupported", "unsupported"))
  expect_false(any(
    variance_estimators(segments(2), full)$status[stratified] == "unsupported"
  ))
  partial <- variance_estimators(segments(1), primary)
  expect_identical(partial$status[stratified], rep("approximate", 4))
  expect_match(
    partial$sample_risk[4],
    "A PSU selected with certainty forms a stratum of its stage-2 units",
    fixed = TRUE
  )
})

## Samples exported under separate rules

test_that("variance_estimators() rejects occasions and windows instead of reporting their master", {
  frame <- data.frame(id = 1:600, h = rep(c("a", "b", "c"), each = 200))
  schedule <- expand.grid(panel = 1:6, period = 1:3)
  schedule$active <- (schedule$period - 1) %% 3 == (schedule$panel - 1) %% 3
  master <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 15) |>
    execute(frame, seed = 1, panels = schedule)

  expect_no_error(variance_estimators(master))
  for (occasion in list(1, 1:2)) {
    w <- execute(master, period = occasion)
    expect_error(
      variance_estimators(w),
      class = "samplyr_error_variance_estimators_input"
    )
    expect_error(
      variance_estimators(sampling_design() |> draw(n = 3), frame = w),
      class = "samplyr_error_variance_estimators_input"
    )
  }
})

test_that("variance_estimators() rejects a shared-weight sample instead of reporting its source", {
  source_frame <- data.frame(unit = letters[1:12], mos = 1:12)
  source <- sampling_design() |>
    draw(n = 4, method = "pps_sampford", mos = mos) |>
    execute(source_frame, seed = 2)
  shared <- share_weights(
    source,
    targets = data.frame(
      tid = paste0("t", 1:12),
      hh = rep(paste0("H", 1:6), each = 2)
    ),
    links = data.frame(unit = letters[1:12], tid = paste0("t", 1:12)),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = complete_links()
  )

  expect_no_error(variance_estimators(source))
  expect_error(
    variance_estimators(shared),
    class = "samplyr_error_variance_estimators_input"
  )
})

test_that("variance_estimators() rejects a design with a reserve, listed or finalized", {
  frame <- data.frame(region = rep(c("a", "b"), each = 20), id = 1:40)
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4, reserve = 4)
  listed <- execute(design, frame, seed = 1)
  listed$result <- ifelse(listed$.reserve_1 == 0, "interview", NA)
  settled <- execute(listed, response_status = result)
  for (x in list(design, listed, settled)) {
    expect_error(
      variance_estimators(x),
      "does not assess a design with a reserve",
      class = "samplyr_error_variance_estimators_input"
    )
  }
  # A second phase drawn from a finalized reserve is rejected too.
  expect_error(
    variance_estimators(sampling_design() |> draw(n = 3), frame = settled),
    class = "samplyr_error_variance_estimators_input"
  )
  expect_no_error(variance_estimators(sampling_design() |> draw(n = 4)))
})

test_that("with within-pool subsampling, the composed report includes the pool facts of phase 2", {
  p1 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 6) |>
    execute(bfa_eas, seed = 1)
  d2 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 1)
  p2 <- suppressMessages(
    execute(d2, p1, seed = 2),
    classes = "samplyr_message_singleton_pool"
  )

  single_ref <- variance_estimators(d2, bfa_eas)
  two_pre <- variance_estimators(d2, p1)
  two_post <- variance_estimators(p2)

  # Random groups of phase 2 alone share the one realized phase 1.
  other <- single_ref$estimator != "Random groups"
  expect_identical(two_pre$status[other], single_ref$status[other])
  expect_identical(
    two_pre$determined_by[other],
    single_ref$determined_by[other]
  )
  expect_identical(two_pre$class[other], single_ref$class[other])
  expect_identical(two_pre$class[!other], "samplyr_error_random_groups_shared")
  # A phase 2 drawn once is no replicated execution, which only it shows.
  expect_identical(two_post[other, ], two_pre[other, ])
  expect_identical(two_post$class[!other], "samplyr_error_random_groups_input")
})

test_that("joint_estimator_row rejects a stage with one PSU per zone", {
  skip_if_slow()
  skip_if_not_installed("svyplan")
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")

  plan <- certainty_pair_fixture()
  register <- certainty_pair_register()
  design <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_brewer", mos = N)

  rep_alone <- variance_estimators(design)
  rep_frame <- variance_estimators(design, register)
  expect_identical(rep_alone$status[2], "unsupported")
  expect_identical(rep_alone$class[2], "samplyr_error_joint_method_unsupported")
  expect_identical(rep_frame$status[2], "unsupported")
  expect_identical(rep_frame$class[2], "samplyr_error_joint_method_unsupported")
  expect_identical(ve_check("one_per_zone", design, register), character(0))
})

test_that("the preflight marks unsupported exactly the replicate exports that fail", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  # Quantile bins of pools of 150 units average a unit at 1 with its neighbors,
  # one per stratum, so sample sizes 2, 6 or 7 leave 1, 5 or 6 to resample.
  n_pool <- 150
  frame <- data.frame(
    id = seq_len(2 * n_pool),
    st = rep(c("a", "b"), each = n_pool),
    mos = rep(c(400, seq(1, 3, length.out = n_pool - 1)), 2),
    y = seq_len(2 * n_pool)
  )
  types <- c(
    JKn = "Stratified jackknife (JKn)",
    BRR = "Balanced repeated replication",
    Fay = "Fay's balanced repeated replication",
    bootstrap = "Bootstrap",
    subbootstrap = "Rescaled bootstrap",
    mrbbootstrap = "Multistage rescaled bootstrap"
  )
  outcomes <- character(0)
  for (method in c("pps_brewer", "pps_systematic", "pps_sampford", "pps_cps")) {
    for (n in c(2, 6, 7)) {
      design <- sampling_design() |>
        stratify_by(st) |>
        draw(n = n, method = method, mos = mos)
      rows <- variance_estimators(design, frame)
      s <- suppressMessages(
        execute(design, frame, seed = 1),
        classes = c(
          "samplyr_message_certainty_selected",
          "samplyr_message_singleton_pool"
        )
      )
      expect_identical(sum(s$.certainty_1), 2L)
      for (type in names(types)) {
        refused <- identical(
          rows$status[rows$estimator == types[[type]]],
          "unsupported"
        )
        failed <- tryCatch(
          {
            suppressWarnings(
              as_svrepdesign(
                s,
                type = type,
                systematic_variance = "approximate"
              ),
              classes = "samplyr_warning_replicate_wr_first_stage"
            )
            FALSE
          },
          error = function(e) TRUE
        )
        expect_identical(refused, failed, info = paste(method, n, type))
        outcomes <- c(outcomes, if (failed) "failed" else "exported")
      }
    }
  }
  expect_length(outcomes, 72)
  expect_setequal(outcomes, c("failed", "exported"))
})

# PSU 1 is certain under pps_multinomial. The frame facts stopped at a
# stage drawn with replacement, so every replicate type was reported as
# the design alone determines it.
test_that("the preflight reads the frame below a stage drawn with replacement", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  psus <- data.frame(psu = 1:5, mos = c(100, 10, 10, 10, 10))
  hh <- data.frame(psu = rep(1:5, each = 4), id = 1:20, y = (1:20 %% 6) * 3)
  frames <- list(psus, hh)
  estimators <- ve_labels[c(
    "linearization",
    "JK1",
    "JKn",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb"
  )]
  exported <- function(s, type) {
    ve_probe(s, type, sized = names(ve_labels), mute = "warning", lonely = TRUE)
  }
  expected <- list(
    `1` = c(
      linearization = "approximate",
      JK1 = "unsupported",
      JKn = "unsupported",
      bootstrap = "unsupported",
      subbootstrap = "unsupported",
      mrbbootstrap = "unsupported",
      rwyb = "unsupported"
    ),
    # The certain PSU is alone in its stratum, which the multistage
    # bootstrap cannot resample.
    `2` = c(
      linearization = "supported",
      JK1 = "unsupported",
      JKn = "supported",
      bootstrap = "supported",
      subbootstrap = "supported",
      mrbbootstrap = "unsupported",
      rwyb = "supported"
    )
  )
  for (take in 1:2) {
    design <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_multinomial", mos = mos, certainty_size = 50) |>
      add_stage() |>
      draw(n = take)
    v <- variance_estimators(design, frames)
    status <- stats::setNames(
      v$status[match(estimators, v$estimator)],
      names(estimators)
    )
    expect_identical(
      status,
      expected[[as.character(take)]],
      info = paste("take", take)
    )
    s <- execute(design, frames, seed = 1)
    expect_true(s$.certainty_1[s$psu == 1][1])
    for (type in names(estimators)) {
      out <- exported(s, type)
      info <- paste(type, "take", take)
      if (status[[type]] == "unsupported") {
        expect_false(out %in% c("ok", "lonely"), info = info)
      } else if (status[[type]] == "approximate") {
        expect_true(out %in% c("ok", "lonely"), info = info)
      } else {
        expect_identical(out, "ok", info = info)
      }
    }
    if (take == 1) {
      expect_identical(
        v$class[v$estimator == estimators[["rwyb"]]],
        "samplyr_error_rwyb_singleton"
      )
      expect_identical(
        v$determined_by[v$estimator == estimators[["rwyb"]]],
        "frame"
      )
    }
  }
  # Without the frame, whether stage 1 has a certainty unit is unknown:
  # a risk, not a rejection the design would determine.
  v <- variance_estimators(design)
  row <- v[v$estimator == estimators[["JKn"]], ]
  expect_false(identical(row$status, "unsupported"))
  expect_match(row$sample_risk, "depends on the frame")
  # Without a certainty rule nothing below stage 1 is a separate stratum.
  plain <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 1)
  v <- variance_estimators(plain, frames)
  expect_identical(v$status[v$estimator == estimators[["JKn"]]], "unsupported")
  expect_identical(v$status[v$estimator == estimators[["JK1"]]], "supported")
  expect_identical(v$status[v$estimator == estimators[["rwyb"]]], "supported")
})

# `n = 1` inside a certain PSU leaves a stratum of one unit only when the
# PSU contains more than one. The preflight inferred it from `n = 1` alone
# and rejected RWYB, the rescaled bootstrap and JKn, which export.
test_that("a sample size of one from a pool of one unit under a WR certainty PSU is a census", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  estimators <- ve_labels[c("linearization", "JKn", "subbootstrap", "rwyb")]
  exported <- function(s, type) {
    ve_probe(s, type, sized = names(ve_labels), mute = "warning", lonely = TRUE)
  }
  checked <- character(0)
  agrees <- function(design, frame, label, expected, types = names(expected)) {
    v <- variance_estimators(design, frame)
    status <- stats::setNames(
      v$status[match(estimators[types], v$estimator)],
      types
    )
    expect_identical(status, expected, info = label)
    for (seed in 1:3) {
      s <- suppressWarnings(
        execute(design, frame, seed = seed),
        classes = "samplyr_warning_census"
      )
      expect_true(any(s$.certainty_1), info = label)
      for (type in types) {
        out <- exported(s, type)
        info <- paste(label, type, seed)
        if (status[[type]] == "unsupported") {
          expect_false(out %in% c("ok", "lonely"), info = info)
        } else {
          expect_identical(out, "ok", info = info)
        }
      }
    }
    checked <<- c(checked, label)
    v
  }
  supported <- c(
    linearization = "supported",
    JKn = "supported",
    subbootstrap = "supported",
    rwyb = "supported"
  )
  m <- c(100, 40, 30, 15, 10, 5)
  wr <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_multinomial", mos = m, certainty_size = 60) |>
    add_stage() |>
    draw(n = 1)
  # Every PSU contains one unit, as one register and as two.
  psus <- data.frame(psu = 1:6, m = m)
  units <- data.frame(psu = 1:6, id = 1:6, y = c(9, 4, 6, 2, 3, 1))
  for (form in c("single", "separate")) {
    frame <- if (form == "single") merge(psus, units) else list(psus, units)
    agrees(wr, frame, paste("census", form), supported)
    s <- suppressWarnings(
      execute(wr, frame, seed = 2),
      classes = "samplyr_warning_census"
    )
    expect_true(all(s$.weight_2 == 1))
  }
  # Only the pools under a certain PSU are read: the others take one unit
  # per hit, which the replicate types resample with their PSU.
  units <- data.frame(psu = rep(1:6, c(1, 3, 3, 3, 3, 3)))
  units$id <- seq_len(nrow(units))
  units$y <- units$id %% 7 + 1
  replicate_types <- c("JKn", "subbootstrap", "rwyb")
  agrees(
    wr,
    merge(psus, units),
    "census among larger",
    supported[replicate_types]
  )
  # One certain PSU of one unit and one of four: the second keeps a single
  # unit outside certainty.
  psus <- data.frame(psu = 1:7, m = c(100, 90, 30, 15, 10, 5, 5))
  units <- data.frame(psu = rep(1:7, c(1, 4, 3, 3, 3, 3, 3)))
  units$id <- seq_len(nrow(units))
  units$y <- units$id %% 7 + 1
  for (form in c("single", "separate")) {
    frame <- if (form == "single") merge(psus, units) else list(psus, units)
    v <- agrees(
      wr,
      frame,
      paste("single", form),
      c(JKn = "unsupported", subbootstrap = "unsupported", rwyb = "unsupported")
    )
    row <- v[v$estimator == estimators[["rwyb"]], ]
    expect_identical(row$class, "samplyr_error_rwyb_singleton")
    expect_identical(row$determined_by, "frame")
  }
  # The certain PSU contains one area, selected in full. Its replicate stratum
  # is that one area, which adds no variance unless stage 3 draws inside it.
  psus <- data.frame(psu = 1:6, m = m)
  rows <- data.frame(psu = rep(1:6, c(3, 6, 6, 6, 6, 6)))
  rows$ea <- paste(rows$psu, c(1, 1, 1, rep(1:2, each = 3, times = 5)))
  rows$id <- seq_len(nrow(rows))
  rows$y <- rows$id %% 5 + 1
  frame <- merge(psus, rows)
  three <- function(last) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 5, method = "pps_multinomial", mos = m, certainty_size = 60) |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 1) |>
      last()
  }
  agrees(
    three(function(d) draw(add_stage(d), frac = 1)),
    frame,
    "census below",
    supported[replicate_types]
  )
  drawn <- three(function(d) draw(add_stage(d), n = 2))
  v <- agrees(
    drawn,
    frame,
    "drawn below",
    c(JKn = "unsupported", subbootstrap = "unsupported", rwyb = "supported")
  )
  expect_identical(v$determined_by[v$estimator == estimators[["JKn"]]], "frame")
  # A frame of stage 1 alone leaves the stage-2 pools unresolved: a risk,
  # also for the with-replacement reading of stage 2 inside the certain PSU.
  v <- variance_estimators(drawn, psus)
  row <- v[v$estimator == estimators[["JKn"]], ]
  expect_identical(row$status, "supported")
  expect_match(row$sample_risk, "selected with certainty")
  expect_match(
    row$sample_risk,
    "samplyr_warning_replicate_certainty_stage_wr",
    fixed = TRUE
  )
  expect_setequal(
    checked,
    c(
      "census single",
      "census separate",
      "census among larger",
      "single single",
      "single separate",
      "census below",
      "drawn below"
    )
  )
})

# The preflight counted any sample size of one as a stratum of one unit, while
# the exports treat a pool selected in full as a census. RWYB was rejected for
# PSUs of one unit each, and it exports.
#
# Under a PSU selected with certainty, a pool of one unit selected in full is
# a replicate stratum of one area, which survey cannot resample when stage 3
# draws inside it. PSU 1 is certain by its size, and the two others drawn pair
# up for BRR.
test_that("a pool of one unit selected in full is not a singleton in the preflight", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  estimators <- ve_labels[c(
    "linearization",
    "JKn",
    "BRR",
    "subbootstrap",
    "rwyb"
  )]
  exported <- function(s, type) {
    ve_probe(
      s,
      type,
      sized = c("subbootstrap", "rwyb"),
      mute = "warning",
      lonely = TRUE
    )
  }
  checked <- character(0)
  agrees <- function(design, frame, label, expected) {
    v <- variance_estimators(design, frame)
    types <- names(expected)
    rows <- v[match(estimators[types], v$estimator), ]
    expect_identical(
      stats::setNames(rows$status, types),
      expected,
      info = label
    )
    for (seed in 1:3) {
      s <- suppressWarnings(
        execute(design, frame, seed = seed),
        classes = "samplyr_warning_census"
      )
      for (type in types) {
        out <- exported(s, type)
        info <- paste(label, type, seed)
        if (expected[[type]] == "unsupported") {
          expect_false(out %in% c("ok", "lonely"), info = info)
        } else if (out != "ok") {
          # A failure the preflight did not prove is one it names as a risk.
          class <- if (out == "lonely") "samplyr_warning_lonely_psu" else out
          expect_match(
            rows$sample_risk[types == type],
            class,
            fixed = TRUE,
            info = info
          )
        }
      }
    }
    checked <<- c(checked, label)
    v
  }
  units <- function(sizes, m = seq_along(sizes) + 9) {
    out <- data.frame(psu = rep(seq_along(sizes), sizes))
    out$m <- m[out$psu]
    out$id <- seq_len(nrow(out))
    out$y <- out$id %% 7 + 1
    out
  }
  srs <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 1)
  ones <- units(rep(1, 6))
  agrees(
    srs,
    ones,
    "srswor ones",
    c(linearization = "supported", rwyb = "supported")
  )
  # Exact SRS estimator 6^2 (1 - 3 / 6) s^2 / 3, as stage 2 adds nothing.
  # Band: four Monte Carlo SEs of 2,000 replicates, 4 * sqrt(2 / 2000).
  s <- suppressWarnings(
    execute(srs, ones, seed = 1),
    classes = "samplyr_warning_census"
  )
  exact <- 6^2 * (1 - 3 / 6) * stats::var(s$y) / 3
  for (seed in 1:3) {
    r <- withr::with_seed(
      seed,
      as_svrepdesign(s, type = "rwyb", replicates = 2000)
    )
    ratio <- unname(vcov(survey::svytotal(~y, r))) / exact
    expect_lt(abs(ratio - 1), 4 * sqrt(2 / 2000), label = paste("seed", seed))
  }
  # Pools of one and of three: whether a singleton is drawn depends on the
  # PSUs selected, a risk rather than a rejection.
  v <- agrees(
    srs,
    units(rep(c(1, 3), 4)),
    "srswor mixed",
    c(linearization = "supported", rwyb = "supported")
  )
  expect_match(
    v$sample_risk[v$estimator == estimators[["rwyb"]]],
    "samplyr_error_rwyb_singleton",
    fixed = TRUE
  )
  agrees(srs, units(rep(3, 6)), "srswor threes", c(rwyb = "unsupported"))
  # A draw with replacement from a pool of one counts draws: no census.
  srswr <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 1, method = "srswr")
  agrees(srswr, ones, "srswr ones", c(rwyb = "unsupported"))
  m <- c(100, 10, 11, 12, 13, 14, 15)
  areas <- data.frame(psu = rep(1:7, each = 3), m = rep(m, each = 3))
  areas$ea <- paste0("e", areas$psu)
  areas$id <- seq_len(nrow(areas))
  areas$y <- areas$id %% 5 + 1
  three <- function(last) {
    d <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = m) |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 1) |>
      add_stage()
    if (last == "census") draw(d, frac = 1) else draw(d, n = 2)
  }
  agrees(
    three("census"),
    areas,
    "census below",
    c(
      JKn = "approximate",
      BRR = "approximate",
      subbootstrap = "approximate",
      rwyb = "approximate"
    )
  )
  v <- agrees(
    three("drawn"),
    areas,
    "drawn below",
    c(
      JKn = "unsupported",
      BRR = "unsupported",
      subbootstrap = "unsupported",
      rwyb = "approximate"
    )
  )
  expect_identical(v$determined_by[v$estimator == estimators[["JKn"]]], "frame")
  s <- suppressWarnings(
    execute(three("drawn"), areas, seed = 1),
    classes = "samplyr_warning_census"
  )
  expect_identical(sum(s$.certainty_1 & !duplicated(s$psu)), 1L)
  # The same rule under a stage-1 draw with replacement.
  wr <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_multinomial", mos = m, certainty_size = 60) |>
    add_stage() |>
    draw(n = 1, method = "srswr")
  agrees(
    wr,
    units(rep(1, 6), c(100, 40, 30, 15, 10, 5)),
    "wr srswr ones",
    c(JKn = "unsupported", subbootstrap = "unsupported", rwyb = "unsupported")
  )
  expect_setequal(
    checked,
    c(
      "srswor ones",
      "srswor mixed",
      "srswor threes",
      "srswr ones",
      "census below",
      "drawn below",
      "wr srswr ones"
    )
  )
})

# The stratum a certain PSU makes of its stage-2 units was computed from the
# sample size outside certainty. A size of two capped at a pool of one gave
# two, and the one area selected with certainty by pps_brewer gave zero. Both
# are a stratum of one area, which survey cannot resample when stage 3 draws
# inside it.
test_that("the units selected in a certainty PSU are counted in its stratum", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(
    psu = rep(1:7, each = 3),
    m = rep(c(100, rep(10, 6)), each = 3),
    ea = rep(1:7, each = 3),
    id = 1:21,
    y = (1:21) %% 7 + 1
  )
  labels <- ve_labels[c("JKn", "BRR", "subbootstrap", "rwyb")]
  design <- function(stage2, last) {
    d <- sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = m, certainty_size = 60) |>
      add_stage() |>
      cluster_by(ea)
    d <- add_stage(stage2(d))
    if (last == "census") draw(d, frac = 1) else draw(d, n = 2)
  }
  stage2 <- list(
    srs = function(d) draw(d, n = 1),
    capped = function(d) draw(d, n = 2),
    certain = function(d) draw(d, n = 1, method = "pps_brewer", mos = m)
  )
  exported <- function(s, type) {
    ve_probe(
      s,
      type,
      replicates = 20,
      sized = c("subbootstrap", "rwyb"),
      mute = c(
        "samplyr_warning_replicate_wr_first_stage",
        "samplyr_warning_rwyb_pps_approximation"
      )
    )
  }
  reference <- suppressWarnings(
    execute(
      design(stage2$srs, "drawn"),
      frame,
      seed = 1
    ),
    classes = "samplyr_warning_census"
  )
  checked <- character(0)
  for (case in names(stage2)) {
    for (last in c("drawn", "census")) {
      d <- design(stage2[[case]], last)
      v <- variance_estimators(d, frame)
      s <- suppressWarnings(
        execute(d, frame, seed = 1),
        classes = "samplyr_warning_census"
      )
      expect_true(all(s$.weight_2 == 1))
      if (case == "capped" && last == "drawn") {
        # The same sample as one area drawn by simple random sampling.
        expect_identical(s$id, reference$id, info = case)
        expect_identical(s$.weight, reference$.weight, info = case)
      }
      for (type in names(labels)) {
        info <- paste(case, last, type)
        row <- v[v$estimator == labels[[type]], ]
        out <- exported(s, type)
        if (last == "drawn" && type != "rwyb") {
          expect_identical(row$status, "unsupported", info = info)
          expect_identical(row$determined_by, "frame", info = info)
          expect_identical(
            out,
            "samplyr_error_svrep_conversion_failed",
            info = info
          )
        } else {
          expect_false(row$status == "unsupported", info = info)
          expect_identical(out, "ok", info = info)
        }
        checked <- c(checked, info)
      }
    }
  }
  expect_length(unique(checked), 24L)
  # One certain area and one area drawn with it, in a certain PSU of five:
  # a noncertainty singleton, rejected for any stages below.
  five <- data.frame(psu = c(rep(1, 15), rep(2:7, each = 3)))
  five$m <- ifelse(five$psu == 1, 100, 10)
  five$ea <- paste(five$psu, c(rep(1:5, each = 3), rep(1, 18)))
  five$am <- ifelse(five$ea == "1 1", 100, 1)
  five$id <- seq_len(nrow(five))
  five$y <- five$id %% 7 + 1
  d <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_brewer", mos = m, certainty_size = 60) |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2, method = "pps_brewer", mos = am, certainty_size = 50) |>
    add_stage() |>
    draw(frac = 1)
  v <- variance_estimators(d, five)
  s <- suppressWarnings(
    execute(d, five, seed = 1),
    classes = "samplyr_warning_size_capped"
  )
  expect_identical(length(unique(s$ea[s$psu == 1])), 2L)
  for (type in c("JKn", "BRR", "subbootstrap")) {
    expect_identical(
      v$status[v$estimator == labels[[type]]],
      "unsupported",
      info = type
    )
    expect_identical(
      exported(s, type),
      "samplyr_error_svrep_conversion_failed",
      info = type
    )
  }
})

# The pools inside a PSU that a draw with replacement selects with certainty
# were checked only for a scalar n = 1. A sample size by stratum,
# `n = c(A = 1, B = 2)` or the same as a table, was called supported, with a
# risk, and the replicate exports rejected it.
test_that("any fixed sample size below a WR certainty PSU is read from the frame", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  labels <- ve_labels[c("JKn", "subbootstrap", "rwyb")]
  exported <- function(s, type) {
    ve_probe(
      s,
      type,
      replicates = 20,
      sized = c("subbootstrap", "rwyb"),
      mute = "samplyr_warning_replicate_certainty_stage_wr"
    )
  }
  m <- c(100, 40, 30, 15, 10, 5)
  registers <- function(a_size, form) {
    psus <- data.frame(psu = 1:6, m = m)
    units <- do.call(
      rbind,
      lapply(1:6, function(p) {
        data.frame(
          psu = p,
          s2 = c(rep("A", if (p == 1) a_size else 3), rep("B", 3))
        )
      })
    )
    units$id <- seq_len(nrow(units))
    units$y <- units$id %% 7 + 1
    if (form == "single") merge(psus, units) else list(psus, units)
  }
  design <- function(take) {
    d <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 5, method = "pps_multinomial", mos = m, certainty_size = 60) |>
      add_stage() |>
      stratify_by(s2)
    switch(
      take,
      vector = draw(d, n = c(A = 1, B = 2)),
      table = draw(d, n = data.frame(s2 = c("A", "B"), n = c(1, 2)))
    )
  }
  checked <- character(0)
  for (take in c("vector", "table")) {
    for (form in c("single", "separate")) {
      for (a_size in c(1, 3)) {
        info <- paste(take, form, "A =", a_size)
        frame <- registers(a_size, form)
        v <- variance_estimators(design(take), frame)
        s <- execute(design(take), frame, seed = 1)
        expect_true(any(s$.certainty_1), info = info)
        for (type in names(labels)) {
          row <- v[v$estimator == labels[[type]], ]
          out <- exported(s, type)
          if (a_size == 3) {
            # One of three units of A in the certain PSU: a singleton.
            expect_identical(
              row$status,
              "unsupported",
              info = paste(info, type)
            )
            expect_identical(
              row$determined_by,
              "frame",
              info = paste(info, type)
            )
            expect_false(identical(out, "ok"), info = paste(info, type))
          } else {
            # A's one unit is selected in full.
            expect_identical(row$status, "supported", info = paste(info, type))
            expect_identical(out, "ok", info = paste(info, type))
          }
        }
        checked <- c(checked, info)
      }
    }
  }
  expect_length(checked, 8L)

  # Two certain PSUs, one area selected in full and two areas subsampled. Only
  # a pool of one selected unit makes a stratum of one unit, so neither is one.
  areas <- function(p, n_areas, units_each) {
    out <- expand.grid(k = seq_len(units_each), a = seq_len(n_areas))
    data.frame(psu = p, ea = paste(p, out$a))
  }
  frame <- rbind(
    areas(1, 1, 2),
    areas(2, 2, 3),
    do.call(rbind, lapply(3:7, areas, n_areas = 2, units_each = 3))
  )
  frame$m <- c(100, 100, 30, 15, 10, 5, 5)[frame$psu]
  frame$id <- seq_len(nrow(frame))
  frame$y <- frame$id %% 5 + 1
  mixed <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_multinomial", mos = m, certainty_size = 60) |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  # Stage 3 samples inside PSU 2's areas, so the replicates treat its stage
  # 2 as drawn with replacement, which the frame shows.
  v <- variance_estimators(mixed, frame)
  s <- suppressWarnings(
    execute(mixed, frame, seed = 1),
    classes = "samplyr_warning_census"
  )
  expect_identical(sort(unique(s$psu[s$.certainty_1])), c(1, 2))
  for (type in names(labels)) {
    row <- v[v$estimator == labels[[type]], ]
    expect_identical(exported(s, type), "ok", info = type)
    if (type == "rwyb") {
      expect_identical(row$status, "supported", info = type)
    } else {
      expect_identical(row$status, "approximate", info = type)
      expect_identical(row$determined_by, "frame", info = type)
      expect_identical(
        row$class,
        "samplyr_warning_replicate_certainty_stage_wr",
        info = type
      )
      expect_warning(
        as_svrepdesign(s, type = type, replicates = replicates_for(type, 20)),
        class = "samplyr_warning_replicate_certainty_stage_wr"
      )
    }
  }
})

# The pool is a census, so it is no singleton, but survey's rescaled
# bootstrap still divides by n - 1 there. The report called it
# approximate.
test_that("a stratum of one unit selected in full is unsupported by the rescaled bootstrap", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(
    id = 1:17,
    h = rep(c("one", "many"), c(1, 16)),
    y = (1:17) %% 5
  )
  designs <- list(
    census = sampling_design() |> stratify_by(h) |> draw(frac = 1),
    beside_sampled = sampling_design() |>
      stratify_by(h) |>
      draw(n = c(one = 1, many = 4))
  )
  for (nm in names(designs)) {
    report <- variance_estimators(designs[[nm]], frame)
    row <- report[report$estimator == "Rescaled bootstrap", ]
    expect_identical(row$status, "unsupported", info = nm)
    expect_identical(
      row$class,
      "samplyr_error_svrep_conversion_failed",
      info = nm
    )
    expect_identical(
      ve_check(nm, designs[[nm]], frame, report = report),
      character(0)
    )
  }
})

test_that("an odd sample size inside a certainty PSU is reported with the stratum of that PSU", {
  skip_if_not_installed("survey")
  # Each certainty PSU is a half-sample stratum of its stage-2 units, so a
  # take of 3 below a census first stage cannot be paired.
  frame <- data.frame(id = 1:48, psu = rep(1:12, each = 4), y = 1:48)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(n = 3)
  v <- variance_estimators(design, frame)
  s <- execute(design, frame, seed = 1)
  for (type in c("BRR", "Fay")) {
    row <- v[v$call == sprintf("as_svrepdesign(x, type = \"%s\")", type), ]
    expect_identical(row$status, "unsupported")
    expect_identical(row$determined_by, "frame")
    expect_identical(row$stage, 2L)
    expect_match(row$note, "a stratum of its stage-2 units", fixed = TRUE)
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  # With the design alone, it depends on the sample, as a risk.
  row <- variance_estimators(design)[5, ]
  expect_identical(row$status, "supported")
  expect_match(row$sample_risk, "Balanced half-samples", fixed = TRUE)
})

test_that("without a frame, a possible certainty PSU above a PPS stage 2 is a risk", {
  design <- ve_designs()$certainty_then_pps
  classes <- "samplyr_warning_replicate_certainty_stage_wr"
  report <- variance_estimators(design)
  for (type in c("JKn", "BRR", "Fay", "bootstrap", "subbootstrap")) {
    row <- report[
      report$call == sprintf('as_svrepdesign(x, type = "%s")', type),
    ]
    expect_false(grepl(classes, row$class %|% "", fixed = TRUE), info = type)
    expect_match(row$sample_risk, classes, fixed = TRUE, info = type)
    expect_match(row$sample_risk, "Pass `frame`", fixed = TRUE, info = type)
  }
  # The frame shows the certainty PSU, so the reading is stated.
  row <- variance_estimators(design, ve_frame())[4, ]
  expect_match(row$class, classes, fixed = TRUE)
  expect_identical(row$determined_by, "frame")
})

# PSU 1 is certain and selects its three areas, each of two units, in full.
# Sampling in the other PSUs' areas once cleared that exemption for
# every certain PSU, and BRR was reported rejected for an odd sample size of 3
# that the export never pairs.
test_that("a certainty PSU selected in full below requires no half-sample pairing", {
  skip_if_slow()
  skip_if_not_installed("survey")
  areas <- function(n_cert) {
    do.call(
      rbind,
      lapply(1:7, function(p) {
        do.call(
          rbind,
          lapply(1:3, function(a) {
            n <- if (p == 1) n_cert else 4
            data.frame(
              psu = p,
              area = paste(p, a),
              id = paste(p, a, seq_len(n)),
              m = if (p == 1) 100 else 10,
              y = seq_len(n) + p + a
            )
          })
        )
      })
    )
  }
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_brewer", mos = m, certainty_size = 60) |>
    add_stage() |>
    cluster_by(area) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2)
  for (type in c("BRR", "Fay")) {
    call <- sprintf('as_svrepdesign(x, type = "%s")', type)
    frame <- areas(2)
    row <- variance_estimators(design, frame)
    row <- row[row$call == call, ]
    s <- execute(design, frame, seed = 1)
    expect_identical(row$status, "approximate", info = type)
    expect_identical(row$class, "samplyr_warning_replicate_wr_first_stage")
    expect_warning(
      as_svrepdesign(s, type = type),
      class = "samplyr_warning_replicate_wr_first_stage"
    )
    # Sampled inside, the certain PSU's three areas are resampled and an odd
    # take of 3 cannot be paired.
    frame <- areas(3)
    row <- variance_estimators(design, frame)
    row <- row[row$call == call, ]
    s <- execute(design, frame, seed = 1)
    expect_identical(row$status, "unsupported", info = type)
    expect_identical(row$stage, 2L)
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  # A stage 3 drawn with replacement leaves the pools below unresolved, so
  # the odd sample size that may need pairing is a risk the export realizes.
  wr <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_brewer", mos = m, certainty_size = 60) |>
    add_stage() |>
    cluster_by(area) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2, method = "srswr")
  frame <- areas(4)
  row <- variance_estimators(wr, frame)
  row <- row[row$call == 'as_svrepdesign(x, type = "BRR")', ]
  expect_false(identical(row$status, "unsupported"))
  expect_match(row$sample_risk, "Balanced half-samples", fixed = TRUE)
  s <- execute(wr, frame, seed = 1)
  expect_error(
    as_svrepdesign(s, type = "BRR"),
    class = "samplyr_error_svrep_conversion_failed"
  )
})

test_that("the units of a pool are checked one by one for sampling below them", {
  # Stage 2 pools: A has a unit selected in full below and one with no stage-3
  # pool, B one unit selected in full below and one sampled, C two sampled.
  view <- list(
    stages = list(
      NULL,
      list(
        units = data.frame(
          unit_id = 1:6,
          pool_id = c("A", "A", "B", "B", "C", "C")
        )
      ),
      list(
        pools = data.frame(
          pool_id = c("a1", "b1", "b2", "c1", "c2"),
          parent_unit = c(1, 3, 4, 5, 6),
          n_target = c(2, 2, 2, 2, 2),
          N = c(2, 2, 4, 4, 4)
        )
      )
    )
  )
  traits <- rep(list(list(kind = "equal_wor", random_size = FALSE)), 3)
  below <- function(census) {
    samplyr:::pool_samples_below(
      view,
      traits,
      from = 2,
      pool_ids = c("A", "B", "C"),
      census = census
    )
  }
  # B is determined only when every unit is selected, so its census is TRUE.
  expect_identical(below(c(FALSE, FALSE, FALSE)), c(FALSE, NA, TRUE))
  expect_identical(below(c(TRUE, TRUE, TRUE)), c(FALSE, TRUE, TRUE))
  # A stage drawn with replacement leaves every pool with a unit above it
  # undetermined, a sample of 2 from 2 included.
  traits[[3]]$kind <- "wr"
  expect_identical(below(c(TRUE, TRUE, TRUE)), c(NA, NA, NA))
})

test_that("a stage-2 stratum with units sampled below and units selected in full below is a risk", {
  # Two of four areas are drawn in each certain PSU, some selected in full and
  # some sampled, so whether a pair has an area sampled below is random.
  frame <- do.call(
    rbind,
    lapply(1:6, function(p) {
      do.call(
        rbind,
        lapply(1:4, function(a) {
          n <- if (a <= 2) 2 else 4
          data.frame(
            psu = p,
            area = paste(p, a),
            id = paste(p, a, seq_len(n)),
            y = a + p
          )
        })
      )
    })
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    cluster_by(area) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  row <- variance_estimators(design, frame)[4, ]
  expect_identical(row$status, "supported")
  expect_match(
    row$sample_risk,
    "samplyr_warning_replicate_certainty_stage_wr",
    fixed = TRUE
  )
  # With every area sampled below, the frame determines it.
  sampled <- frame[!duplicated(frame$area), ]
  sampled <- sampled[rep(seq_len(nrow(sampled)), each = 4), ]
  sampled$id <- seq_len(nrow(sampled))
  row <- variance_estimators(design, sampled)[4, ]
  expect_identical(row$status, "approximate")
  expect_identical(row$determined_by, "frame")
})

# PSUs 1 and 5 are certain and keep one unit below them, a singleton the
# frame shows. The census view of stage 1 kept the allocation, which a
# fraction rejects, so the pools went unread and both rows fell back to
# a risk decided by the design.
test_that("for an allocated first stage drawn with replacement, the pools of its certainty PSUs are still read", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  psus <- data.frame(
    psu = 1:8,
    st = rep(c("A", "B"), each = 4),
    m = c(100, 40, 30, 15, 90, 40, 30, 15)
  )
  units <- do.call(
    rbind,
    lapply(1:8, function(p) {
      data.frame(psu = p, id = paste(p, 1:3), y = 1:3 + p)
    })
  )
  frame <- merge(psus, units)
  by_stratum <- function(...) data.frame(st = c("A", "B"), ...)
  strata <- list(
    none = function(d) stratify_by(d, st),
    proportional = function(d) stratify_by(d, st, alloc = "proportional"),
    equal = function(d) stratify_by(d, st, alloc = "equal"),
    neyman = function(d) {
      stratify_by(d, st, alloc = "neyman", variance = by_stratum(var = c(4, 9)))
    },
    optimal = function(d) {
      stratify_by(
        d,
        st,
        alloc = "optimal",
        variance = by_stratum(var = c(4, 9)),
        cost = by_stratum(cost = c(1, 2))
      )
    },
    importance = function(d) {
      stratify_by(
        d,
        st,
        alloc = "proportional",
        importance = by_stratum(importance = c(3, 5))
      )
    }
  )
  labels <- ve_labels[c("JKn", "rwyb")]
  for (alloc in names(strata)) {
    design <- sampling_design() |>
      add_stage() |>
      strata[[alloc]]() |>
      cluster_by(psu) |>
      draw(
        n = if (alloc == "none") 3 else 6,
        method = "pps_multinomial",
        mos = m,
        certainty_size = 60
      ) |>
      add_stage() |>
      draw(n = 1)
    report <- variance_estimators(design, frame)
    s <- execute(design, frame, seed = 1)
    expect_true(any(s$.certainty_1), info = alloc)
    for (type in names(labels)) {
      row <- report[report$estimator == labels[[type]], ]
      expect_identical(row$status, "unsupported", info = paste(alloc, type))
      expect_identical(row$determined_by, "frame", info = paste(alloc, type))
      expect_error(
        if (type == "rwyb") {
          as_svrepdesign(s, type = type, replicates = 20)
        } else {
          as_svrepdesign(s, type = type)
        },
        class = if (type == "rwyb") {
          "samplyr_error_rwyb_singleton"
        } else {
          "samplyr_error_svrep_conversion_failed"
        },
        info = paste(alloc, type)
      )
    }
  }
})

# Stage 1 takes PSU 1 with certainty and draws two other hits. Its
# stage-2 pools were left unread below the draw with replacement, so
# what the frame fixes there was reported as a risk.
test_that("the pools of a certainty PSU drawn with replacement are read from the frame", {
  skip_if_slow()
  skip_if_not_installed("survey")
  psus <- data.frame(psu = 1:6, m = c(100, 40, 30, 15, 10, 5))
  units <- function(first) {
    do.call(
      rbind,
      lapply(1:6, function(p) {
        n <- if (p == 1) first else 6
        data.frame(
          psu = p,
          id = paste(p, seq_len(n)),
          x = seq_len(n),
          y = seq_len(n) + p
        )
      })
    )
  }
  stage1 <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = m, certainty_size = 50) |>
    add_stage()
  row_of <- function(design, frame, type) {
    r <- variance_estimators(design, frame)
    r[r$call == sprintf('as_svrepdesign(x, type = "%s")', type), ]
  }
  outcome <- function(design, frame, type) {
    s <- execute(design, frame, seed = 1)
    expect_true(any(s$.certainty_1))
    tryCatch(
      {
        as_svrepdesign(s, type = type)
        "ok"
      },
      error = function(e) class(e)[1]
    )
  }
  frame <- merge(psus, units(6))
  # An odd take outside certainty: BRR rejects it.
  odd <- stage1 |> draw(n = 3)
  for (type in c("BRR", "Fay")) {
    row <- row_of(odd, frame, type)
    expect_identical(row$status, "unsupported", info = type)
    expect_identical(row$determined_by, "frame", info = type)
    expect_identical(
      outcome(odd, frame, type),
      "samplyr_error_svrep_conversion_failed"
    )
  }
  # A PPS stage 2 that does not select its pool in full is treated as drawn with
  # replacement inside the certain PSU.
  pps <- stage1 |> draw(n = 2, method = "pps_brewer", mos = x)
  for (type in c("JKn", "BRR")) {
    row <- row_of(pps, frame, type)
    expect_identical(row$status, "approximate", info = type)
    expect_identical(row$determined_by, "frame", info = type)
    expect_identical(row$class, "samplyr_warning_replicate_certainty_stage_wr")
  }
  # PSU 1 has three units, all selected, with nothing below: no pairing.
  whole <- merge(psus, units(3))
  row <- row_of(odd, whole, "BRR")
  expect_identical(row$status, "supported")
  expect_identical(outcome(odd, whole, "BRR"), "ok")
  # A stage 3 drawn with replacement leaves the descendants undetermined.
  areas <- do.call(
    rbind,
    lapply(1:6, function(p) {
      do.call(
        rbind,
        lapply(seq_len(if (p == 1) 3 else 6), function(a) {
          data.frame(
            psu = p,
            area = paste(p, a),
            id = paste(p, a, 1:3),
            y = 1:3 + p + a
          )
        })
      )
    })
  )
  three <- merge(psus, areas)
  wr_below <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = m, certainty_size = 50) |>
    add_stage() |>
    cluster_by(area) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2, method = "srswr")
  row <- row_of(wr_below, three, "BRR")
  expect_false(identical(row$status, "unsupported"))
  expect_match(row$sample_risk, "Balanced half-samples", fixed = TRUE)
  expect_identical(
    outcome(wr_below, three, "BRR"),
    "samplyr_error_svrep_conversion_failed"
  )
})

# Phase 2 drawn inside the one PSU phase 1 drew from four is exported as
# one phase whose stage 1 has that unit. The report used phase 1's rows
# as the frame, where the PSU looked like a census, and called the
# exports supported while they rejected it.
test_that("a composed phase 2 uses the draw of one unit of phase 1", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(psu = rep(1:4, each = 5), id = 1:20, y = 1:20)
  first <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 4)
  }
  within <- sampling_design() |> stratify_by(psu) |> draw(n = 2)
  outcome <- function(s, key) {
    ve_probe(s, key)
  }
  keys <- ve_labels[c(
    "linearization",
    "JK1",
    "JKn",
    "bootstrap",
    "mrbbootstrap",
    "rwyb"
  )]
  phase2 <- execute(within, execute(first(1), frame, seed = 1), seed = 2)
  report <- variance_estimators(phase2)
  for (key in names(keys)) {
    row <- report[report$estimator == keys[[key]], ]
    expected <- if (key == "rwyb") {
      "samplyr_error_rwyb_singleton"
    } else {
      "samplyr_error_export_one_unit"
    }
    expect_identical(row$status, "unsupported", info = key)
    expect_identical(row$class, expected, info = key)
    expect_identical(row$determined_by, "frame", info = key)
    expect_identical(outcome(phase2, key), expected, info = key)
  }
  # Two PSUs in phase 1, and a census of a frame's only PSU, export.
  phase2 <- execute(within, execute(first(2), frame, seed = 1), seed = 2)
  row <- variance_estimators(phase2)[1, ]
  expect_false(identical(row$status, "unsupported"))
  expect_identical(outcome(phase2, "linearization"), "ok")
  single <- data.frame(psu = 1, id = 1:12, y = 1:12)
  whole <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(n = 8)
  phase2 <- execute(
    sampling_design() |> draw(n = 4),
    execute(whole, single, seed = 1),
    seed = 2
  )
  report <- variance_estimators(phase2)
  for (key in c("linearization", "JKn", "rwyb")) {
    expect_identical(
      report$status[report$estimator == keys[[key]]],
      "supported",
      info = key
    )
    expect_identical(outcome(phase2, key), "ok", info = key)
  }
})

# survey builds the phase-2 design, and phase 1's design on phase 2's
# rows. A phase 2 of one unit, or one drawn across the phase-1 PSUs that
# fell in one of them, hit survey's unclassed "only one primary sampling
# unit" while the report called linearization approximate.
test_that("a phase 2 in one primary unit is unsupported with a class", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(psu = rep(1:4, each = 5), id = 1:20, y = 1:20)
  phase1 <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 4),
    frame,
    seed = 1
  )
  linearization <- function(report) {
    report[report$estimator == "Taylor linearization", ]
  }
  refused <- function(phase2, pattern) {
    row <- linearization(variance_estimators(phase2))
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, "samplyr_error_export_one_unit")
    err <- expect_error(
      suppressWarnings(
        as_svydesign(phase2),
        classes = "samplyr_warning_twophase_across_units"
      ),
      class = "samplyr_error_export_one_unit"
    )
    expect_match(conditionMessage(err), pattern, fixed = TRUE)
  }
  one <- sampling_design() |> draw(n = 1)
  row <- linearization(variance_estimators(one, phase1))
  expect_identical(row$status, "unsupported")
  expect_identical(row$determined_by, "design")
  refused(execute(one, phase1, seed = 2), "Phase 2 has a single primary unit")

  three <- sampling_design() |> draw(n = 3)
  row <- linearization(variance_estimators(three, phase1))
  expect_match(row$sample_risk, "samplyr_error_export_one_unit", fixed = TRUE)
  seeds <- 2:13
  landed <- vapply(
    seeds,
    function(seed) {
      length(unique(execute(three, phase1, seed = seed)$psu))
    },
    integer(1)
  )
  expect_true(any(landed == 1L) && any(landed == 2L))
  refused(
    execute(three, phase1, seed = seeds[which(landed == 1L)[1]]),
    "are in a single phase-1 primary unit"
  )
  spread <- execute(three, phase1, seed = seeds[which(landed == 2L)[1]])
  expect_false(identical(
    linearization(variance_estimators(spread))$status,
    "unsupported"
  ))
  expect_s3_class(
    suppressWarnings(
      as_svydesign(spread),
      classes = "samplyr_warning_twophase_across_units"
    ),
    "twophase2"
  )
  # A draw larger than any phase-1 PSU cannot fall in one: no risk.
  row <- linearization(variance_estimators(
    sampling_design() |> draw(n = 6),
    phase1
  ))
  expect_false(grepl("samplyr_error_export_one_unit", row$sample_risk %|% ""))
})

# The two rejections applied only to a phase without strata. survey rejects one
# primary unit in total with strata too, so its unclassed error reached the user
# while the report called linearization approximate.
test_that("strata do not change the rule on a phase 2 in one primary unit", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- expand.grid(id = 1:6, psu = 1:4, h = c("a", "b"))
  frame$one <- "all"
  frame$sex <- rep(1:2, length.out = nrow(frame))
  frame$y <- 50 + seq_len(nrow(frame)) %% 7
  first <- list(
    none = sampling_design() |> add_stage() |> cluster_by(h, psu),
    one = sampling_design() |>
      add_stage() |>
      stratify_by(one) |>
      cluster_by(h, psu),
    two = sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(psu)
  )
  second <- list(
    plain = sampling_design() |> draw(n = 2),
    frac = sampling_design() |> draw(frac = 0.2),
    single = sampling_design() |> stratify_by(one) |> draw(n = 1),
    by_sex = sampling_design() |> stratify_by(sex) |> draw(n = 1)
  )
  class <- "samplyr_error_export_one_unit"
  linearization <- function(report) {
    report[report$estimator == "Taylor linearization", ]
  }
  refused <- character(0)
  for (i in names(first)) {
    phase1 <- first[[i]] |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 5) |>
      execute(frame, seed = 4)
    for (j in names(second)) {
      before <- linearization(variance_estimators(second[[j]], phase1))
      for (seed in 11:22) {
        label <- paste(i, j, seed)
        phase2 <- execute(second[[j]], phase1, seed = seed)
        # Counted on the selected rows, not with the package's rule.
        one_unit <- nrow(unique(as.data.frame(phase2)[c("h", "psu")])) == 1L
        after <- linearization(variance_estimators(phase2))
        exported <- tryCatch(
          suppressWarnings(as_svydesign(phase2)),
          error = function(e) e
        )
        expect_identical(inherits(exported, class), one_unit, info = label)
        expect_identical(inherits(exported, "error"), one_unit, info = label)
        expect_identical(after$class %in% class, one_unit, info = label)
        if (one_unit) {
          expect_identical(after$status, "unsupported", info = label)
          notice <- if (j == "single") before$class else before$sample_risk
          expect_match(notice, class, fixed = TRUE, info = label)
          refused <- union(refused, paste(i, j))
        }
      }
    }
  }
  expect_true(all(
    c("one plain", "two plain", "one frac", "two single", "two by_sex") %in%
      refused
  ))
})

# The notice before phase 2 is drawn compares the size of each phase-2 stratum
# with the units of each phase-1 unit.
test_that("a phase 2 that must reach two primary units has no notice", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_export_one_unit"
  # Each PSU has 4 rows of sex 1 and 1 row of sex 2.
  frame <- data.frame(
    h = "all",
    psu = rep(1:4, each = 5),
    sex = rep(c(1, 1, 1, 1, 2), 4),
    y = 1:20
  )
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  notice <- function(design) {
    report <- variance_estimators(design, phase1)
    row <- report[report$estimator == "Taylor linearization", ]
    grepl(class, paste(row$class, row$sample_risk), fixed = TRUE)
  }
  by_sex <- sampling_design() |> stratify_by(sex)
  expect_true(notice(by_sex |> draw(n = c(`1` = 4, `2` = 1))))
  expect_false(notice(by_sex |> draw(n = c(`1` = 5, `2` = 1))))
  expect_false(notice(by_sex |> draw(n = c(`1` = 1, `2` = 2))))
  # The order of the names does not change the stratum of a size.
  expect_true(notice(by_sex |> draw(n = c(`2` = 1, `1` = 4))))
  expect_true(notice(sampling_design() |> draw(n = 5)))
  expect_false(notice(sampling_design() |> draw(n = 6)))
  # Sex 2 has one row, so a sample size of 3 selects that row only.
  frame$sex <- c(2, rep(1, 19))
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1)
  expect_true(notice(by_sex |> draw(n = c(`1` = 2, `2` = 3))))
})

# Phase 1 hits a frame's only PSU once with replacement, so its stage
# weight is 1, an expected hit, with no certainty recorded. The report treated
# that weight as a census of the PSU and called a composed phase 2
# supported, while the export rejects its single primary unit.
test_that("a single hit with replacement is not certainty for the one-unit check", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  one_psu <- data.frame(psu = 1, id = 1:12, m = 5, y = 1:12)
  four_psus <- data.frame(psu = rep(1:4, each = 5), id = 1:20, m = 5, y = 1:20)
  within <- sampling_design() |> draw(n = 4)
  first <- function(...) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(...) |>
      add_stage() |>
      draw(n = 4)
  }
  outcome <- function(s, type) {
    ve_probe(s, type, sized = "rwyb")
  }
  keys <- ve_labels[c("linearization", "JK1", "JKn", "rwyb")]
  check <- function(label, design1, frame, expected) {
    phase1 <- execute(design1, frame, seed = 1)
    phase2 <- execute(within, phase1, seed = 2)
    by_sample <- variance_estimators(phase2)
    by_design <- variance_estimators(within, phase1)
    for (type in names(expected)) {
      row <- by_sample[by_sample$estimator == keys[[type]], ]
      info <- paste(label, type)
      expect_identical(
        row$status,
        by_design$status[
          by_design$estimator == keys[[type]]
        ],
        info = info
      )
      expect_identical(outcome(phase2, type), expected[[type]], info = info)
      if (expected[[type]] == "ok") {
        expect_false(identical(row$status, "unsupported"), info = info)
      } else {
        expect_identical(row$status, "unsupported", info = info)
        expect_identical(row$class, expected[[type]], info = info)
        if (expected[[type]] %in% refused) {
          expect_identical(row$determined_by, "frame", info = info)
        }
      }
    }
  }
  refused <- c(
    linearization = "samplyr_error_export_one_unit",
    rwyb = "samplyr_error_rwyb_singleton"
  )
  # One hit, weight 1, no recorded certainty: rejected as the export rejects.
  check("srswr one hit", first(n = 1, method = "srswr"), one_psu, refused)
  check(
    "multinomial one hit",
    first(n = 1, method = "pps_multinomial", mos = m),
    one_psu,
    refused
  )
  # One hit with a weight above 1 keeps its rejection.
  check("srswr one of four", first(n = 1, method = "srswr"), four_psus, refused)
  # A census of the only PSU, and a recorded certainty, export. The census
  # makes the first stage stratified, which JK1 rejects.
  check(
    "srs census",
    first(frac = 1),
    one_psu,
    c(
      linearization = "ok",
      JKn = "ok",
      rwyb = "ok",
      JK1 = "samplyr_error_svrep_conversion_failed"
    )
  )
  check(
    "recorded certainty",
    first(n = 1, method = "pps_multinomial", mos = m, certainty_size = 1),
    one_psu,
    c(linearization = "ok", JKn = "ok")
  )
  # Two hits of the one PSU are two draws. A phase 2 over both keeps the
  # two-phase route, which rejects phase 1 with replacement above a stage.
  check(
    "srswr two hits",
    first(n = 2, method = "srswr"),
    one_psu,
    c(linearization = "samplyr_error_twophase_stage_probs")
  )
  # A genuine two-phase sample whose phase 1 is a census of the only PSU
  # keeps its own rejection and its certainty wording.
  frame <- data.frame(psu = 1, id = 1:12, g = rep(c("a", "b"), 6), y = 1:12)
  phase1 <- execute(first(frac = 1), frame, seed = 1)
  phase2 <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 2),
    phase1,
    seed = 2
  )
  row <- variance_estimators(phase2)[1, ]
  expect_identical(row$class, "samplyr_error_export_one_unit")
  expect_match(row$note, "selected with certainty", fixed = TRUE)
  expect_error(as_svydesign(phase2), class = "samplyr_error_export_one_unit")
})

test_that("the joint route of a constrained unequal-probability stage is unsupported", {
  frame <- data.frame(
    id = 1:60,
    x1 = (1:60 %% 7) / 7,
    x2 = (1:60 %% 11) / 11,
    mos = (1:60 %% 9) + 5,
    region = rep(c("a", "b", "c"), 20)
  )
  joint <- function(design) {
    rows <- variance_estimators(design, frame)
    rows$status[rows$estimator == "Linearization, joint probabilities"]
  }
  constrained <- list(
    lpm2 = sampling_design() |>
      draw(n = 10, method = "lpm2", mos = mos, spread = c(x1, x2)),
    scps = sampling_design() |>
      draw(n = 10, method = "scps", mos = mos, spread = c(x1, x2)),
    cube = sampling_design() |>
      draw(n = 12, method = "cube", mos = mos, aux = c(x1, bound(region)))
  )
  for (name in names(constrained)) {
    expect_identical(joint(constrained[[name]]), "unsupported", info = name)
    sample <- execute(constrained[[name]], frame, seed = 1)
    expect_error(
      joint_expectation(sample, frame),
      class = "samplyr_error_joint_method_unsupported",
      info = name
    )
  }
  equal <- sampling_design() |>
    draw(n = 10, method = "lpm2", spread = c(x1, x2))
  expect_identical(joint(equal), "not_applicable")
})

test_that("with a phase 1 selected in full, the export uses the method of phase 2", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:60, y = (1:60 * 7) %% 13)
  phase1 <- execute(
    sampling_design() |> draw(frac = 1, method = "systematic"),
    frame,
    seed = 1
  )
  phase2 <- execute(sampling_design() |> draw(n = 20), phase1, seed = 2)
  expect_no_warning(svy <- as_svydesign(phase2))
  rows <- variance_estimators(phase2)
  expect_identical(
    rows$status[rows$estimator == "Taylor linearization"],
    "supported"
  )
  # Phase 2 is a simple random sample of the population (closed form).
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    sqrt(60^2 * (1 - 20 / 60) * stats::var(phase2$y) / 20),
    tolerance = 1e-12
  )
})

test_that("a draw of one above a later stage is a multistage bootstrap risk", {
  skip_if_not_installed("survey")
  row <- function(report) {
    report[report$call == "as_svrepdesign(x, type = \"mrbbootstrap\")", ]
  }
  frame <- data.frame(psu = 1L, y = 1:12)
  one <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 5)
  ex_ante <- row(variance_estimators(one))
  expect_identical(ex_ante$status, "supported")
  expect_match(
    ex_ante$sample_risk,
    "A unit drawn alone at stage 1 is selected with certainty",
    fixed = TRUE
  )
  expect_match(
    ex_ante$sample_risk,
    "samplyr_error_svrep_conversion_failed",
    fixed = TRUE
  )
  # The frame shows the pool contains that one unit, which the export rejects.
  settled <- row(variance_estimators(one, frame))
  expect_identical(settled$status, "unsupported")
  expect_identical(settled$class, "samplyr_error_svrep_conversion_failed")
  sample <- execute(one, frame, seed = 2)
  expect_error(
    as_svrepdesign(sample, type = "mrbbootstrap"),
    class = "samplyr_error_svrep_conversion_failed"
  )
  # A pool of two units, or a draw of one at the last stage, has no certainty
  # unit, and a draw of one per pool is a stratum of one the bootstrap rejects.
  pairs <- data.frame(psu = 1:4, g = rep(1:2, each = 2))
  strat <- sampling_design() |>
    stratify_by(g) |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
  strat_row <- row(variance_estimators(strat, pairs))
  expect_identical(strat_row$status, "unsupported")
  expect_match(
    strat_row$note,
    "At stage 1, 2 strata have a single unit",
    fixed = TRUE
  )
  expect_false(grepl("drawn alone", strat_row$sample_risk))
  last <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  expect_false(grepl("drawn alone", row(variance_estimators(last))$sample_risk))
})

# The report computed the sample size of a random-size draw from the frame, so
# it called one realized unit supported and warned of strata of one unit, which
# survey's diagonal Poisson variance never uses.
test_that("the units of a realized Poisson sample are counted as in survey's Poisson design", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  small <- data.frame(id = 1:12, h = rep(c("a", "b", "c"), 4), y = 1:12)
  seek <- function(design, keep) {
    for (seed in 1:200) {
      s <- tryCatch(
        execute(design, small, seed = seed),
        error = function(e) NULL
      )
      if (!is.null(s) && keep(s)) {
        return(s)
      }
    }
    stop("No seed gave the sample its premise.")
  }
  one <- seek(
    sampling_design() |> draw(frac = 0.1, method = "bernoulli"),
    function(s) nrow(s) == 1L
  )
  row <- variance_estimators(one)[1, ]
  expect_identical(row$status, "unsupported")
  expect_identical(row$class, "samplyr_error_export_one_unit")
  expect_identical(row$determined_by, "sample")
  expect_match(row$note, "fay_gen_rep", fixed = TRUE)
  expect_error(as_svydesign(one), class = "samplyr_error_export_one_unit")
  expect_s3_class(as_svrepdesign(one, type = "fay_gen_rep"), "svyrep.design")

  per_stratum <- seek(
    sampling_design() |>
      stratify_by(h) |>
      draw(frac = 0.3, method = "bernoulli"),
    function(s) nrow(s) == 3L && all(table(s$h) == 1L)
  )
  row <- variance_estimators(per_stratum)[1, ]
  expect_identical(row$status, "supported")
  expect_identical(row$sample_risk, NA_character_)
  expect_no_warning(
    svy <- as_svydesign(per_stratum),
    class = "samplyr_warning_lonely_psu"
  )
  # Poisson sampling: V(total) = sum over sampled units of (1 - pi) y^2 / pi^2.
  pi <- 1 / per_stratum$.weight
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, svy))),
    sum((1 - pi) * per_stratum$y^2 / pi^2)
  )
})

# survey's Poisson design calls svydesign() again without nest, so it
# rejects one primary unit even within a stratum. The report called the
# sample supported and the export raised survey's unclassed error.
test_that("one realized Poisson unit across declared strata is unsupported by class", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- data.frame(
    h = rep(c("a", "b"), each = 2L),
    u = c(0.1, 0.9, 0.9, 0.8),
    m = 1:4,
    y = c(3, 5, 7, 9)
  )
  bernoulli <- sampling_design() |>
    stratify_by(h) |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  poisson <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 1, mos = m, method = "pps_poisson", prn = u, on_empty = "silent")
  # Without a frame digest the sample's rows give the realized count. The
  # report called such a sample supported while the export stopped.
  for (design in list(bernoulli, poisson)) {
    for (digest in c("full", "summary", "none")) {
      one <- execute(design, frame, frame_digest = digest)
      expect_identical(one$y, 3)
      row <- variance_estimators(one)[1, ]
      expect_identical(row$status, "unsupported")
      expect_identical(row$class, "samplyr_error_export_one_unit")
      expect_identical(row$determined_by, "sample")
      expect_false(grepl("can select a single primary unit", row$sample_risk))
      expect_error(as_svydesign(one), class = "samplyr_error_export_one_unit")
    }
  }
  # Two realized units without a digest stay supported, and export.
  two <- sampling_design() |>
    stratify_by(h) |>
    draw(frac = 0.5, method = "bernoulli", prn = v, on_empty = "silent") |>
    execute(transform(frame, v = c(0.1, 0.9, 0.2, 0.8)), frame_digest = "none")
  expect_identical(nrow(two), 2L)
  expect_identical(variance_estimators(two)$status[1], "supported")
  expect_s3_class(as_svydesign(two), "pps")
  # Poisson variance of the one unit: (1 - pi) y^2 / pi^2 at pi = 1/2.
  one <- execute(bernoulli, frame)
  rep <- as_svrepdesign(one, type = "fay_gen_rep")
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, rep))), 18)
})

test_that("for a random-size first stage, the risk of one unit is listed before the draw", {
  frame <- data.frame(
    h = rep(c("a", "b"), each = 4L),
    m = c(1, 1, 1, 1, 1, 1, 1, 50),
    y = 3
  )
  rows <- c("Taylor linearization", "Random groups")
  risk_of <- function(design, ...) {
    r <- variance_estimators(design, ...)
    r <- r[match(rows, r$estimator), ]
    expect_identical(r$status, c("supported", "supported"))
    grepl("random size and can select a single primary unit", r$sample_risk)
  }
  bernoulli <- sampling_design() |>
    stratify_by(h) |>
    draw(frac = 0.25, method = "bernoulli")
  expect_identical(risk_of(bernoulli), c(TRUE, TRUE))
  expect_identical(risk_of(bernoulli, frame), c(TRUE, TRUE))
  taylor <- variance_estimators(bernoulli, frame)
  taylor <- taylor[taylor$estimator == rows[1], ]
  expect_match(taylor$sample_risk, "fay_gen_rep", fixed = TRUE)
  # A certainty unit joins every draw, so one unit outside it is no risk.
  poisson <- sampling_design() |>
    draw(frac = 0.25, method = "pps_poisson", mos = m, certainty_size = 50)
  expect_identical(risk_of(poisson, frame), c(FALSE, FALSE))
  # Without the threshold the unit of size 50 still has probability 1.
  expect_identical(
    risk_of(
      sampling_design() |> draw(frac = 0.25, method = "pps_poisson", mos = m),
      frame
    ),
    c(FALSE, FALSE)
  )
  plain <- sampling_design() |>
    draw(frac = 0.25, method = "pps_poisson", mos = y)
  expect_identical(risk_of(plain, frame), c(TRUE, TRUE))
  # A fixed-size first stage has no such risk.
  expect_identical(
    risk_of(sampling_design() |> draw(n = 2), frame),
    c(FALSE, FALSE)
  )
})

## A single primary unit in total

one_psu_frame <- function() {
  data.frame(
    h = "a",
    region = rep(c("a", "b"), each = 12L),
    psu = rep(1:4, each = 6L),
    # Labels restart in each region.
    label = rep(c(1, 2, 1, 2), each = 6L),
    g = rep(c("u", "v"), 12L),
    m = 5,
    y = (1:24)^1.5
  )
}

# The first stage of `stratum`, then 3 elements per primary unit.
one_psu_design <- function(stratum, unit, ...) {
  sampling_design() |>
    add_stage() |>
    stratify_by({{ stratum }}) |>
    cluster_by({{ unit }}) |>
    draw(...) |>
    add_stage() |>
    draw(n = 3)
}

quiet_lonely <- function(expr) {
  suppressMessages(
    suppressWarnings(expr, classes = "samplyr_warning_lonely_psu"),
    classes = "samplyr_message_singleton_pool"
  )
}

# One primary unit drawn in the only stratum was exported. Its standard error
# omitted the variance between primary units.
test_that("one primary unit drawn in a single stratum is refused and reported", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- one_psu_frame()
  refused <- "samplyr_error_export_one_unit"
  elements <- sampling_design() |> stratify_by(h) |> draw(n = 1)
  later <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage() |>
    stratify_by(g) |>
    draw(n = 2)
  designs <- list(
    srswor = one_psu_design(h, psu, n = 1),
    srswr = one_psu_design(h, psu, n = 1, method = "srswr"),
    brewer = one_psu_design(h, psu, n = 1, method = "pps_brewer", mos = m),
    elements = elements,
    later = later
  )
  for (name in names(designs)) {
    one <- quiet_lonely(execute(designs[[name]], frame, seed = 1))
    for (lonely in c("fail", "adjust")) {
      withr::local_options(survey.lonely.psu = lonely)
      expect_error(quiet_lonely(as_svydesign(one)), class = refused)
      expect_error(
        quiet_lonely(as_svrepdesign(one, type = "JKn")),
        class = refused
      )
    }
    expect_error(quiet_lonely(as_svydesign(one, nest = FALSE)), class = refused)
    expect_error(quiet_lonely(as_svydesign(one, stages = 1)), class = refused)
    for (report in list(
      variance_estimators(one),
      variance_estimators(designs[[name]], frame)
    )) {
      expect_identical(report$status[1], "unsupported", info = name)
      expect_identical(report$class[1], refused, info = name)
    }
  }
})

test_that("a certain primary unit and one primary unit per stratum are exported", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "adjust")
  frame <- one_psu_frame()
  # Oracle: the SRS variance of 3 of the 6 elements of the only primary unit.
  only <- frame[frame$psu == 1L, ]
  sure <- execute(one_psu_design(h, psu, n = 1), only, seed = 1)
  est <- survey::svytotal(~y, as_svydesign(sure))
  expect_equal(
    as.vector(survey::SE(est))^2,
    6^2 * (1 - 3 / 6) * stats::var(sure$y) / 3
  )
  expect_identical(variance_estimators(sure)$status[1], "supported")

  # Labels restart in each region, so seeds give equal and distinct labels.
  design <- one_psu_design(region, label, n = 1)
  labels <- integer(0)
  for (seed in 1:8) {
    two <- quiet_lonely(execute(design, frame, seed = seed))
    labels <- c(labels, length(unique(two$label)))
    expect_s3_class(quiet_lonely(as_svydesign(two)), "survey.design")
    expect_identical(variance_estimators(two)$status[1], "supported")
  }
  expect_setequal(labels, 1:2)
})

test_that("a phase 1 of one primary unit in a stratum is refused by class", {
  skip_if_not_installed("survey")
  frame <- one_psu_frame()
  refused <- "samplyr_error_export_one_unit"
  within <- sampling_design() |> draw(n = 2)
  across <- sampling_design() |> stratify_by(g) |> draw(n = 1)
  check <- function(phase2, wording) {
    err <- expect_error(quiet_lonely(as_svydesign(phase2)), class = refused)
    expect_match(conditionMessage(err), wording, fixed = TRUE)
    row <- variance_estimators(phase2)[1, ]
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, refused)
  }
  drawn <- quiet_lonely(execute(one_psu_design(h, psu, n = 1), frame, seed = 6))
  check(execute(within, drawn, seed = 2), "not selected with certainty")
  check(execute(across, drawn, seed = 2), "not selected with certainty")
  # survey's two-phase design also rejects a single certain unit.
  sure <- execute(
    one_psu_design(h, psu, n = 1),
    frame[frame$psu == 1L, ],
    seed = 6
  )
  check(execute(across, sure, seed = 2), "unit, selected with certainty")

  # One hit in each of two strata is two units, although both are hit 1.
  hits <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 1, method = "srswr")
  phase1 <- quiet_lonely(execute(hits, frame, seed = 1))
  expect_identical(phase1$.draw_1, c(1L, 1L))
  row <- variance_estimators(execute(within, phase1, seed = 2))[1, ]
  expect_false(identical(row$class, refused))
})

## What determines a row without a frame

test_that("no row is determined by the frame when no frame is given", {
  shapes <- list(
    one = function(m, mos) {
      sampling_design() |>
        stratify_by(region) |>
        draw(n = 2, method = m, mos = !!mos)
    },
    two = function(m, mos) {
      sampling_design() |>
        add_stage() |>
        stratify_by(region) |>
        cluster_by(ea_id) |>
        draw(n = 2, method = m, mos = !!mos) |>
        add_stage() |>
        draw(n = 4)
    },
    low = function(m, mos) {
      sampling_design() |>
        add_stage() |>
        cluster_by(ea_id) |>
        draw(n = 4) |>
        add_stage() |>
        draw(n = 2, method = m, mos = !!mos)
    }
  )
  checked <- character(0)
  for (m in builtin_methods) {
    mos <- if (grepl("pps|cube|balanced|sps", m)) rlang::sym("households")
    for (shape in names(shapes)) {
      design <- tryCatch(shapes[[shape]](m, mos), error = function(e) NULL)
      if (is.null(design)) {
        next
      }
      # A design rejected by variance_estimators() has no rows to determine.
      report <- tryCatch(
        variance_estimators(design),
        samplyr_error = function(e) NULL
      )
      if (is.null(report)) {
        next
      }
      expect_false(
        any(report$determined_by == "frame"),
        label = paste(m, shape)
      )
      checked <- c(checked, paste(m, shape))
    }
  }
  expect_true(all(
    c("systematic one", "pps_systematic two", "pps_systematic_mr low") %in%
      checked
  ))
  expect_gte(length(checked), 40L)
})

## The generalized replication rows of a two-phase sample were unsupported
## whenever phase 2 clustered an unclustered phase 1, also when each
## phase-2 cluster is one phase-1 element, as in the ?as_svydesign example,
## which as_svrepdesign() exports.
test_that("the two-phase replication rows follow the phase-1 rows a cluster holds", {
  skip_if_slow()
  skip_if_not_installed("survey")
  phase1 <- sampling_design() |> draw(n = 200) |> execute(bfa_eas, seed = 42)
  cases <- list(
    one_element = sampling_design() |>
      stratify_by(region) |>
      cluster_by(ea_id) |>
      draw(frac = 0.5),
    several = sampling_design() |> cluster_by(province) |> draw(n = 10)
  )
  for (name in names(cases)) {
    p2 <- suppressWarnings(execute(cases[[name]], phase1, seed = 43))
    report <- variance_estimators(p2)
    for (type in c("gen_boot", "fay_gen_rep")) {
      row <- report[grepl(paste0('"', type, '"'), report$call), ]
      export <- function() {
        suppressWarnings(as_svrepdesign(p2, type = type))
      }
      if (name == "one_element") {
        expect_identical(row$status, "supported", label = paste(name, type))
        expect_s3_class(export(), "svyrep.design")
      } else {
        expect_identical(row$status, "unsupported", label = paste(name, type))
        expect_error(export(), class = "samplyr_error_genrep_unsupported")
      }
    }
  }
})

test_that("the report of a Poisson draw of one unit reads the unit selected", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:4, size = c(100, 10, 1, 1), y = 1:4)
  certain <- sampling_design() |>
    draw(n = 3, method = "pps_poisson", mos = size)
  # Only unit 1 has a probability of 1.
  for (digest in c("none", "summary", "full")) {
    lone <- function(seed) {
      suppressWarnings(execute(
        certain,
        frame,
        seed = seed,
        frame_digest = digest
      ))
    }
    s <- lone(1)
    expect_identical(s$id, 1L)
    expect_equal(s$.weight, 1)
    row <- suppressMessages(variance_estimators(s))[1, ]
    expect_identical(row$status, "supported", info = digest)
    svy <- as_svydesign(s)
    expect_equal(as.numeric(survey::SE(survey::svytotal(~y, svy))), 0)
    expect_null(ve_disagreement(row, ve_outcome("linearization", s, frame)))

    sampled <- sampling_design() |>
      draw(frac = 0.25, method = "bernoulli", on_empty = "silent")
    seeds <- Filter(
      function(i) nrow(execute(sampled, frame, seed = i)) == 1L,
      1:20
    )
    one <- execute(sampled, frame, seed = seeds[1], frame_digest = digest)
    row <- suppressMessages(variance_estimators(one))[1, ]
    expect_identical(row$status, "unsupported", info = digest)
    expect_error(as_svydesign(one), class = "samplyr_error_export_one_unit")
  }
})

test_that("the joint row names the stage without joint probabilities", {
  skip_if_not_installed("survey")
  frame <- expand.grid(hh = 1:20, ea = 1:24)
  frame$size <- 5 + frame$ea %% 6
  frame$u <- frame$hh %% 5
  frame$v <- frame$hh %% 7
  second <- list(
    lpm2 = function(d, n) draw(d, n = n, method = "lpm2", spread = c(u, v)),
    cube_wr = function(d, n) draw(d, n = n, method = "cube_wr", aux = u),
    srswor = function(d, n) draw(d, n = n)
  )
  for (method in names(second)) {
    # With one household per EA, the matrix has one row per EA.
    for (n in c(1, 4)) {
      design <- sampling_design() |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 6, method = "pps_brewer", mos = size) |>
        add_stage() |>
        second[[method]](n)
      s <- suppressWarnings(execute(design, frame, seed = 3))
      info <- paste(method, n)
      outcome <- ve_outcome("joint", s, frame)
      for (x in list(s, design)) {
        report <- suppressMessages(variance_estimators(x, frame = frame))
        row <- report[grepl("joint", report$estimator), ]
        expect_null(ve_disagreement(row, outcome), label = info)
        if (method != "srswor") {
          expect_identical(
            outcome$error,
            "samplyr_error_joint_method_unsupported"
          )
          expect_identical(row$stage, 2L, label = info)
        }
      }
    }
  }
})
