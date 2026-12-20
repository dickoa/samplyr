test_that("reserved dots reject unexpected arguments", {
  design <- sampling_design() |>
    draw(n = 3)
  sample <- execute(
    design,
    data.frame(id = 1:10),
    seed = 1,
    frame_digest = "none"
  )
  plain <- tibble::as_tibble(sample)

  expect_error(
    print(design, unexpected = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    summary(sample, unexpected = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    as_tbl_sample(sample, unexpected = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    as_tbl_sample(plain, unexpected = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  # write_design() uses the package's own guard, so a near miss is named.
  expect_error(
    write_design(design, withr::local_tempfile(), unexpected = TRUE),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    write_design(design, withr::local_tempfile(), prettyy = TRUE),
    "Did you mean.*pretty",
    class = "samplyr_error_unknown_argument"
  )
})

test_that("execute() names each of its arguments when it is misspelled", {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 1)
  frame <- data.frame(ea = rep(1:4, each = 2), size = 2)
  s1 <- execute(design, frame, stages = 1, seed = 1)
  args <- setdiff(names(formals(execute)), c(".data", "..."))
  expect_identical(
    args,
    c(
      "stages",
      "seed",
      "panels",
      "panel_stage",
      "small_pool",
      "reps",
      "period",
      "subround",
      "response_status",
      "unit_size",
      "frame_digest"
    )
  )
  # The value is never evaluated, so a bare column name is safe.
  for (arg in args) {
    near <- paste0(arg, "s")
    for (data in list(design, s1)) {
      call <- rlang::call2("execute", data, frame, !!near := quote(size))
      expect_error(
        eval(call),
        paste0("Did you mean `", arg, "`"),
        class = "samplyr_error_unknown_argument",
        info = arg
      )
    }
  }
  # A short frame label is a label, not a near miss of an argument.
  for (label in c("eas", "hh", "ea", "id", "psu")) {
    call <- rlang::call2(
      "execute",
      design,
      !!label := frame,
      stages = 1,
      seed = 1
    )
    expect_identical(eval(call)$ea, s1$ea, info = label)
  }
})

## Forwarded dots: the export verbs pass `...` to survey, so an argument
## that neither side owns must be an error by name rather than passed on.

dots_cluster_sample <- function(seed = 1) {
  frame <- withr::with_seed(seed, {
    data.frame(
      psu = rep(seq_len(40), each = 5),
      id = seq_len(200),
      y = stats::rnorm(200),
      stratum = rep(c("a", "b"), each = 100)
    )
  })
  sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(psu) |>
    draw(n = 6) |>
    execute(frame, seed = seed)
}

test_that("as_svydesign() stops with an error on a misspelled argument", {
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  expect_error(
    as_svydesign(s, nes = FALSE),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(s, methodd = "full"),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(s, nes = FALSE),
    "Did you mean.*nest",
    class = "samplyr_error_unknown_argument"
  )
})

test_that("as_svydesign() forwards what survey::svydesign() accepts", {
  skip_if_slow()
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  expect_s3_class(as_svydesign(s), "survey.design")
  expect_s3_class(as_svydesign(s, nest = FALSE), "survey.design")
  expect_s3_class(as_svydesign(s, variables = ~y), "survey.design")
  expect_s3_class(as_svydesign(s, check.strata = FALSE), "survey.design")
})

test_that("as_svydesign() stops with an error on a name neither it nor survey owns", {
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  expect_error(
    as_svydesign(s, zzz = 1),
    "survey::svydesign",
    class = "samplyr_error_unknown_argument"
  )
  # A stray name is read without being forced.
  expect_error(
    as_svydesign(s, nes = stop("must not be evaluated")),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("the export verbs stop with an error on an argument samplyr derives", {
  skip_if_slow()
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  # The name is survey's, so "unknown" would be the wrong report.
  for (arg in samplyr:::svydesign_derived_args) {
    call_args <- list(s)
    call_args[[arg]] <- ~y
    expect_error(
      do.call(as_svydesign, call_args),
      class = "samplyr_error_derived_argument"
    )
  }
  expect_error(
    as_svrepdesign(s, design = "x"),
    class = "samplyr_error_derived_argument"
  )

  # A stray `data = frame` is not evaluated before the message.
  expect_error(
    as_svydesign(s, ids = stop("must not be evaluated")),
    class = "samplyr_error_derived_argument"
  )
  expect_error(
    as_svrepdesign(s, design = stop("must not be evaluated")),
    class = "samplyr_error_derived_argument"
  )

  cnd <- tryCatch(as_svydesign(s, strata = ~y), error = function(e) e)
  expect_identical(cnd$argument, "strata")
  expect_match(conditionMessage(cnd), "samplyr derives")
  # One class for the whole category, for any argument in error.
  expect_identical(
    class(tryCatch(as_svrepdesign(s, design = 1), error = function(e) e))[1:2],
    c("samplyr_error_derived_argument", "samplyr_error")
  )

  # `pps` stays the documented route to an exact PPS variance.
  expect_s3_class(
    as_svydesign(s, pps = NULL),
    "survey.design"
  )

  # A near miss of a derived name is unknown but names what was meant.
  expect_error(
    as_svydesign(s, strat = ~y),
    "Did you mean.*strata",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(s, strat = ~y),
    "samplyr derives it",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(s, dat = 1),
    "Did you mean.*data",
    class = "samplyr_error_unknown_argument"
  )

  # `fps` is one edit from both the accepted `pps` and the derived `fpc`.
  expect_error(
    as_svydesign(s, fps = 1),
    "Did you mean.*pps",
    class = "samplyr_error_unknown_argument"
  )
  expect_false(grepl(
    "samplyr derives it",
    conditionMessage(tryCatch(
      as_svydesign(s, fps = 1),
      error = function(e) e
    ))
  ))
})

test_that("a two-phase export stops with an error on the arguments twophase() derives", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("tidyr")

  frame <- data.frame(site = seq_len(40))
  design <- sampling_design() |>
    add_stage("Sites") |>
    cluster_by(site) |>
    draw(frac = 0.5) |>
    add_stage("People") |>
    cluster_by(person) |>
    draw(n = 2)
  stage1 <- execute(design, frame, stages = 1, seed = 1)
  listing <- tidyr::expand_grid(site = stage1$site, person = seq_len(5))
  phase2 <- suppressWarnings(
    execute(design, stage1, listing, seed = 2),
    classes = "samplyr_warning_same_design_frame"
  )

  # twophase() takes `id` where svydesign() takes `ids`, and owns `subset`.
  for (arg in samplyr:::twophase_derived_args) {
    call_args <- list(phase2, method = "simple")
    call_args[[arg]] <- ~site
    expect_error(
      do.call(as_svydesign, call_args),
      class = "samplyr_error_derived_argument"
    )
  }

  # `ids` is not a formal of twophase(), so on this path it is unknown.
  expect_error(
    as_svydesign(phase2, method = "simple", ids = ~site),
    class = "samplyr_error_unknown_argument"
  )
  expect_s3_class(
    as_svydesign(phase2, method = "simple", pps = NULL),
    "twophase"
  )
})

test_that("the export verbs stop with an error on a positional argument in the dots", {
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  # Passed on, ~y would become as.svrepdesign()'s fay.rho.
  expect_error(
    as_svrepdesign(s, ~y),
    class = "samplyr_error_unnamed_argument"
  )
  expect_error(
    as_svydesign(s, ~y),
    class = "samplyr_error_unnamed_argument"
  )
})

test_that("as_svrepdesign() stops with an error on a misspelled type but keeps survey's types", {
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  expect_error(
    as_svrepdesign(s, typ = "JK1"),
    "Did you mean.*type",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svrepdesign(s, zzz = 1),
    class = "samplyr_error_unknown_argument"
  )

  # Forwarded unforced, so rlang::check_dots_used() would call these unused.
  expect_s3_class(
    suppressWarnings(
      as_svrepdesign(s, type = "Fay", fay.rho = 0.3),
      classes = "samplyr_warning_replicate_wr_first_stage"
    ),
    "svyrep.design"
  )
  expect_s3_class(
    as_svrepdesign(s, type = "bootstrap", fpctype = "fraction"),
    "svyrep.design"
  )
  expect_s3_class(
    as_svrepdesign(s, type = "JKn", lonely.psu = "fail"),
    "svyrep.design"
  )
  expect_s3_class(
    suppressWarnings(
      as_svrepdesign(s, type = "subbootstrap", replicates = 10),
      classes = "samplyr_warning_replicate_wr_first_stage"
    ),
    "svyrep.design"
  )
  expect_s3_class(
    as_svrepdesign(s, type = "bootstrap", mse = TRUE),
    "svyrep.design"
  )
})

test_that("as_survey_design() inherits the as_svydesign() guard", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  s <- dots_cluster_sample()

  expect_error(
    srvyr::as_survey_design(s, nes = FALSE),
    class = "samplyr_error_unknown_argument"
  )
  expect_s3_class(srvyr::as_survey_design(s), "tbl_svy")
})

test_that("no export accepts the design weights as already calibrated", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  frame <- data.frame(id = 1:40, g = rep(1:2, 20), x = 1:40, y = (1:40)^1.5)
  element <- sampling_design() |> draw(n = 10)
  srs <- execute(element, frame, seed = 1)
  poisson <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(frame, seed = 1)
  twophase <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 3) |>
    execute(
      execute(sampling_design() |> draw(n = 20), frame, seed = 1),
      seed = 2
    )
  units <- transform(frame, in_a = id <= 30, in_b = id > 10)
  stack <- stack_frames(
    a = execute(element, units[units$in_a, ], seed = 1),
    b = execute(element, units[units$in_b, ], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  exports <- list(
    srs = \(...) as_svydesign(srs, ...),
    stages = \(...) as_svydesign(srs, stages = 1, ...),
    poisson = \(...) as_svydesign(poisson, ...),
    twophase = \(...) as_svydesign(twophase, ...),
    stack = \(...) as_svydesign(stack, ...),
    srvyr = \(...) srvyr::as_survey_design(srs, ...),
    replicates = \(...) as_svrepdesign(srs, ...),
    stack_replicates = \(...) as_svrepdesign(stack, ...)
  )
  for (name in names(exports)) {
    expect_error(
      exports[[name]](calibrate.formula = ~x),
      "survey::calibrate",
      class = "samplyr_error_survey_argument",
      info = name
    )
  }

  # The supported route: the weights add up to the population totals, and the
  # variance is that of the residuals.
  population <- c(nrow(frame), sum(frame$x))
  calibrated <- survey::calibrate(as_svydesign(srs), ~x, population)
  expect_equal(sum(weights(calibrated) * srs$x), population[2])
  e <- calibrated_residuals(
    srs$y,
    cbind(1, srs$x),
    srs$.weight,
    population
  )
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, calibrated))),
    sqrt((1 - 10 / 40) * 10 * stats::var(e))
  )
})

test_that("the accepted survey argument sets exist in the installed survey", {
  skip_if_not_installed("survey")

  svydesign_formals <- union(
    names(formals(survey::svydesign)),
    names(formals(utils::getS3method(
      "svydesign",
      "default",
      envir = asNamespace("survey")
    )))
  )
  expect_setequal(
    setdiff(samplyr:::svydesign_accepted_args, svydesign_formals),
    character()
  )
  expect_setequal(
    setdiff(samplyr:::twophase_accepted_args, names(formals(survey::twophase))),
    character()
  )

  expect_setequal(
    samplyr:::svydesign_accepted_args,
    c("variables", "nest", "check.strata", "pps", "variance", "na_weights")
  )
  # Pinned literally because the loops above are vacuous on an empty set.
  expect_setequal(
    samplyr:::svydesign_derived_args,
    c("ids", "probs", "strata", "weights", "fpc", "data")
  )
  expect_setequal(
    samplyr:::twophase_derived_args,
    c("id", "strata", "probs", "weights", "fpc", "subset", "data")
  )
  expect_setequal(samplyr:::svrepdesign_derived_args, "design")

  # A derived name must be a survey formal and must not also be accepted.
  expect_setequal(
    setdiff(samplyr:::svydesign_derived_args, svydesign_formals),
    character()
  )
  expect_setequal(
    setdiff(samplyr:::twophase_derived_args, names(formals(survey::twophase))),
    character()
  )
  expect_setequal(
    intersect(
      samplyr:::svydesign_accepted_args,
      samplyr:::svydesign_derived_args
    ),
    character()
  )
  expect_setequal(
    intersect(
      samplyr:::twophase_accepted_args,
      samplyr:::twophase_derived_args
    ),
    character()
  )
  expect_setequal(
    intersect(
      samplyr:::svrepdesign_accepted_args,
      samplyr:::svrepdesign_derived_args
    ),
    character()
  )
  # Replicate generators are behind a second `...`, so only part is checkable.
  svrepdesign_formals <- c(
    names(formals(utils::getS3method(
      "as.svrepdesign",
      "default",
      envir = asNamespace("survey")
    ))),
    "match",
    "small",
    "large",
    "hadamard.matrix",
    "lonely.psu",
    "replicates",
    "multicore"
  )
  expect_setequal(
    setdiff(samplyr:::svrepdesign_accepted_args, svrepdesign_formals),
    character()
  )
  expect_setequal(
    setdiff(samplyr:::svrepdesign_derived_args, svrepdesign_formals),
    character()
  )
})

test_that("nest is reported as inert on a two-phase export", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("tidyr")

  frame <- data.frame(site = seq_len(40))
  design <- sampling_design() |>
    add_stage("Sites") |>
    cluster_by(site) |>
    draw(frac = 0.5) |>
    add_stage("People") |>
    cluster_by(person) |>
    draw(n = 2)

  stage1 <- execute(design, frame, stages = 1, seed = 1)
  listing <- tidyr::expand_grid(site = stage1$site, person = seq_len(5))
  phase2 <- suppressWarnings(
    execute(design, stage1, listing, seed = 2),
    classes = "samplyr_warning_same_design_frame"
  )

  expect_warning(
    as_svydesign(phase2, nest = FALSE, method = "simple"),
    class = "samplyr_warning_nest_ignored"
  )
  expect_no_warning(as_svydesign(phase2, method = "simple"))
  expect_no_warning(as_svydesign(dots_cluster_sample(), nest = FALSE))

  # `subset` belongs to twophase() alone and `variables` to svydesign() alone.
  expect_error(
    as_svydesign(phase2, variables = ~site),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svydesign(dots_cluster_sample(), subset = ~y),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("varcomp() stops with an error on a misspelled strata instead of dropping it", {
  frame <- data.frame(
    cl = rep(sprintf("c%02d", seq_len(24)), each = 5),
    size = rep(rep(c(80, 120, 160, 200), 6), each = 5),
    dom = rep(c("a", "b"), each = 60),
    y = withr::with_seed(3, stats::rnorm(120))
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 11)

  expect_error(
    varcomp(s, ~y, strat = ~dom),
    "Did you mean.*strata",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    varcomp(s, ~y, nonsense = 1),
    class = "samplyr_error_unknown_argument"
  )
  # A second positional formula would otherwise be dropped silently.
  expect_error(
    varcomp(s, ~y, ~dom),
    class = "samplyr_error_unnamed_argument"
  )

  # The named spelling reaches the estimator.
  plain <- as.data.frame(varcomp(s, ~y))
  by_dom <- as.data.frame(quiet_unidentified(varcomp(s, ~y, strata = ~dom)))
  expect_false(identical(plain, by_dom))
  expect_true(nrow(by_dom) > nrow(plain))
})

test_that("the forwarded pps argument is read exactly, not by prefix", {
  skip_if_not_installed("survey")
  s <- dots_cluster_sample()

  # The public guard does not accept `ppsx`, so the builder pins the match.
  plain <- samplyr:::build_singlephase_svydesign(
    s,
    dots = list(),
    nest = TRUE
  )
  prefixed <- samplyr:::build_singlephase_svydesign(
    s,
    dots = list(ppsx = survey::ppsmat(diag(nrow(s)))),
    nest = TRUE
  )
  expect_identical(class(plain), class(prefixed))
  expect_identical(plain$pps, prefixed$pps)

  expect_error(
    as_svydesign(s, ppsx = 1),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("check_forwarded_args() reads names without forcing values", {
  captured <- function(...) {
    samplyr:::check_forwarded_args(
      rlang::enquos(...),
      owned = "nest",
      accepted = c("strata", "fpc"),
      forwarded_to = "survey::svydesign"
    )
  }

  expect_null(captured())
  expect_null(captured(nest = FALSE, strata = ~a, fpc = ~b))
  expect_error(captured(zzz = 1), class = "samplyr_error_unknown_argument")
  expect_error(captured(1), class = "samplyr_error_unnamed_argument")
  expect_error(
    captured(zzz = stop("must not be evaluated")),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    captured(strat = ~a),
    "Did you mean.*strata",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    captured(zzz = 1),
    "the arguments of this function are",
    class = "samplyr_error_unknown_argument"
  )
})

## Weighting-loss verbs: no outcome, but the planning arguments forward

test_that("design_effect() and effective_n() stop with an error on a positional outcome", {
  frame <- data.frame(
    g = rep(1:10, each = 5),
    y = withr::with_seed(1, rnorm(50))
  )
  sample <- sampling_design() |>
    cluster_by(g) |>
    draw(n = 3) |>
    execute(frame, seed = 1)

  # Forced inside svyplan, `y` would report `object 'y' not found`.
  for (call in list(
    function() design_effect(sample, y),
    function() effective_n(sample, y)
  )) {
    err <- expect_error(call(), class = "samplyr_error_unnamed_argument")
    msg <- cli::ansi_strip(conditionMessage(err))
    expect_match(msg, "has no outcome variable")
    expect_match(msg, "svymean")
    expect_false(grepl("object 'y' not found", msg, fixed = TRUE))
  }

  # Named planning arguments still forward and compute.
  expect_equal(as.double(design_effect(sample)), 1)
  expect_equal(
    as.double(design_effect(sample, icc = 0.1, take = 5)),
    1.4
  )
  expect_gt(as.double(effective_n(sample)), 0)

  # svyplan rejects names it does not know.
  expect_error(design_effect(sample, zzz = 1), "zzz")
})

test_that("varcomp() names the contract when the outcome cannot be evaluated", {
  frame <- data.frame(
    cl = rep(sprintf("c%02d", 1:24), each = 5),
    size = rep(rep(c(80, 120, 160, 200), 6), each = 5),
    y = withr::with_seed(3, rnorm(120))
  )
  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(cl) |>
    draw(n = 8, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 11)

  err <- expect_error(
    varcomp(sample, y),
    class = "samplyr_error_varcomp_formula"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "one-sided formula")
  expect_match(msg, "`y` could not be evaluated")

  # A symbol bound to a formula is a legitimate outcome.
  outcome <- ~y
  expect_s3_class(varcomp(sample, outcome), "svyplan_varcomp")
  expect_s3_class(varcomp(sample, ~y), "svyplan_varcomp")
})

test_that("draw() points an allocation argument to stratify_by()", {
  for (arg in c("alloc", "variance", "cost", "cv", "importance", "power")) {
    dots <- stats::setNames(list("proportional"), arg)
    expect_error(
      rlang::inject(
        sampling_design() |> stratify_by(region) |> draw(n = 100, !!!dots)
      ),
      paste0("`", arg, "` is an argument of `stratify_by()`"),
      fixed = TRUE,
      class = "samplyr_error_unknown_argument"
    )
  }
  # Panels partition the executed sample.
  for (arg in c("panels", "panel_stage")) {
    dots <- stats::setNames(list(2), arg)
    expect_error(
      rlang::inject(sampling_design() |> draw(n = 100, !!!dots)),
      paste0("`", arg, "` is an argument of `execute()`"),
      fixed = TRUE,
      class = "samplyr_error_unknown_argument"
    )
  }
  # A near miss of draw()'s own argument keeps its suggestion.
  expect_error(
    sampling_design() |> draw(n = 2, mehtod = "srswr"),
    "Did you mean `method`?",
    fixed = TRUE,
    class = "samplyr_error_unknown_argument"
  )
})

test_that("stratify_by() suggests alloc for an expanded spelling", {
  # `allocation` is five edits from `alloc`, beyond the edit-distance rule.
  err <- expect_error(
    sampling_design() |> stratify_by(region, allocation = "proportional"),
    class = "samplyr_error_unknown_argument"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), "Did you mean .?alloc")

  # A name on a column is an error too, and its prefix still guides.
  err_col <- expect_error(
    sampling_design() |> stratify_by(region, cost_center = urban),
    class = "samplyr_error_unknown_argument"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err_col)),
    "Did you mean .?cost"
  )

  err2 <- expect_error(
    sampling_design() |> stratify_by(region, zzz = "x"),
    "`zzz` is not an argument of this function",
    fixed = TRUE,
    class = "samplyr_error_unknown_argument"
  )
  expect_false(grepl("Did you mean", cli::ansi_strip(conditionMessage(err2))))
})

test_that("an argument of another verb in stratify_by() or cluster_by() is named as such", {
  cases <- list(
    list(quote(stratify_by(region, min_n = 6)), "min_n", "draw"),
    list(quote(stratify_by(region, n = 6)), "n", "draw"),
    list(quote(stratify_by(region, nest = FALSE)), "nest", "cluster_by"),
    list(quote(stratify_by(region, label = "EA")), "label", "add_stage"),
    list(quote(cluster_by(ea, n = 6)), "n", "draw"),
    list(quote(cluster_by(ea, alloc = "neyman")), "alloc", "stratify_by")
  )
  for (case in cases) {
    call <- rlang::call2(case[[1]][[1]], quote(sampling_design()))
    call <- as.call(c(as.list(call), as.list(case[[1]])[-1]))
    expect_error(
      eval(call),
      paste0("`", case[[2]], "` is an argument of `", case[[3]], "()`"),
      fixed = TRUE,
      class = "samplyr_error_unknown_argument"
    )
  }
  expect_error(
    sampling_design() |> cluster_by(ea, size = 6),
    "`size` is not an argument of this function",
    fixed = TRUE,
    class = "samplyr_error_unknown_argument"
  )
  # A name on a column is an error, so no variable is dropped or added.
  expect_error(
    sampling_design() |> cluster_by(ea, mos = households),
    "`mos` is an argument of `draw()`",
    fixed = TRUE,
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    sampling_design() |> cluster_by(id = ea),
    "The only named argument here is `nest`.",
    fixed = TRUE,
    class = "samplyr_error_unknown_argument"
  )
  # A short name is not taken for a misspelled argument it barely resembles.
  for (name in c("hh", "st", "reg", "ea")) {
    call <- rlang::call2(
      "stratify_by",
      quote(sampling_design()),
      !!name := quote(region)
    )
    err <- expect_error(
      eval(call),
      class = "samplyr_error_unknown_argument",
      label = name
    )
    expect_false(
      grepl("Did you mean", cli::ansi_strip(conditionMessage(err))),
      label = name
    )
  }
})

test_that("the prefix fallback is opt-in and picks the longest match", {
  expect_null(samplyr:::suggest_reserved_arg("allocation", c("alloc", "cost")))
  expect_identical(
    samplyr:::suggest_reserved_arg(
      "allocation",
      c("alloc", "cost"),
      prefix = TRUE
    ),
    "alloc"
  )
  expect_identical(
    samplyr:::suggest_reserved_arg("allocs", c("alloc", "cost"), prefix = TRUE),
    "alloc"
  )
  expect_identical(
    samplyr:::suggest_reserved_arg(
      "variance_data",
      c("var", "variance"),
      prefix = TRUE
    ),
    "variance"
  )
  expect_null(
    samplyr:::suggest_reserved_arg("zzz", c("alloc", "cost"), prefix = TRUE)
  )
})

## The indirect-sampling and multiple-frame verbs

# These verbs match their arguments by exact name and diagnose a near miss.

test_that("replay_design() matches its optional arguments by exact name", {
  frame <- data.frame(id = 1:20)
  sample <- sampling_design() |> draw(n = 6) |> execute(frame, seed = 1)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = frame)
  restored <- read_design(path)

  expect_error(
    replay_design(restored, frame, link = data.frame(a = 1)),
    regexp = "Did you mean",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    replay_design(restored, frame, targ = data.frame(a = 1)),
    class = "samplyr_error_unknown_argument"
  )

  expect_error(
    replay_design(restored, frame, "warn"),
    class = "samplyr_error_unnamed_argument"
  )
  expect_error(
    replay_design(restored, frame, "error", data.frame(a = 1)),
    class = "samplyr_error_unnamed_argument"
  )

  expect_identical(replay_design(restored, frame)$id, sample$id)
  expect_identical(
    replay_design(restored, frame, fingerprint = "warn")$id,
    sample$id
  )
})

test_that("the ex-ante verbs report a near-miss instead of absorbing it", {
  register <- data.frame(person_id = 1:20, size = rep(c(2, 5), 10))
  design <- sampling_design() |> draw(n = 6, method = "pps_brewer", mos = size)

  expect_error(
    exante_expectation(design, register, ke = person_id),
    regexp = "Did you mean `key`",
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    exante_expectation(design, register, key = person_id, extra = 1),
    class = "samplyr_error_unknown_argument"
  )
  expect_s3_class(
    exante_expectation(design, register, key = person_id),
    "tbl_df"
  )

  expect_error(
    exante_overlaps(list(a = register), b = c(person_id = "person_id")),
    class = "samplyr_error_unknown_argument"
  )
  # `by` is never inferred.
  expect_error(
    exante_overlaps(list(a = register)),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_s3_class(
    exante_overlaps(list(a = register), by = c(person_id = "person_id")),
    "samplyr_exante_overlap_spec"
  )
})

test_that("share_weights() names every required argument it was not given", {
  frame <- data.frame(unit = c("a", "b", "c", "d"))
  sample <- sampling_design() |> draw(n = 2) |> execute(frame, seed = 1)
  targets <- data.frame(tid = c("t1", "t2"), hh = c("H1", "H1"), y = c(1, 10))
  links <- data.frame(unit = c("a", "b"), tid = c("t1", "t2"))

  expect_error(
    share_weights(
      sample,
      links = links,
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    regexp = "Missing: `targets` and `by`",
    class = "samplyr_error_share_weights_input"
  )

  expect_error(
    share_weights(),
    regexp = "`x`, `targets`, `links`, `by`, and `to`",
    class = "samplyr_error_share_weights_input"
  )

  expect_error(
    share_weights(
      sample,
      targets = targets,
      links = links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicty = complete_links()
    ),
    class = "samplyr_error_unknown_argument"
  )
})

test_that("stack_frames() diagnoses a near miss instead of taking it as a frame", {
  population <- data.frame(
    uid = 1:60,
    in_a = rep(c(TRUE, FALSE), times = c(40, 20)),
    in_b = rep(c(FALSE, TRUE), times = c(10, 50))
  )
  s_a <- sampling_design() |>
    draw(n = 8) |>
    execute(population[population$in_a, ], seed = 1)
  s_b <- sampling_design() |>
    draw(n = 9) |>
    execute(population[population$in_b, ], seed = 2)

  # These follow the dots, so a near miss lands among the components.
  expect_error(
    stack_frames(
      a = s_a,
      b = s_b,
      membershp = c(a = "in_a", b = "in_b"),
      key = uid
    ),
    regexp = "Did you mean",
    class = "samplyr_error_stack_frames_input"
  )
  expect_error(
    stack_frames(
      a = s_a,
      b = s_b,
      membership = c(a = "in_a", b = "in_b"),
      key = uid,
      overlap = declared_overlaps(
        a = "x",
        b = "y",
        scale = "probabilities"
      )
    ),
    regexp = "Did you mean",
    class = "samplyr_error_stack_frames_input"
  )

  expect_error(
    stack_frames(
      s_a,
      b = s_b,
      membership = c(a = "in_a", b = "in_b"),
      key = uid
    ),
    class = "samplyr_error_stack_frames_names"
  )
})

test_that("the expression markers stop with an error on a near miss inside their argument", {
  frame <- data.frame(unit = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  sample <- sampling_design() |> draw(n = 2) |> execute(frame, seed = 1)
  targets <- data.frame(
    tid = c("t1", "t2"),
    hh = c("H1", "H1"),
    y = c(1, 10),
    imp = c(1, 1)
  )
  links <- data.frame(unit = c("a", "b"), tid = c("t1", "t2"), imp = c(1, 1))
  share <- function(multiplicity, within = quote(hh)) {
    do.call(
      share_weights,
      list(
        sample,
        targets = targets,
        links = links,
        by = c(unit = "unit"),
        to = c(tid = "tid"),
        within = within,
        multiplicity = multiplicity
      )
    )
  }

  # A misspelled marker is not read as a column of `targets`.
  expect_error(
    share(quote(complete_link())),
    class = "samplyr_error_share_weights_multiplicity"
  )
  expect_error(
    share(quote(weighted_link(imp, total = complete_links()))),
    class = "samplyr_error_share_weights_multiplicity"
  )
  expect_error(
    share(quote(complete_links()), quote(extend_link(hh))),
    class = "samplyr_error_share_weights_within"
  )
  expect_error(
    share(quote(complete_links()), quote(extend_links(hh, tid))),
    class = "samplyr_error_share_weights_within"
  )
  expect_error(
    share(quote(complete_links()), quote(extend_links("hh"))),
    class = "samplyr_error_share_weights_within"
  )
})
