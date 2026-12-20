#' Argument names the survey package accepts on the export paths
#'
#' The export verbs forward `...` to survey, so a name survey accepts must be
#' passed, and any other name must stop with an error that identifies it instead
#' of being forwarded without a warning. Each set is the formals of the function
#' named, plus the formals of the helpers that function forwards its own `...`
#' to, minus the ones samplyr supplies itself (the `derived_args` sets below).
#' `calibrate.formula` is left out, because it declares the weights as already
#' calibrated and `.weight` contains design weights.
#' Taken from survey 4.5. `test-api-dots.R` checks them against the installed
#' version.
#' @noRd
svydesign_accepted_args <- c(
  # survey::svydesign() and its default method
  "variables",
  "nest",
  "check.strata",
  "pps",
  "variance",
  "na_weights"
)

#' The arguments of `as_svydesign()` that are not passed to survey
#' @noRd
svydesign_owned_args <- c(
  "nest",
  "method",
  "systematic_variance",
  "stages",
  "empty_units"
)

#' @noRd
twophase_accepted_args <- c(
  # These are the only forwardable `survey::twophase()` arguments.
  "method",
  "pps"
)

#' @noRd
svrepdesign_accepted_args <- c(
  # survey::as.svrepdesign() and its default method
  "type",
  "fay.rho",
  "fpc",
  "fpctype",
  "compress",
  "mse",
  # Include arguments used by the replicate-weight generators.
  "match",
  "small",
  "large",
  "hadamard.matrix",
  "lonely.psu",
  "replicates",
  "multicore"
)

#' Argument names samplyr computes and supplies to survey itself
#'
#' A user value for one of these would be forwarded into a `do.call()` whose
#' named arguments are already set, and survey would stop with "formal
#' argument matched by multiple actual arguments". They stop with an error
#' that identifies them instead, before their values are forced.
#'
#' `probs` is in the set on both paths because `weights = ~.weight` is always
#' supplied, and survey rejects a design that has both.
#'
#' `pps` is not here. It is extracted from `...` before the `do.call()` on
#' both paths and is the documented route to an exact PPS variance.
#' @noRd
svydesign_derived_args <- c(
  "ids",
  "probs",
  "strata",
  "weights",
  "fpc",
  "data"
)

#' @noRd
twophase_derived_args <- c(
  "id",
  "strata",
  "probs",
  "weights",
  "fpc",
  "subset",
  "data"
)

#' @noRd
svrepdesign_derived_args <- "design"

#' State a census correction as counts
#'
#' A correction whose entries are all one does not indicate its scale, count
#' or fraction. This is the case for the sampling fractions of a census at
#' every stage, and for the population counts when each stratum contains one
#' unit. Such a design has no sampling variance. Its correction is stated as
#' counts equal to the units sampled in each stratum and stage, which survey
#' reads as a census. When every stratum contains one unit, as when each certainty
#' unit is a separate stratum, the strata are dropped and the units keep
#' survey's nested labels, because strata change neither the estimates of a
#' census nor their zero variance. A single primary unit keeps its stratum,
#' which survey requires to accept it. When its counts are all one too, as
#' for a census of one element, no correction can state the census, and
#' `certain` indicates that the caller must mark the unit as selected with
#' certainty. Any other correction is unchanged.
#' @param rows The rows on which survey builds this design.
#' @return `NULL` when `fpc` requires no change, else a list of `data`, `fpc`
#'   (`NULL` when `certain`), `ids` (`NULL` when unchanged), `strata` and
#'   `certain`.
#' @noRd
census_fpc_restated <- function(
  ids,
  strata,
  fpc,
  data,
  rows = NULL,
  call = caller_env()
) {
  if (!inherits(fpc, "formula")) {
    return(NULL)
  }
  rows <- rows %||% seq_len(nrow(data))
  if (length(rows) == 0L) {
    return(NULL)
  }
  used <- data[rows, , drop = FALSE]
  values <- as.matrix(stats::model.frame(
    fpc,
    data = used,
    na.action = stats::na.pass
  ))
  if (!isTRUE(all(values == 1))) {
    return(NULL)
  }
  # survey rejects one unstratified primary unit before reading its FPC.
  one_psu <- count_survey_psus(ids, strata, used) < 2L
  if (one_psu && is_null(strata)) {
    return(NULL)
  }
  probe <- function(ids, strata) {
    survey::svydesign(
      ids = ids,
      strata = strata,
      weights = rep(1, length(rows)),
      data = used,
      nest = TRUE
    )
  }
  design <- probe(ids, strata)
  counts <- design$fpc$sampsize[, seq_len(ncol(values)), drop = FALSE]
  new_ids <- NULL
  if (all(counts == 1) && !is_null(strata) && !one_psu) {
    units <- character(0)
    for (k in seq_len(ncol(design$cluster))) {
      unit <- free_name(c(names(data), units), paste0(".census_unit_", k))
      data[[unit]] <- NA_integer_
      data[[unit]][rows] <- as.integer(factor(design$cluster[[k]]))
      units <- c(units, unit)
    }
    used <- data[rows, , drop = FALSE]
    new_ids <- survey_formula_from_vars(units)
    counts <- probe(new_ids, NULL)$fpc$sampsize[,
      seq_len(ncol(values)),
      drop = FALSE
    ]
  }
  if (all(counts == 1)) {
    return(list(
      data = data,
      fpc = NULL,
      ids = NULL,
      strata = strata,
      certain = TRUE
    ))
  }
  terms <- character(0)
  for (k in seq_len(ncol(counts))) {
    term <- free_name(names(data), paste0(".fpc_census_", k))
    data[[term]] <- 1
    data[[term]][rows] <- counts[, k]
    terms <- c(terms, term)
  }
  list(
    data = data,
    fpc = survey_formula_from_vars(terms),
    ids = new_ids,
    strata = if (!is_null(new_ids)) NULL else strata,
    certain = FALSE
  )
}

#' Number of primary units survey sees, nested in first-stage strata
#'
#' Only the first terms count: a later stage's strata divide a primary unit,
#' they do not make several.
#' @noRd
count_survey_psus <- function(ids, strata, data) {
  if (is_null(ids) || length(all.vars(ids)) == 0L) {
    return(nrow(data))
  }
  # The variable, not the term label, which keeps a non-syntactic name's
  # backticks.
  first_strata <- if (is_null(strata)) {
    character(0)
  } else {
    all.vars(attr(stats::terms(strata), "variables")[[2]])
  }
  nrow(unique(data[c(first_strata, all.vars(ids)[1])]))
}

#' Let survey accept a single primary unit selected with certainty
#'
#' survey rejects a design with one primary unit unless that unit is nested
#' in a stratum. When the unit is the entire first stage, its correction is
#' one, and survey then reads its stratum as selected with certainty, with
#' no first-stage variance and the later stages' variance within it. survey
#' still rejects one unit drawn from several.
#' @noRd
single_certain_psu <- function(args) {
  if (!inherits(args$fpc, "formula")) {
    return(args)
  }
  data <- args$data
  first <- stats::model.frame(
    args$fpc,
    data = data,
    na.action = stats::na.pass
  )[[1]]
  if (
    count_survey_psus(args$ids, args$strata, data) != 1L ||
      !isTRUE(all(first == 1))
  ) {
    return(args)
  }
  if (is_null(args$strata)) {
    stratum <- free_name(names(data), ".census_stratum")
    args$data[[stratum]] <- 1L
    args$strata <- survey_formula_from_vars(stratum)
  }
  args$nest <- TRUE
  args
}

#' Call survey::svydesign(), restating a census correction first
#'
#' A census has no variance under any formula, so `pps` is dropped with it.
#' A unit no correction can state is marked as taken with certainty, its
#' population size set to its sample size as survey reads a certainty
#' stratum.
#' @noRd
survey_svydesign <- function(args, call = caller_env()) {
  args <- single_certain_psu(args)
  restated <- census_fpc_restated(
    args$ids,
    args$strata,
    args$fpc,
    args$data,
    call = call
  )
  if (!is_null(restated)) {
    args$data <- restated$data
    args["fpc"] <- list(restated$fpc)
    args$ids <- restated$ids %||% args$ids
    args["strata"] <- list(restated$strata)
    args$pps <- FALSE
    args$variance <- NULL
  }
  # survey rejects one primary unit outside a nested stratum, so samplyr
  # raises a classed error that states the alternative.
  if (
    !survey_nests_strata(args) &&
      count_survey_psus(args$ids, NULL, args$data) == 1L
  ) {
    abort_one_primary_unit("The sample", call = call)
  }
  variables <- survey_variables(args$variables, args$data, call = call)
  result <- do.call(
    survey::svydesign,
    args[setdiff(names(args), "variables")]
  )
  result$variables <- variables
  if (isTRUE(restated$certain)) {
    result$fpc$popsize <- result$fpc$sampsize
  }
  result$cluster <- clusters_in_row_order(result$cluster)
  # A single-stage `pps` design takes its probabilities from the correction.
  if (inherits(result, "pps")) {
    weights <- stats::model.frame(args$weights, data = args$data)[[1]]
    result$prob[] <- 1 / weights
  }
  if (inherits(result, "pps")) {
    class(result) <- c("samplyr_pps", class(result))
  }
  result$call <- survey_export_call("svydesign", args)
  result
}

#' The analysis columns of an export
#'
#' `variables` is a formula on the exported data, or a list of columns in the
#' order of the exported rows, as in survey::svydesign(). The columns must
#' have one value per exported row and take the row names of the export, so
#' the names of a supplied vector do not identify rows.
#' @return `data` when `variables` is `NULL`, otherwise a data frame of the
#'   columns.
#' @noRd
survey_variables <- function(variables, data, call = caller_env()) {
  if (is_null(variables)) {
    return(data)
  }
  if (inherits(variables, "formula")) {
    columns <- stats::model.frame(
      variables,
      data = data,
      na.action = stats::na.pass
    )
    size <- stats::setNames(nrow(columns), deparse1(variables))
  } else if (is.list(variables)) {
    size <- vapply(variables, NROW, integer(1))
    names(size) <- rlang::names2(variables)
  } else {
    abort_samplyr(
      c(
        "{.arg variables} must be a formula or a list of columns.",
        "x" = "It is {.obj_type_friendly {variables}}.",
        "i" = "Select columns of the sample with a formula, as in {.code
               variables = ~y}."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  wrong <- which(size != nrow(data))
  if (length(wrong) > 0L) {
    at <- wrong[[1L]]
    column <- names(size)[[at]]
    if (!nzchar(column)) {
      column <- paste("column", at)
    }
    abort_samplyr(
      c(
        "{.arg variables} must have one value per exported row.",
        "x" = "{.field {column}} has {size[[at]]} value{?s}, and the export has
               {nrow(data)} row{?s}.",
        "i" = "The export can have more rows than the sample, such as the rows
               of empty units. Add the values to the sample as columns, and
               select them with a formula, as in {.code variables = ~y}."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  if (!inherits(variables, "formula")) {
    columns <- if (length(variables) > 0L) {
      as.data.frame(variables)
    } else {
      data[0L]
    }
  }
  rownames(columns) <- rownames(data)
  columns
}

#' Domains of an exported design with a matrix of joint terms
#'
#' A domain keeps every row and gives the rows outside it an infinite
#' probability, so they contribute zero to a total, and the matrix applies
#' unchanged. After calibration, the rows outside the domain have nonzero
#' residuals, whose joint terms enter the variance. The matrix of an
#' `"overton"` or `HR()` export is indexed by primary unit, not by row.
#' @noRd
#' @export
`[.samplyr_pps` <- function(x, i, j, ..., drop = TRUE) {
  if (!missing(i)) {
    x$prob[rows_outside(x$variables, i)] <- Inf
  }
  if (!missing(j)) {
    x$variables <- x$variables[, j, drop = FALSE]
  }
  x
}

#' Domains of an exported two-phase design with joint terms of both phases
#'
#' As for the `pps` exports, the rows outside the domain contribute zero to a
#' total, and the matrices of both phases apply unchanged.
#' @noRd
#' @export
`[.samplyr_twophase2` <- function(x, i, j, ..., drop = TRUE) {
  if (!missing(i)) {
    outside <- rows_outside(x$phase1$sample$variables, i)
    x$prob[outside] <- Inf
    x$phase2$prob[outside] <- Inf
  }
  if (!missing(j)) {
    for (part in c("full", "sample")) {
      variables <- x$phase1[[part]]$variables
      x$phase1[[part]]$variables <- variables[, j, drop = FALSE]
    }
  }
  x
}

#' Which rows of a data frame an index leaves out
#' @noRd
rows_outside <- function(data, i) {
  rows <- seq_len(nrow(data))
  names(rows) <- rownames(data)
  !rows %in% rows[i]
}

#' Put the cluster levels of a survey design in order of first appearance
#'
#' The variance of a stage matches the corrections and the totals of its
#' clusters by position, and the corrections differ within a stratum under
#' Brewer's approximation. The levels are set on the finished design, whose
#' labels combine the strata and the units above with each identifier. The
#' partition into clusters and the rows do not change.
#' @noRd
clusters_in_row_order <- function(cluster) {
  cluster[] <- lapply(cluster, function(id) factor(id, levels = unique(id)))
  cluster
}

#' Does survey read the strata as nested when it counts primary units?
#'
#' `svydesign()` rejects a single primary unit unless `nest` is true and the
#' design has strata. A `pps` object or `"overton"` sends the call through
#' survey's `pps_design()`, which calls `svydesign()` again without `nest`.
#' @noRd
survey_nests_strata <- function(args) {
  pps <- args$pps
  via_pps_design <- if (is.character(pps)) {
    identical(pmatch(pps, c("brewer", "overton", "other")), 2L)
  } else {
    !is_null(pps) && !is.logical(pps)
  }
  !is_null(args$strata) && isTRUE(args$nest) && !via_pps_design
}

#' Stop with an error for a design with a single primary unit
#'
#' survey rejects a design with one primary unit outside a stratum, with an
#' unclassed error. In the one-phase export, a census of that unit is passed as
#' a certainty stratum, so there only a unit not selected with certainty stops
#' with an error, a single hit of a draw with replacement included. survey's
#' two-phase design rejects a phase 1 of one unit even when that unit is
#' selected with certainty (`certain`).
#' @noRd
abort_one_primary_unit <- function(what, certain = FALSE, call = caller_env()) {
  message <- if (certain) {
    c(
      "{what} has a single primary unit, selected with certainty.",
      "x" = "{.fn survey::twophase} requires at least two phase-1 primary
             units, even when the single unit is selected with certainty.",
      "i" = "The weights in {.field .weight} are unchanged. For a variance,
             draw phase 2 within each final-stage pool of phase 1, which is
             exported as one phase, or replicate the whole design with {.code
             execute(reps = )} and use {.code as_svrepdesign(type =
             \"random_groups\")}."
    )
  } else {
    c(
      "{what} has a single primary unit, not selected with certainty.",
      "x" = "The {.pkg survey} designs require at least two primary units to
             estimate a variance.",
      "i" = "The weights in {.field .weight} are unchanged. For a variance,
             draw at least two first-stage units, or replicate the whole design
             with {.code execute(reps = )} and use {.code as_svrepdesign(type =
             \"random_groups\")}."
    )
  }
  abort_samplyr(message, class = "samplyr_error_export_one_unit", call = call)
}

#' Stop with an error for a phase 2 that survey's two-phase design cannot
#' build
#'
#' A phase 2 of a single primary unit (`within_one = FALSE`), or one whose
#' rows all fall in a single phase-1 primary unit (`within_one = TRUE`),
#' as can happen when phase 2 is drawn across the phase-1 units.
#' @noRd
abort_twophase_phase2_one_unit <- function(within_one, call = caller_env()) {
  message <- if (within_one) {
    c(
      "All rows of phase 2 are in a single phase-1 primary unit.",
      "x" = "{.fn survey::twophase} computes the phase-1 design on the rows of
             phase 2, and requires at least two primary units there.",
      "i" = "The weights in {.field .weight} are unchanged. For a variance,
             draw phase 2 within each phase-1 unit, with {.fn stratify_by} on
             its identifier, which is exported as one phase, or replicate the
             whole design with {.code execute(reps = )} and use {.code
             as_svrepdesign(type = \"random_groups\")}."
    )
  } else {
    c(
      "Phase 2 has a single primary unit.",
      "x" = "{.fn survey::twophase} requires at least two phase-2 primary units
             outside a stratum.",
      "i" = "The weights in {.field .weight} are unchanged. For a variance,
             draw at least two phase-2 units, or replicate the whole design
             with {.code execute(reps = )} and use {.code as_svrepdesign(type =
             \"random_groups\")}."
    )
  }
  abort_samplyr(message, class = "samplyr_error_export_one_unit", call = call)
}

#' Stop with an error for a full two-phase export with a phase-1 stratum of
#' one unit
#'
#' survey's full two-phase variance reads each phase-1 stratum through its
#' check matrix, which centers a unit's total on the other units of its
#' stratum. A stratum of one unit not selected with certainty has no other
#' unit, so its squared total enters the variance in place of a variance,
#' regardless of the value of `survey.lonely.psu`.
#' @param lonely From `spec_singletons()`, the lone strata per stage.
#' @noRd
abort_twophase_phase1_lonely <- function(lonely, design1, call = caller_env()) {
  stage_idx <- as.integer(names(lonely)[lonely > 0L][1L])
  n_lonely <- lonely[[as.character(stage_idx)]]
  token <- stage_token(design1, stage_idx)
  abort_samplyr(
    c(
      "In phase 1, {n_lonely} strat{?um/a} of {token} ha{?s/ve} a single
       sampled unit not selected with certainty.",
      "x" = "With {.code method = \"full\"}, {.pkg survey} would add the
             squared total of that unit in place of a variance, and {.code
             survey.lonely.psu} has no effect.",
      "i" = "Use {.code method = \"approx\"}, for which {.code
             survey.lonely.psu} applies, or allocate at least two units outside
             certainty to each phase-1 stratum."
    ),
    class = "samplyr_error_lonely_psu",
    call = call
  )
}

#' Warn about a phase-1 stratum phase 2 reaches in one unit
#'
#' The approximate two-phase variance estimates phase 1's part from the
#' phase-2 rows, by survey's own one-phase code, which reads
#' `survey.lonely.psu`. Under its default `"fail"` it stops when a
#' standard error is requested. `lonely` counts the phase-1 units on the
#' phase-2 rows, so a stratum of several units that phase 2 reaches once is
#' one, and a unit phase 2 left out is none.
#' @noRd
warn_twophase_phase1_lonely <- function(lonely, design1, call = caller_env()) {
  if (!identical(getOption("survey.lonely.psu", "fail"), "fail")) {
    return(invisible(NULL))
  }
  stage_idx <- as.integer(names(lonely)[lonely > 0L][1L])
  n_lonely <- lonely[[as.character(stage_idx)]]
  token <- stage_token(design1, stage_idx)
  bullets <- c(
    "Phase 2 has a single unit in {n_lonely} phase-1 strat{?um/a} of {token}.",
    "i" = "Under the approximate methods, the phase-1 design is computed on the
           phase-2 rows, so {.pkg survey} cannot estimate the phase-1 variance
           of such a stratum. Under its default {.code survey.lonely.psu =
           \"fail\"}, it stops with an error when a standard error is
           requested.",
    "i" = "Set {.code options(survey.lonely.psu = \"adjust\")} to center such
           strata at the grand mean, export with {.code method = \"full\"}, or
           draw phase 2 within the phase-1 strata, with at least two units in
           each."
  )
  warn_samplyr(
    bullets,
    class = "samplyr_warning_lonely_psu",
    stage = stage_idx,
    n_strata = n_lonely,
    call = call
  )
}

#' Phase-1 strata of one unit not taken with certainty, per stage
#'
#' Counted on the rows read for the two-phase export, empty units included.
#' @noRd
phase1_lonely_strata <- function(
  phase1,
  design1,
  stages1,
  call = caller_env()
) {
  df1 <- with_phase_draw_columns(
    export_rows(phase1, design1, stages1, call = call),
    phase1
  )
  spec1 <- export_stage_spec(df1, design1, stages1, phase = 1L)
  ids <- spec_survey_ids(
    spec1,
    df1,
    synthesize_unclustered = TRUE,
    prefix = "p1_",
    call = call
  )
  spec_singletons(spec1, ids$stage_indices)
}

#' Call survey::twophase(), restating each phase's census correction first
#'
#' A design that survey cannot build around a phase-1 zero row stops with an
#' error first.
#' @noRd
survey_twophase <- function(args, call = caller_env()) {
  restated <- survey_twophase_args(args, call = call)
  args <- restated$args
  check_twophase_zero_rows(args, restated$subset, call = call)
  if (
    is_null(args$strata[[1]]) &&
      count_survey_psus(args$id[[1]], NULL, args$data) == 1L
  ) {
    # A first-stage correction of one is a census of that unit.
    first <- if (inherits(args$fpc[[1]], "formula")) {
      stats::model.frame(
        args$fpc[[1]],
        data = args$data,
        na.action = stats::na.pass
      )[[1]]
    }
    abort_one_primary_unit(
      "Phase 1",
      certain = isTRUE(all(first == 1)),
      call = call
    )
  }
  # survey builds the phase-2 design, and phase 1's design on phase 2's
  # rows, and rejects either with one primary unit outside a stratum.
  rows2 <- args$data[restated$subset, , drop = FALSE]
  if (
    is_null(args$strata[[2]]) &&
      count_survey_psus(args$id[[2]], NULL, rows2) == 1L
  ) {
    abort_twophase_phase2_one_unit(within_one = FALSE, call = call)
  }
  if (
    is_null(args$strata[[1]]) &&
      count_survey_psus(args$id[[1]], NULL, rows2) == 1L
  ) {
    abort_twophase_phase2_one_unit(within_one = TRUE, call = call)
  }
  result <- twophase_phase1_aligned(do.call(survey::twophase, args))
  phase1 <- result$phase1$sample$cluster
  if (!is_null(phase1)) {
    result$phase1$sample$cluster <- clusters_in_row_order(phase1)
  }
  if (inherits(result, "twophase2")) {
    class(result) <- c("samplyr_twophase2", class(result))
  }
  result$call <- survey_export_call("twophase", args)
  result
}

#' The arguments survey::twophase() receives, each phase's census restated
#'
#' Phase 2's correction is read on the phase-2 rows only, as survey reads it.
#' @return A list of `args` and `subset`, which rows are in phase 2.
#' @noRd
survey_twophase_args <- function(args, call = caller_env()) {
  subset <- stats::model.frame(args$subset, data = args$data)[[1]]
  rows <- list(NULL, which(subset %in% TRUE))
  for (k in 1:2) {
    restated <- census_fpc_restated(
      args$id[[k]],
      args$strata[[k]],
      args$fpc[[k]],
      args$data,
      rows = rows[[k]],
      call = call
    )
    # A phase of one unit no correction states is left to survey.
    if (is_null(restated) || restated$certain) {
      next
    }
    args$data <- restated$data
    args$fpc[k] <- list(restated$fpc)
    if (!is_null(restated$ids)) {
      args$id[[k]] <- restated$ids
    }
    args$strata[k] <- list(restated$strata)
  }
  list(args = args, subset = subset %in% TRUE)
}

#' Stop with an error for what survey::twophase() cannot build around a
#' phase-1 zero row
#'
#' The zero row of an empty unit keeps its zero total in the phase-1
#' variance, and that unit can never be selected in phase 2. survey reads
#' every phase-1 row as a unit that phase 2 can select, and stops with an
#' error in three places, which are checked here in survey's order and only
#' where the zero rows cause them. survey builds phase 1 again on the
#' phase-2 rows, so a phase 2 inside one primary unit whose only other unit
#' is empty has a single primary unit. A phase-2 census with the joint
#' probabilities has an all-one correction, which does not indicate its scale.
#' survey also requires every phase-2 stratum value of a phase-1 row to
#' have a phase-2 row, and the zero row has a different value or none. The
#' selection is valid in each case, and the export does not represent it
#' yet.
#' @param subset Which rows of `args$data` are in phase 2.
#' @noRd
check_twophase_zero_rows <- function(args, subset, call = caller_env()) {
  data <- args$data
  zero <- data$.weight %in% 0 & !subset
  if (!any(zero)) {
    return(invisible(NULL))
  }
  # The first variable of a formula, as survey reads it.
  first_var <- function(f) {
    vars <- if (inherits(f, "formula")) attr(stats::terms(f), "variables")
    if (length(vars) < 2L) NULL else eval(vars[[2]], data)
  }
  refuse <- function(why) {
    abort_samplyr(
      c(
        "{.fn survey::twophase} cannot represent the empty unit recorded in
         phase 1.",
        "x" = why,
        "i" = "In phase 1, the empty unit is a zero row, so its zero total
               enters the phase-1 variance. The sample is valid.",
        "i" = "The weights in {.field .weight} are unchanged. An empty unit in
               phase 1 is not supported in this export."
      ),
      class = "samplyr_error_twophase_empty_unit",
      call = call
    )
  }
  psu <- first_var(args$id[[1]])
  if (
    !is_null(psu) &&
      length(unique(psu[subset])) == 1L &&
      length(unique(psu[!zero])) == 1L
  ) {
    refuse(
      "Phase 2 is in one primary unit, and every other primary unit selected in
       phase 1 is empty. survey computes phase 1 again on the phase-2 rows and
       stops on a single primary unit."
    )
  }
  prob2 <- first_var(args$probs[[2]])
  if (
    !is_null(args$pps[[2]]) &&
      !is_null(prob2) &&
      all(is_certainty_probability(prob2[subset]))
  ) {
    refuse(
      "Phase 2 has every unit that could be drawn, but not the zero row, and
       survey cannot represent that census with the phase-2 joint
       probabilities."
    )
  }
  stratum <- first_var(args$strata[[2]])
  if (!is_null(stratum)) {
    lost <- setdiff(unique(stratum), unique(stratum[subset]))
    if (length(lost) > 0L && all(zero[stratum %in% lost])) {
      refuse(
        "The phase-2 stratum of the zero row has no unit that could be drawn in
         phase 2, and survey stops on a phase-2 stratum without a phase-2 row."
      )
    }
  }
  invisible(NULL)
}

#' Compute the phase-1 term of a two-phase variance
#'
#' The phase-1 matrix is computed by survey's formula, with the number of
#' units of each phase-1 stratum matched to the phase-2 rows by stratum. The
#' full matrix is then combined from the two phases as in survey. With the
#' counts matched, the phase-1 matrix cancels a constant within each stratum,
#' so the variance of a total does not depend on the level of the outcome.
#'
#' A stage drawn with replacement has no finite population correction, and
#' its units pair as in a stratum drawn with probability zero, as in the
#' one-phase export. Its expected hits are not a probability, because a unit
#' can be hit twice.
#' @noRd
twophase_phase1_aligned <- function(result) {
  design1 <- result$phase1$full
  if (
    !inherits(result, "twophase2") ||
      !is.null(design1$dcheck) ||
      isTRUE(design1$phase1_is_iid)
  ) {
    return(result)
  }
  subset <- result$subset
  n <- sum(subset)
  with_replacement <- is.null(design1$fpc$popsize)
  phase1 <- Matrix::sparseMatrix(
    i = integer(),
    j = integer(),
    x = numeric(),
    dims = c(n, n)
  )
  for (stage in seq_len(NCOL(design1$cluster))) {
    id <- design1$cluster[, stage]
    strata <- design1$strata[, stage]
    first <- rep(FALSE, length(id))
    first[subset] <- !duplicated(id[subset])
    count <- stats::ave(seq_along(id), strata, FUN = function(k) {
      rep(length(unique(id[k])), length(k))
    })
    prob <- design1$allprob[first, stage]
    if (!with_replacement) {
      prob[is.infinite(design1$fpc$popsize[first, stage])] <- 0
    }
    stage_check <- stratified_dcheck(
      strata[first],
      prob,
      count[first],
      with_replacement
    )
    expand <- Matrix::sparseMatrix(
      i = seq_len(n),
      j = match(id[subset], id[first]),
      x = 1,
      dims = c(n, sum(first))
    )
    this_stage <- expand %*% stage_check %*% Matrix::t(expand)
    phase1 <- phase1 + this_stage - phase1 * this_stage
  }
  phase2 <- result$dcheck$phase2
  result$dcheck$phase1 <- phase1
  result$dcheck$full <- phase1 + phase2 - phase1 * phase2
  result
}

#' The call survey keeps, as a caller would have typed it
#'
#' survey stores the call on the design and prints it. Through `do.call()`
#' every argument is passed as its value, which would print the data frame in
#' full. The data, and any other object passed as a value (a `ppsmat`, for
#' example), are replaced by a name. Formulas, lists of formulas and single
#' settings stay as given. The call describes the survey constructor only.
#' Evaluating it does not rebuild the export, whose weights, cluster levels
#' and class are set after that call.
#' @noRd
survey_export_call <- function(fn, args) {
  args <- args[!vapply(args, is_null, logical(1))]
  is_formula_list <- function(a) {
    is.list(a) &&
      !is.data.frame(a) &&
      all(vapply(a, function(e) is_null(e) || inherits(e, "formula"), NA))
  }
  for (nm in names(args)) {
    a <- args[[nm]]
    readable <- inherits(a, "formula") ||
      is_formula_list(a) ||
      (is.atomic(a) && length(a) <= 1L)
    if (!readable) {
      args[[nm]] <- as.name(nm)
    }
  }
  as.call(c(as.name(fn), args))
}
