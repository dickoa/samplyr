#' Stop with an error for a phase 2 that survey's two-phase estimator cannot
#' represent
#'
#' `survey::twophase()` builds the phase-2 variance of an unequal-probability
#' selection from a joint probability matrix only. It ignores a Brewer
#' specification, `method = "approx"` and `"simple"` drop `pps` altogether,
#' and a user's `pps` value gives a wrong total and a zero variance.
#'
#' Phase 2's frame is the phase-1 sample, so samplyr computes that matrix
#' itself for one PPS stage without replacement. The supported methods are
#' those whose joint probabilities are positive for every pair: exact for
#' Sampford, CPS and Brewer in a small pool, the high-entropy approximation
#' otherwise. Systematic PPS is excluded, because some of its pairs can have
#' a zero joint probability, and the variance estimator is then biased
#' regardless of the matrix. Units of several rows are also excluded,
#' because survey reads the matrix by rows. Any other unequal-probability
#' phase 2, and a `pps` argument, stop with an error.
#' @param spec2 The phase-2 description, or NULL for an activation phase,
#'   which is equal-probability by construction.
#' @param multirow Whether a phase-2 unit spans several phase-1 rows.
#' @return TRUE when phase 2 is exported with the joint matrix, FALSE when it
#'   requires no `pps`.
#' @noRd
check_twophase_phase2_family <- function(
  spec2,
  user_pps,
  method = NULL,
  multirow = FALSE,
  call = caller_env()
) {
  if (!is_null(user_pps)) {
    abort_samplyr(
      c(
        "{.arg pps} cannot be used for a two-phase sample.",
        "x" = "{.fn survey::twophase} does not use it for the phase-2 variance,
               so the variance would not match the specification."
      ),
      class = "samplyr_error_twophase_phase2_pps",
      call = call
    )
  }
  if (is_null(spec2)) {
    return(FALSE)
  }
  refused <- twophase_phase2_problem(spec2$stage, multirow)
  if (!is_null(refused)) {
    abort_problem(refused, call = call)
  }
  joint_route <- twophase_joint_route(spec2$stage)
  if (joint_route && !is_null(method) && !identical(method, "full")) {
    methods <- spec2$stage[[1]]$method
    abort_samplyr(
      c(
        "A phase 2 drawn with {.val {methods}} requires {.code method =
         \"full\"}.",
        "x" = "Only {.code method = \"full\"} uses the joint probabilities of
               phase 2, which {.code method = \"{method}\"} would omit."
      ),
      class = "samplyr_error_twophase_phase2_pps",
      call = call
    )
  }
  joint_route
}

#' A phase 2 that survey's two-phase estimator cannot represent
#'
#' Unequal-probability phases require a joint matrix, supplied at export
#' only on the route `twophase_joint_route()` names.
#' @param entries The phase-2 stages, each with `kind`, `unequal` and
#'   `method`.
#' @noRd
twophase_phase2_problem <- function(entries, multirow) {
  equal_wr <- vapply(
    entries,
    function(e) {
      identical(e$kind, "wr") && !isTRUE(e$unequal)
    },
    logical(1)
  )
  if (any(equal_wr)) {
    return(problem(
      "samplyr_error_twophase_phase2_wr",
      c(
        "Phase 2 must be drawn without replacement for a two-phase export.",
        "x" = "{.fn survey::twophase} treats phase 2 as a subset of the phase-1
               rows, in which a unit cannot appear more than once.",
        "i" = "Draw phase 2 without replacement, for example with {.val
               srswor}."
      ),
      note = "Phase 2 is drawn with replacement, which survey's two-phase
       estimator cannot represent. Draw it without replacement",
      phase = 2L
    ))
  }
  unequal <- vapply(entries, function(e) e$unequal, logical(1))
  if (!any(unequal)) {
    return(NULL)
  }
  methods <- unique(vapply(entries[unequal], function(e) e$method, ""))
  if (twophase_joint_route(entries)) {
    if (!multirow) {
      return(NULL)
    }
    return(problem(
      "samplyr_error_twophase_phase2_pps",
      c(
        "A phase 2 of clusters with several rows drawn with {.val {methods}}
         cannot be exported as two phases.",
        "x" = "{.fn survey::twophase} indexes the phase-2 joint probabilities
               by row, which does not give the variance of a selection of
               clusters.",
        "i" = "The weights in {.field .weight} are unchanged. For a two-phase
               variance, draw the clusters with equal probabilities, or phase 2
               by elements."
      ),
      note = paste0(
        "Phase 2 draws clusters of several rows with ",
        paste(methods, collapse = ", "),
        ", and survey's two-phase estimator reads their joint",
        " probabilities row by row"
      ),
      phase = 2L
    ))
  }
  problem(
    "samplyr_error_twophase_phase2_pps",
    c(
      "Two-phase export does not support {.val {methods}} at phase 2.",
      "x" = "{.fn survey::twophase} computes a phase-2 variance for
             unequal-probability, balanced or spatial selection only from
             a joint probability matrix, which this export supplies for a
             single-stage phase 2 drawn with {.or {.val
             {twophase_joint_methods}}}.",
      "i" = "The weights are valid for point estimates. Draw phase 2 with
             one of those methods, or with equal probabilities, for a
             two-phase variance."
    ),
    note = paste0(
      "No two-phase variance for ",
      paste(methods, collapse = ", "),
      " at phase 2. A single-stage phase 2 drawn with ",
      paste(twophase_joint_methods, collapse = ", "),
      " is exported with its joint probabilities"
    ),
    phase = 2L
  )
}

#' Whether phase 2 takes the joint-matrix route
#' @noRd
twophase_joint_route <- function(entries) {
  any(vapply(entries, function(e) e$unequal, logical(1))) &&
    length(entries) == 1L &&
    identical(entries[[1]]$kind, "pps_wor") &&
    entries[[1]]$method %in% twophase_joint_methods
}

#' Phase-2 methods whose joint probabilities are supplied in the two-phase
#' export
#' @noRd
twophase_joint_methods <- c(
  "pps_sampford",
  "pps_cps",
  "pps_brewer",
  "pps_sps",
  "pps_pareto"
)

#' Whether a unit of phase 2's first stage spans several rows of its frame,
#' the phase-1 sample
#' @noRd
twophase_phase2_multirow <- function(phase1, design2, stages2) {
  stage <- design2$stages[[stages2[1]]]
  if (is_null(stage$clusters)) {
    return(FALSE)
  }
  vars <- stage$clusters$vars
  if (!isFALSE(stage$clusters$nest)) {
    vars <- c(stage$strata$vars, vars)
  }
  vctrs::vec_duplicate_any(as.data.frame(phase1)[unique(vars)])
}

#' Phase 2's joint inclusion probabilities, over its rows in order
#'
#' Computed on the phase-1 sample, which is the frame phase 2 was drawn
#' from. A phase-2 unit lies within one phase-1 unit (`execute()` rejects one
#' that spans several) and the phase bridge is unique on phase-1 rows, so
#' each phase-2 unit is one row, and the matrix, in order of first
#' appearance, is in row order.
#' @noRd
twophase_phase2_joint <- function(
  df,
  prev_phase,
  design,
  stages_executed,
  entry
) {
  frame <- as.data.frame(prev_phase$sample)
  rows <- as.data.frame(df)
  row_col <- phase_row_column(prev_phase$sample)
  if (row_col %in% names(rows) && !anyNA(rows[[row_col]])) {
    # Two hits of one phase-1 unit share every column but their position.
    key <- free_name(c(names(frame), names(rows)), "phase_row")
    frame[[key]] <- seq_len(nrow(frame))
    rows[[key]] <- rows[[row_col]]
  }
  drop_joint_first_moments(compute_stage_jip(
    df,
    frame,
    design,
    entry$stage,
    stages_executed,
    rows = rows
  ))
}

#' Is phase 2 drawn across the units phase 1 selected?
#'
#' When phase 1 selects clusters and phase 2 selects smaller units without
#' staying inside each of them, [survey::twophase()]'s variance of a total
#' is unbiased over repeated samples but unstable in any one, the more so as
#' the outcome's level is large next to its spread. A mean or a ratio is
#' linearized on residuals, which removes the level. Phase 2 drawn within
#' each phase-1 unit, or selecting entire phase-1 units, is stable. Read on
#' the phase-1 rows, which contain the phase-2 design's variables because
#' they were its frame.
#' @noRd
twophase_across_units <- function(df1, spec1, design2, stages2) {
  psu1 <- spec1$stage[[1]]$unit$id
  first2 <- export_stage_spec(df1, design2, stages2[1])$stage[[1]]
  stratum2 <- if (length(first2$strata$user)) {
    group_ids(df1, first2$strata$user)
  } else {
    rep(1L, nrow(df1))
  }
  twophase_finer_than_psu(df1, spec1, design2, stages2) &&
    any(units_per_group(psu1, stratum2) > 1L)
}

#' @noRd
units_per_group <- function(ids, by) {
  tapply(ids, by, function(v) length(unique(v)))
}

#' Does phase 2 select units smaller than phase 1's primary units?
#'
#' Read on the phase-1 rows, which contain the phase-2 design's variables.
#' An unclustered phase 1 has rows for primary units, so never.
#' @noRd
twophase_finer_than_psu <- function(df1, spec1, design2, stages2) {
  psu1 <- spec1$stage[[1]]$unit$id
  first2 <- export_stage_spec(df1, design2, stages2[1])$stage[[1]]
  any(units_per_group(first2$unit$id, psu1) > 1L)
}

#' Does phase 2 subsample inside units phase 1's final stage drew with
#' replacement?
#'
#' Each hit is a separate unit, and only random hits count: a unit selected
#' once by a certainty rule adds no with-replacement variance.
#' `survey::twophase()` with `method = "full"` omits much of the variance
#' between those hits, whether phase 2 is selected within each hit, within
#' each cluster or across clusters. Read on the phase-1 rows, which contain
#' phase 2's variables and phase 1's hit numbers. The rows of a phase 1
#' changed after execution may not contain every hit, so for such a phase 1
#' no hit is counted as certain.
#' @param complete Whether phase 1 is as executed.
#' @noRd
twophase_subsamples_wr_units <- function(
  df1,
  spec1,
  design1,
  stages1,
  design2,
  stages2,
  complete = TRUE
) {
  last <- stages1[length(stages1)]
  if (!identical(survey_stage_kind(design1$stages[[last]]$draw_spec), "wr")) {
    return(FALSE)
  }
  # Units selected once by a certainty rule add no with-replacement variance.
  entry <- list(
    prob = spec_stage_prob(df1, last),
    certainty = df1[[stage_column("certainty", last)]]
  )
  random <- !complete |
    !export_stage_sure(entry, design1$stages[[last]]$draw_spec, nrow(df1))
  if (!any(random)) {
    return(FALSE)
  }
  first2 <- export_stage_spec(df1, design2, stages2[1])$stage[[1]]
  any(
    units_per_group(first2$unit$id[random], stage_path_ids(spec1)[random]) > 1L
  )
}

#' A phase 2 inside with-replacement units, rejected with `method = "full"`
#' @noRd
twophase_wr_subsample_problem <- function(
  df1,
  spec1,
  design1,
  stages1,
  design2,
  stages2,
  complete = TRUE
) {
  if (
    !twophase_subsamples_wr_units(
      df1,
      spec1,
      design1,
      stages1,
      design2,
      stages2,
      complete = complete
    )
  ) {
    return(NULL)
  }
  last <- stages1[length(stages1)]
  units <- c(
    design1$stages[[last]]$clusters$vars,
    paste0(".phase1_draw_", last)
  )
  problem(
    "samplyr_error_twophase_wr_subsample",
    c(
      "This two-phase design cannot be exported with
       {.code method = \"full\"}.",
      "x" = "Phase 2 is drawn within the units selected with replacement at the
             last stage of phase 1, and {.fn survey::twophase} omits much of
             the variance between their hits.",
      "x" = if (!complete) {
        "Phase 1 was modified after execution, so its rows may not contain
         every hit, and none of them is treated as certain."
      },
      "i" = "Draw the units within them as a stage of phase 1, with {.code
             add_stage() |> draw(frac = 1)}, and phase 2 within each hit, with
             {.code stratify_by({paste(units, collapse = ', ')})}. The sample
             is then exported as one phase. See {.help as_svydesign}."
    ),
    note = "Phase 2 is drawn within units selected with replacement at the
     last stage of phase 1, and the full two-phase covariance omits much of
     the variance between their hits. Draw those units as a stage of phase 1 and
     phase 2 within each hit, which exports as one phase",
    determined_by = "frame"
  )
}

#' Do `method = "approx"` and `"simple"` overstate this sample's variance?
#'
#' survey estimates the phase-1 part of their variance from the phase-2
#' rows, weighting each phase-1 primary unit by its probability of entering
#' phase 2, which survey reads from the unit's first row. When phase 2
#' subsamples inside the primary units, that is the probability of a row,
#' whereas the unit itself is in phase 2 with certainty, so the phase-1 part
#' is overstated. When phase 2 selects entire primary units, or every row,
#' survey reads the correct probability.
#' @noRd
twophase_approx_overstates <- function(df1, spec1, design2, stages2, all_rows) {
  !all_rows && twophase_finer_than_psu(df1, spec1, design2, stages2)
}

#' @noRd
warn_twophase_approx <- function(
  method,
  design1,
  stages1,
  call = caller_env()
) {
  units <- design1$stages[[stages1[1]]]$clusters$vars
  warn_samplyr(
    c(
      "With {.code method = \"{method}\"}, the phase-1 variance of this sample
       is overstated.",
      "x" = "Phase 2 is drawn within the phase-1 units ({.field {units}}). {.fn
             survey::twophase} weights each of those units by the probability
             of a row to enter phase 2, whereas the unit itself is in phase 2
             with certainty.",
      "i" = "Only the variance is affected, and the weights in {.field .weight}
             are unchanged.",
      "i" = "With {.code method = \"full\"}, the probability of each stage is
             used when it can be derived from the finite population corrections
             of phase 1. See {.help as_svydesign}."
    ),
    class = "samplyr_warning_twophase_approximation",
    call = call
  )
}

#' @noRd
twophase_across_units_problem <- function(
  df1,
  spec1,
  design2,
  stages2,
  design1,
  stages1
) {
  if (!twophase_across_units(df1, spec1, design2, stages2)) {
    return(NULL)
  }
  units <- design1$stages[[stages1[1]]]$clusters$vars
  if (is_multi_hit_method(design1$stages[[stages1[1]]]$draw_spec)) {
    # Each hit is a separate unit, identified by its hit number in phase 2.
    units <- c(units, paste0(".phase1_draw_", stages1[1]))
  }
  problem(
    "samplyr_warning_twophase_across_units",
    c(
      "Phase 2 was drawn across the units phase 1 selected, so the variance
       of a total can be unstable.",
      "x" = "{.fn survey::twophase} gives the variance of a total that is
             right over repeated samples but can be negative (a
             {.code NaN} standard error) or far off in one sample, the more
             so as the outcome's mean is large next to its spread.",
      "i" = "A mean, a ratio or a proportion is linearized on residuals
             from the estimate, which removes the outcome's level. Estimate
             a total as the known population size times the mean.",
      "i" = "The weights in {.field .weight} and the point estimates are
             unchanged.",
      "i" = "Phase 2 drawn within each phase-1 unit, with
             {.code stratify_by({paste(units, collapse = ', ')})} and at
             least two units in each stratum, avoids it. See
             {.help as_svydesign}."
    ),
    note = "Phase 2 is drawn across the units phase 1 selected, so the variance
     of a total can be unstable. Estimate a total as the known population size
     times the mean, or draw phase 2 within each phase-1 unit with at least
     two units in each stratum",
    effect = "approximate",
    phase = 2L,
    determined_by = "frame"
  )
}

#' Export a two-phase sample through survey::twophase()
#'
#' Phase 1 is the sample the phase-2 design was executed on. Each phase's
#' terms are built against the other phase's names, the phase-2 columns are
#' joined onto every phase-1 row, and a free-named indicator marks the rows
#' phase 2 reached.
#' @noRd
build_twophase_svydesign <- function(
  df,
  design,
  stages_executed,
  prev_phase,
  method,
  dots,
  call = caller_env()
) {
  prepared <- twophase_svydesign_args(
    df,
    design,
    stages_executed,
    prev_phase,
    method,
    dots,
    call = call
  )
  result <- survey_twophase(prepared$args, call = call)
  # Checked after survey accepts the phases, so survey's own errors come first.
  if (any(prepared$lonely1 > 0L)) {
    if (prepared$use_weights) {
      warn_twophase_phase1_lonely(
        prepared$lonely1,
        prepared$design1,
        call = call
      )
    } else {
      abort_twophase_phase1_lonely(
        prepared$lonely1,
        prepared$design1,
        call = call
      )
    }
  }
  lonely2 <- twophase_phase2_lonely(
    prepared$spec2,
    prepared$design2,
    prepared$row2
  )
  if (prepared$joint_route) {
    result <- twophase_phase2_syg(
      result,
      prepared$n2,
      lonely = lonely2,
      call = call
    )
  } else if (length(lonely2) > 0L) {
    warn_twophase_phase2_lonely(
      twophase_lonely_strata(prepared, lonely2),
      prepared$use_weights,
      call = call
    )
  }
  result
}

#' The number of phase-2 strata the lonely rows fall in
#' @noRd
twophase_lonely_strata <- function(prepared, lonely2) {
  stratum <- prepared$spec2$stage[[1]]$strata$id
  if (is_null(stratum)) {
    return(1L)
  }
  vctrs::vec_unique_count(stratum[prepared$row2][lonely2])
}

#' Warn about a phase-2 stratum of one unit drawn from several
#'
#' With `method = "full"`, `survey::twophase()` gives such a unit a
#' variance term with no pair to compare and does not read
#' `survey.lonely.psu`. The expected estimate then adds the products of the
#' outcome over the pairs never drawn together, so it overstates the
#' variance of an outcome of one sign. The approximate methods compute
#' phase 2 by survey's one-phase code, which reads the option.
#' @noRd
warn_twophase_phase2_lonely <- function(
  n_lonely,
  use_weights,
  call = caller_env()
) {
  failing <- identical(getOption("survey.lonely.psu", "fail"), "fail")
  if (use_weights && !failing) {
    return(invisible(NULL))
  }
  effect <- if (use_weights) {
    "{.pkg survey} computes the phase-2 variance as for one phase, and under
     its default {.code survey.lonely.psu = \"fail\"}, it stops with an error
     when a standard error is requested."
  } else {
    "{.fn survey::twophase} gives such a unit a variance term without a pair of
     units, and {.code survey.lonely.psu} has no effect, so the variance of an
     outcome of constant sign is overstated, more so as the level of the
     outcome is larger."
  }
  warn_samplyr(
    c(
      "In phase 2, {n_lonely} strat{?um/a} ha{?s/ve} a single sampled unit
       selected among several.",
      "i" = effect,
      "i" = "Draw at least two units outside certainty in each phase-2
             stratum ({.code min_n = 2} in {.fn draw}), or merge such strata
             before drawing phase 2."
    ),
    class = "samplyr_warning_lonely_psu",
    stage = 1L,
    phase = 2L,
    n_strata = n_lonely,
    call = call
  )
}

#' A phase 1 whose unequal probabilities survey's two-phase estimator lacks
#' @noRd
twophase_phase1_problem <- function(prev_phase) {
  unsupported1 <- phase1_pps_methods(prev_phase, kinds = "unsupported")
  if (length(unsupported1) > 0L) {
    return(problem(
      "samplyr_error_variance_method_unsupported",
      c(
        "A two-phase sample whose phase 1 was drawn with {.val {unsupported1}}
         cannot be exported by linearization.",
        "x" = "No linearization variance estimator is available for this
               method and its declared constraints, at either phase.",
        "i" = "Only the variance is affected, and the weights in {.field
               .weight} are unchanged.",
        "i" = "For a variance, the phase-1 units can be treated as drawn with
               replacement, in an ultimate-cluster design. See {.help
               as_svydesign}."
      ),
      note = paste0(
        "Phase 1 was drawn with ",
        unsupported1[1],
        ", which has no linearization variance estimator"
      ),
      phase = 1L,
      determined_by = "frame"
    ))
  }
  pps1 <- phase1_pps_methods(prev_phase)
  if (length(pps1) > 0L) {
    return(problem(
      "samplyr_error_twophase_phase1_pps",
      c(
        "A two-phase sample whose phase 1 was drawn with {.val {pps1}} cannot
         be exported as two phases.",
        "x" = "{.fn survey::twophase} has no {.arg pps} specification at phase
               1, so the unequal inclusion probabilities of phase 1 are not
               represented in its variance.",
        "i" = "Only the variance is affected, and the weights in {.field
               .weight} are unchanged.",
        "i" = "For a variance, the phase-1 units can be treated as drawn with
               replacement, in an ultimate-cluster design. See {.help
               as_svydesign}."
      ),
      note = paste0(
        "survey::twophase() accepts no pps specification at phase 1,",
        " which was drawn with ",
        pps1[1],
        ". The ultimate-cluster approximation in ?as_svydesign is",
        " conservative"
      ),
      phase = 1L,
      determined_by = "frame"
    ))
  }
  NULL
}

#' Poisson sampling in either phase, which the two-phase export does not
#' support
#' @noRd
twophase_poisson_problem <- function(design1, stages1, design2, stages2) {
  in_phase1 <- "rs_poisson" %in% stage_kinds(design1, stages1)
  if (!in_phase1 && !"rs_poisson" %in% stage_kinds(design2, stages2)) {
    return(NULL)
  }
  problem(
    "samplyr_error_twophase_poisson",
    c(
      "Two-phase export does not support Poisson sampling in either phase.",
      "i" = "The current two-phase bridge cannot represent the random sample-size variance."
    ),
    note = "Two-phase export does not support Poisson sampling in either phase",
    determined_by = if (in_phase1) "frame" else "design"
  )
}

#' The arguments of survey::twophase() for a two-phase sample
#'
#' Everything `build_twophase_svydesign()` computes before calling survey,
#' its errors and warnings included, so `variance_estimators()` can read
#' the same arguments without calling it.
#' @return A list of `args`, and of what the joint-probability route requires
#'   afterwards: `joint_route`, `spec2`, `design2`, `row2` and `n2`. Also
#'   the phase-1 strata of one unit per stage (`lonely1`), `design1` and
#'   `use_weights`, for the check made once survey accepts the phases.
#' @noRd
twophase_svydesign_args <- function(
  df,
  design,
  stages_executed,
  prev_phase,
  method,
  dots,
  call = caller_env()
) {
  phase1 <- prev_phase$sample
  phase1_status <- sample_realization_status(phase1)
  design1 <- prev_phase$design %||% get_design(phase1)
  stages1 <- prev_phase$stages %||% get_stages_executed(phase1)
  # A phase-1 unit found empty is a zero row that phase 2 did not reach.
  # Phase 2's design identifies phase 1's hits by their draw columns.
  df1 <- with_phase_draw_columns(
    export_rows(phase1, design1, stages1, call = call),
    phase1
  )
  df2 <- df
  design2 <- design

  refused <- twophase_phase1_problem(prev_phase)
  if (!is_null(refused)) {
    abort_problem(refused, call = call)
  }

  spec1 <- export_stage_spec(df1, design1, stages1, phase = 1L)
  spec2 <- export_stage_spec(df2, design2, stages_executed, phase = 2L)

  # Checked before the bridge, so that a linkage error does not replace it.
  refused <- twophase_poisson_problem(
    design1,
    stages1,
    design2,
    stages_executed
  )
  if (!is_null(refused)) {
    abort_problem(refused, call = call)
  }

  row_col <- phase_row_column(phase1)
  bridge_vars <- if (phase_rows_linked(df2, row_col, nrow(phase1))) {
    # Zero rows for empty units follow the phase-1 rows and link nothing.
    df1[[row_col]] <- c(
      seq_len(nrow(phase1)),
      rep(NA_integer_, nrow(df1) - nrow(phase1))
    )
    row_col
  } else {
    resolve_phase_bridge(
      survey_key_vars(design1, stages1, df1),
      survey_key_vars(design2, stages_executed, df2),
      df1,
      df2,
      call = call
    )
  }

  # Generated names avoid every column of both phases.
  id_info1 <- spec_survey_ids(
    spec1,
    df1,
    synthesize_unclustered = TRUE,
    prefix = "p1_",
    taken = names(df2),
    call = call
  )
  df1 <- id_info1$df
  id_info2 <- spec_survey_ids(
    spec2,
    df2,
    synthesize_unclustered = TRUE,
    prefix = "p2_",
    taken = names(df1),
    call = call
  )
  df2 <- id_info2$df
  id_vars2 <- id_info2$id_vars

  ids_formula1 <- survey_ids_formula(id_info1$id_vars)
  ids_formula2 <- survey_ids_formula(id_vars2)

  # Each phase keeps the strata of every stage it represents.
  strata1 <- spec_survey_strata(
    spec1,
    df1,
    id_stage_indices = id_info1$stage_indices,
    prefix = "p1_",
    taken = names(df2)
  )
  df1 <- strata1$df
  strata2 <- spec_survey_strata(
    spec2,
    df2,
    id_stage_indices = id_info2$stage_indices,
    prefix = "p2_",
    taken = names(df1)
  )
  df2 <- strata2$df

  fpc1 <- survey_fpc_info(
    df1,
    design1,
    stages1,
    id_info1$stage_indices,
    taken = names(df2)
  )
  df1 <- fpc1$df
  fpc2 <- survey_fpc_info(
    df2,
    design2,
    stages_executed,
    id_info2$stage_indices,
    taken = names(df1)
  )
  df2 <- fpc2$df

  joint_route <- check_twophase_phase2_family(
    spec2,
    dots[["pps"]],
    method,
    multirow = twophase_phase2_multirow(phase1, design2, stages_executed),
    call = call
  )

  strata2_extra <- setdiff(strata2$vars, names(df1))
  id_vars2_extra <- setdiff(id_vars2, names(df1))

  # Phase 1 also has .fpc_k, so phase 2's terms are renamed.
  taken_all <- union(names(df1), names(df2))
  fpc2_vars <- fpc2$fpc_vars
  fpc2_vars_renamed <- character(0)
  for (v in fpc2_vars) {
    fpc2_vars_renamed <- c(
      fpc2_vars_renamed,
      free_name(
        c(taken_all, fpc2_vars_renamed),
        sub("^\\.fpc_", ".fpc_phase2_", v)
      )
    )
  }
  fpc2_rename_map <- setNames(fpc2_vars_renamed, fpc2_vars)
  weight2_col <- free_name(
    c(taken_all, fpc2_vars_renamed),
    ".weight_phase2"
  )

  analysis_cols <- setdiff(
    names(df),
    unique(c(
      protected_sample_cols(df1, design1, stages1),
      protected_sample_cols(df2, design2, stages_executed),
      bridge_vars
    ))
  )
  # Phase 2's values win on its rows, phase 1's are kept on the others.
  shared1 <- df1[intersect(analysis_cols, names(df1))]
  df1[names(shared1)] <- NULL
  row1_col <- free_name(c(names(df1), names(df2)), ".row_phase1")
  df1[[row1_col]] <- seq_len(nrow(df1))
  phase2_cols_needed <- unique(
    c(
      bridge_vars,
      id_vars2_extra,
      strata2_extra,
      fpc2_vars,
      setdiff(names(df2), names(df1)),
      analysis_cols,
      ".weight"
    )
  )
  phase2_cols_needed <- intersect(phase2_cols_needed, names(df2))

  df2_join <- df2[, phase2_cols_needed, drop = FALSE]
  row2_col <- free_name(c(taken_all, fpc2_vars_renamed), ".row_phase2")
  df2_join[[row2_col]] <- seq_len(nrow(df2_join))
  if (".weight" %in% names(df2_join)) {
    names(df2_join)[names(df2_join) == ".weight"] <- weight2_col
  }
  if (length(fpc2_rename_map) > 0) {
    idx <- match(names(fpc2_rename_map), names(df2_join))
    names(df2_join)[idx] <- fpc2_rename_map
  }

  df_combined <- df1 |>
    left_join(
      df2_join,
      by = bridge_vars,
      # Backstop the validated phase bridge.
      na_matches = "never",
      relationship = "one-to-many"
    )

  phase2_col <- free_name(names(df_combined), ".phase2")
  df_combined[[phase2_col]] <- !is.na(df_combined[[weight2_col]])
  in_phase2 <- df_combined[[phase2_col]]
  if (!any(in_phase2)) {
    abort_samplyr(
      c(
        "The phase-2 rows cannot be matched to the phase-1 rows by their
         identifiers.",
        "i" = "Declare with {.fn cluster_by} an identifier that is present in
               both phases and identifies the phase-1 rows reached in phase 2."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }
  row2 <- df_combined[[row2_col]][in_phase2]
  df_combined[[row2_col]] <- NULL
  df_combined <- keep_phase1_values(
    df_combined,
    shared1,
    df_combined[[row1_col]],
    in_phase2
  )
  df_combined[[row1_col]] <- NULL
  df_combined <- complete_phase2_strata(df_combined, strata2)
  cond_col <- free_name(names(df_combined), ".weight_phase2_cond")
  df_combined[[cond_col]] <- ifelse(
    in_phase2,
    df_combined[[weight2_col]] / df_combined$.weight,
    NA_real_
  )
  if (any(!is.finite(df_combined[[cond_col]][in_phase2]))) {
    abort_samplyr(
      "After the phases are matched, some phase-2 conditional weights are not
       finite.",
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }
  prob1_col <- free_name(names(df_combined), ".prob_1")
  df_combined[[prob1_col]] <- 1 / df_combined$.weight
  prob2_col <- free_name(names(df_combined), ".prob_2")
  df_combined[[prob2_col]] <- ifelse(
    in_phase2,
    1 / df_combined[[cond_col]],
    NA_real_
  )

  # Use exact list lookup to avoid partial argument matching.
  pps_arg <- dots[["pps"]]
  dots[["pps"]] <- NULL

  fpc2_formula <- if (length(fpc2_vars_renamed) == 0) {
    NULL
  } else {
    survey_formula_from_vars(fpc2_vars_renamed)
  }

  use_weights <- !is_null(method) && method %in% c("approx", "simple")
  refused <- if (!use_weights) {
    twophase_wr_subsample_problem(
      df1,
      spec1,
      design1,
      stages1,
      design2,
      stages_executed,
      complete = phase1_status$ok
    )
  }
  if (!is_null(refused)) {
    abort_problem(refused, call = call)
  }

  # One probability term per ID stage unless the FPCs include it.
  n_id_stages <- max(
    length(id_info1$id_vars),
    length(id_vars2)
  )
  certain_wr1 <- phase_wr_stages_certain(phase1, design1, stages1)
  fpc_covers_stages <- spec_fpc_states_probabilities(
    spec1,
    id_info1$stage_indices,
    fpc1$scale,
    certain_wr1
  ) &&
    spec_fpc_states_probabilities(
      spec2,
      id_info2$stage_indices,
      fpc2$scale
    )

  # A phase 2 taking every phase-1 row adds no variance, and survey cannot
  # read its all-one probabilities next to a matrix.
  if (
    joint_route &&
      all(in_phase2) &&
      all(is_certainty_probability(1 / df_combined[[cond_col]]))
  ) {
    joint_route <- FALSE
  }

  if (joint_route) {
    # survey reads phase 2's probabilities off `probs` next to the matrix.
    phase1_covered <- spec_fpc_states_probabilities(
      spec1,
      id_info1$stage_indices,
      fpc1$scale,
      certain_wr1
    )
    check_twophase_stage_probs(
      length(id_info1$id_vars),
      FALSE,
      phase1_covered,
      call = call
    )
    joint <- twophase_phase2_joint(
      df,
      prev_phase,
      design2,
      stages_executed,
      spec2$stage[[1]]
    )
    probs_arg <- list(
      if (!phase1_covered) survey_formula_from_vars(prob1_col),
      survey_formula_from_vars(prob2_col)
    )
    # The matrix accounts for phase 2's strata and certainty units.
    strata2$formula <- NULL
    # survey's default tolerance zeroes small covariances.
    pps_arg <- list(
      NULL,
      survey::ppsmat(joint[row2, row2, drop = FALSE], tolerance = 0)
    )
  } else {
    check_twophase_stage_probs(
      n_id_stages,
      use_weights,
      fpc_covers_stages,
      call = call
    )
  }

  probs_arg <- if (joint_route) {
    probs_arg
  } else if (use_weights || fpc_covers_stages) {
    NULL
  } else {
    list(
      survey_formula_from_vars(prob1_col),
      survey_formula_from_vars(prob2_col)
    )
  }
  weights_arg <- if (use_weights) {
    list(
      stats::as.formula("~.weight"),
      survey_formula_from_vars(cond_col)
    )
  } else {
    NULL
  }

  args <- c(
    list(
      id = list(ids_formula1, ids_formula2),
      strata = list(strata1$formula, strata2$formula),
      probs = probs_arg,
      weights = weights_arg,
      fpc = list(fpc1$formula, fpc2_formula),
      subset = survey_formula_from_vars(phase2_col),
      data = df_combined,
      method = method,
      pps = pps_arg
    ),
    dots
  )
  approximate <- twophase_across_units_problem(
    df1,
    spec1,
    design2,
    stages_executed,
    design1,
    stages1
  )
  if (!is_null(approximate)) {
    warn_problem(approximate, call = call)
  }
  if (
    use_weights &&
      twophase_approx_overstates(
        df1,
        spec1,
        design2,
        stages_executed,
        all_rows = !anyNA(vctrs::vec_match(
          df1[seq_len(nrow(phase1)), bridge_vars, drop = FALSE],
          df2[, bridge_vars, drop = FALSE]
        ))
      )
  ) {
    warn_twophase_approx(method, design1, stages1, call = call)
  }
  lonely1 <- if (use_weights) {
    # With the approximate methods, phase 1's design is read on the phase-2
    # rows only.
    reached <- !is.na(vctrs::vec_match(
      df1[, bridge_vars, drop = FALSE],
      df2[, bridge_vars, drop = FALSE]
    ))
    stages <- id_info1$stage_indices
    spec_singletons(
      spec1,
      stages,
      unread = matrix(
        !reached,
        nrow = spec1$n_rows,
        ncol = max(1L, length(stages))
      ),
      count_read = TRUE
    )
  } else {
    spec_singletons(spec1, id_info1$stage_indices)
  }
  list(
    args = args,
    joint_route = joint_route,
    spec2 = spec2,
    design2 = design2,
    row2 = row2,
    n2 = sum(in_phase2),
    lonely1 = lonely1,
    design1 = design1,
    use_weights = use_weights
  )
}

#' Put phase-1 values back on the phase-1 rows phase 2 did not reach
#'
#' The export joins phase 2's columns onto every phase-1 row, so a column
#' present in both phases is empty outside phase 2. survey's phase-1 design,
#' and so `calibrate(phase = 2)`, reads those rows. Phase 2's value stays on
#' the phase-2 rows.
#' @param shared The phase-1 columns phase 2 also has, in phase-1 row order.
#' @param row1 The phase-1 row of each combined row.
#' @noRd
keep_phase1_values <- function(df_combined, shared, row1, in_phase2) {
  outside <- !in_phase2
  for (col in names(shared)) {
    value1 <- shared[[col]][row1]
    if (!col %in% names(df_combined)) {
      df_combined[[col]] <- value1
      next
    }
    df_combined[[col]] <- fill_outside_phase2(
      df_combined[[col]],
      value1,
      outside
    )
  }
  df_combined
}

#' Fill the rows outside phase 2, keeping phase 2's type where it can
#'
#' A factor gains the levels of the phase-1 values. Types with no common
#' type are both read as character.
#' @noRd
fill_outside_phase2 <- function(value2, value1, outside) {
  if (is.factor(value2) && (is.factor(value1) || is.character(value1))) {
    extra <- setdiff(
      unique(as.character(value1[outside])),
      c(levels(value2), NA)
    )
    out <- factor(as.character(value2), levels = c(levels(value2), extra))
    out[outside] <- as.character(value1[outside])
    return(out)
  }
  ptype <- tryCatch(
    vctrs::vec_ptype2(value2, value1),
    vctrs_error_incompatible_type = function(e) character()
  )
  if (is.character(ptype)) {
    value2 <- as.character(value2)
    value1 <- as.character(value1)
  }
  vctrs::vec_assign(
    vctrs::vec_cast(value2, ptype),
    outside,
    vctrs::vec_cast(value1[outside], ptype)
  )
}

#' Non-certainty phase-2 rows left alone in their phase-2 stratum
#' @noRd
twophase_phase2_lonely <- function(spec2, design2, row2) {
  entry <- spec2$stage[[1]]
  n2 <- length(row2)
  if (n2 == 0L) {
    return(integer(0))
  }
  stratum <- (entry$strata$id %||% rep(1L, spec2$n_rows))[row2]
  unit <- group_ids(
    data.frame(stratum = stratum, unit = entry$unit$id[row2]),
    c("stratum", "unit")
  )
  sure <- export_stage_sure(
    list(
      prob = if (!is_null(entry$prob)) entry$prob[row2],
      certainty = if (!is_null(entry$certainty)) entry$certainty[row2]
    ),
    design2$stages[[entry$stage]]$draw_spec,
    n2
  )
  non_cert <- !sure
  if (!any(non_cert)) {
    return(integer(0))
  }
  first <- non_cert & !duplicated(unit)
  n_units <- tabulate(stratum[first], nbins = max(c(0L, stratum)))
  which(non_cert & n_units[stratum] == 1L)
}

#' Make the phase-2 variance term the Sen-Yates-Grundy form
#'
#' `survey::twophase()` reads the phase-2 joint matrix in the
#' Horvitz-Thompson form only. For a PPS phase 2 that form is unbiased but
#' unstable, and it can be negative. Sen-Yates-Grundy is the same quadratic
#' form with each diagonal entry lowered by its row sum, as survey's
#' `ygvar.matrix()` computes it. Lowering the phase-2 and full matrices by
#' the same diagonal does not change the phase-1 term, their difference.
#' survey's subset method sets to zero only the entries whose rows have zero
#' values, so domains keep the form. An object with another layout stops
#' with an error instead of being left in the Horvitz-Thompson form.
#' @noRd
twophase_phase2_syg <- function(
  result,
  n2,
  lonely = integer(0),
  call = caller_env()
) {
  dcheck <- result$dcheck
  is_square <- function(m) {
    inherits(m, "Matrix") && identical(dim(m), c(n2, n2))
  }
  if (
    !inherits(result, "twophase2") ||
      !is_square(dcheck$phase2) ||
      !is_square(dcheck$full)
  ) {
    abort_samplyr(
      c(
        "A PPS phase 2 cannot be exported with the installed version of {.pkg
         survey}.",
        "x" = "The phase-2 joint probabilities are not found at the expected
               place in its two-phase object, so the Sen-Yates-Grundy form
               cannot be applied."
      ),
      class = "samplyr_error_twophase_phase2_pps",
      call = call
    )
  }
  diag_orig <- Matrix::diag(dcheck$phase2)
  lower <- Matrix::Diagonal(x = Matrix::rowSums(dcheck$phase2))
  phase2_syg <- Matrix::forceSymmetric(dcheck$phase2 - lower)
  full_syg <- Matrix::forceSymmetric(dcheck$full - lower)
  if (length(lonely) > 0L) {
    n_lonely <- length(lonely)
    opt <- getOption("survey.lonely.psu", "fail")
    if (identical(opt, "fail")) {
      abort_samplyr(
        c(
          "In phase 2, {n_lonely} strat{?um/a} ha{?s/ve} a single sampled unit
           not selected with certainty.",
          "x" = "The Sen-Yates-Grundy variance requires a pair of units in each
                 stratum, and {.code survey.lonely.psu = \"fail\"} does not
                 allow a stratum of one unit.",
          "i" = "Set {.code options(survey.lonely.psu = \"adjust\")} to center
                 such strata at the grand mean, {.code \"certainty\"} or {.code
                 \"remove\"} to omit their contribution to the phase-2
                 variance, or allocate at least two phase-2 units to each
                 stratum."
        ),
        class = "samplyr_error_lonely_psu",
        call = call
      )
    } else if (opt %in% c("certainty", "remove")) {
      # Zero row and column already drop the singleton's phase-2 term.
    } else if (identical(opt, "adjust")) {
      if (n2 < 2L) {
        abort_samplyr(
          c(
            "{.code survey.lonely.psu = \"adjust\"} requires at least two
             phase-2 units.",
            "i" = "Centering at the grand mean is not defined for a phase-2
                   sample of one unit."
          ),
          class = "samplyr_error_lonely_psu",
          call = call
        )
      }
      B <- Matrix::Matrix(-1 / n2, nrow = n2, ncol = n_lonely)
      B[cbind(lonely, seq_len(n_lonely))] <- 1 - 1 / n2
      adj <- B %*% Matrix::Diagonal(x = diag_orig[lonely]) %*% Matrix::t(B)
      phase2_syg <- Matrix::forceSymmetric(phase2_syg + adj)
      full_syg <- Matrix::forceSymmetric(full_syg + adj)
    } else {
      abort_samplyr(
        c(
          "{.code survey.lonely.psu = {.val {opt}}} is not supported for a
           phase 2 drawn with unequal probabilities.",
          "x" = "{.fn survey::twophase} computes the variance from a check
                 matrix that does not depend on the data, so the variances of
                 other strata cannot be averaged.",
          "i" = "Set {.code survey.lonely.psu} to {.val adjust}, {.val
                 certainty}, {.val remove} or {.val fail}."
        ),
        class = "samplyr_error_lonely_psu",
        call = call
      )
    }
  }
  result$dcheck$phase2 <- phase2_syg
  result$dcheck$full <- full_syg
  result
}
