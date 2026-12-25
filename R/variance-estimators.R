#' Which variance estimators a design supports
#'
#' `variance_estimators()` reports, for each variance estimator of
#' [as_svydesign()] and [as_svrepdesign()], whether the export of a sample
#' is supported, approximate or unsupported, and the condition the export
#' would raise. It has two uses:
#' - On a design, before selection, it shows which estimators the design
#'   and the frame allow, so that a design can be changed before
#'   fieldwork.
#' - On an executed sample, it reports which estimators the exports can
#'   apply to that sample.
#'
#' @details
#' # Estimators
#'
#' Each row is one estimator and the call that requests it:
#' - Taylor linearization, [as_svydesign()].
#' - Linearization with joint inclusion probabilities, [as_svydesign()] with
#'   a matrix from [joint_expectation()] passed as `pps`.
#' - The replicate types of [as_svrepdesign()]: the jackknife (`"JK1"`,
#'   `"JKn"`), balanced repeated replication (`"BRR"`, `"Fay"`), the
#'   bootstrap (`"bootstrap"`), the rescaled bootstrap (`"subbootstrap"`),
#'   the multistage rescaled bootstrap (`"mrbbootstrap"`), the
#'   Rao-Wu-Yue-Beaumont bootstrap (`"rwyb"`), random groups
#'   (`"random_groups"`), the generalized bootstrap (`"gen_boot"`) and
#'   Fay's generalized replication (`"fay_gen_rep"`).
#'
#' # A design, with or without a frame
#'
#' Without `frame`, the checks that depend on the frame are not run, and no
#' row has `determined_by = "frame"`. A stratum that may have one sampled
#' unit, the pairing that BRR requires, several rows per cluster and
#' candidate units with no unit below them are then listed in
#' `sample_risk`. A take-all stage is recognized only when `draw()` is
#' given `frac = 1`, because a size `n` is compared with the frame. With `frame`,
#' the design is resolved against the frame as in [frame_summary()],
#' without selection and without random numbers.
#'
#' A stage whose exact variance form requires the joint inclusion
#' probabilities (`pps_cps`, `pps_sampford`) depends on the record kept at
#' execution, so for a design the requirement is listed in `sample_risk`.
#'
#' # An executed sample
#'
#' A `tbl_sample` passed as `x` without `frame` is assessed from its record
#' of the frame. That record gives the size and the sample size of each
#' stratum, and the units selected with certainty, read with the declared
#' variance strata. A stratum with one sampled unit, the pairing that BRR
#' requires and a take-all stage are then reported with
#' `determined_by = "sample"`. They stay in `sample_risk` for a sample
#' executed with `frame_digest = "none"`, at a stage drawn with a random
#' size, and at a stage whose record does not give the certainty units.
#'
#' A stage that requires the joint inclusion probabilities is supported
#' under the generalized types when they can be computed from the record of
#' its phase, which requires the inclusion probability of every unit.
#' `frame_digest = "full"` records them at every stage, and `"summary"` at a
#' stage drawn on clusters or with constant probabilities within each pool.
#' The stage is unsupported otherwise. A sample executed through some of its
#' stages is reported for those stages, as in its exports, and the report of
#' its design covers every stage. Every estimator is unsupported for a
#' sample with no rows.
#'
#' # Second phases and other samples
#'
#' To assess a second phase, pass the phase-1 sample as `frame`. The report
#' then covers the two-phase export. A `tbl_sample` of a later phase is
#' assessed with its earlier phase. The first phase is always an executed
#' sample, so its record determines whether the joint probabilities are
#' available, for a sample or a design passed as `x`. The other facts of a
#' later phase are assessed as for a design.
#'
#' Occasions returned by `execute(master, period = )`, samples with shared
#' weights, and designs with a reserve and their samples cannot be passed as `x` or as `frame`, because
#' their exports follow other rules, given in [panel_assignment],
#' [share_weights()] and [reserve_lists]. For a sample with units recorded as
#' not fielded, the replicate types are reported for their export by ultimate
#' clusters ([units_not_fielded]).
#'
#' The report applies the same rules as the exports, and the package tests
#' compare it with the conditions the exports raise on executed samples. It
#' does not assess the accuracy of an estimator beyond those rules.
#' [variance_estimation] describes each approximation.
#'
#' @param x A `sampling_design`, or a `tbl_sample`.
#' @param frame Optional. The frame on which the design will be executed, in
#'   a form that [execute()] accepts: a data frame, or a list of stage
#'   registers. A single data frame may cover only the first stages, and the
#'   frame checks then apply to those stages. A list of registers must
#'   contain every column that [execute()] requires. For a second phase,
#'   `frame` is the phase-1 sample.
#'
#' @return A tibble with one row per estimator and these columns:
#'   - `estimator` and `call`: the estimator and the call that requests it.
#'   - `status`: `"supported"` when the checks that the given inputs allow
#'     find no incompatibility and no approximation, `"approximate"` when the
#'     export approximates a part of the design, `"unsupported"` when the
#'     export stops with an error, and `"not_applicable"` when the estimator
#'     does not apply: linearization with joint probabilities for a stage 1
#'     without unequal probabilities, drawn with replacement or by minimum
#'     replacement, or for a design exported in two phases. A supported row
#'     can still have a requirement in `sample_risk`, such as `reps` at
#'     execution for random groups. The approximations are Brewer's
#'     approximation for a PPS stage, the treatment of a systematic stage,
#'     a first stage treated as drawn with replacement, a first-stage
#'     correction applied to the variance of the later stages, and stage 2
#'     treated as drawn with replacement inside a certainty PSU.
#'   - `determined_by`: what determines the status. `"design"` is the
#'     selection methods and the structure of stages and phases. `"frame"`
#'     is a fact the frame fixes before selection, such as a stratum with a
#'     sample size of one or a take-all stage. `"sample"` is a fact of the
#'     executed sample passed as `x`.
#'   - `phase` and `stage`: the location of the first condition. `phase` is
#'     `NA` for a single-phase design, and `stage` is `NA` when the condition
#'     is not tied to a stage.
#'   - `class` and `note`: the condition class the export raises, and the
#'     reason. For an unsupported estimator, they give the first condition
#'     the export raises. For an approximate one, they give every
#'     approximation that applies, with the classes separated by commas.
#'     `class` is `NA` for an approximation that raises no condition, such
#'     as Brewer's approximation, and `note` then gives the reason.
#'   - `sample_risk`: the conditions that depend on the realized sample,
#'     and their effect on the estimator. These are a stratum left with one
#'     sampled unit at a random-size or later stage, a selected unit with no
#'     unit below it, which is exported as a row of weight zero, and, when a
#'     later stage of phase 2 is drawn from a separate register, a phase-2
#'     row whose phase-1 identifier repeats, such as a unit hit twice, which
#'     stops the join. The text also gives the frame counts related to the
#'     risk, such as the number of candidate units with no unit below them.
#'
#' @examples
#' design <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 4, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 12)
#'
#' ## From the design alone
#' variance_estimators(design)[c("estimator", "status", "class")]
#'
#' ## Against the frame, which resolves the checks that depend on it
#' estimators <- variance_estimators(design, bfa_eas)
#' estimators[estimators$status == "unsupported", c("estimator", "class")]
#'
#' ## A second phase, assessed against its phase-1 sample
#' phase1 <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 7)
#' phase2 <- sampling_design() |> draw(n = 60, method = "pps_sampford",
#'                                      mos = households)
#' variance_estimators(phase2, phase1)[c("estimator", "status", "note")]
#'
#' ## On an executed sample
#' # The joint inclusion probabilities of the Sampford phase are computed
#' # from the inclusion probability of every unit, which only
#' # frame_digest = "full" records here.
#' boot <- c("Generalized bootstrap", "Fay's generalized replication")
#' for (digest in c("summary", "full")) {
#'   sample2 <- execute(phase2, phase1, seed = 8, frame_digest = digest)
#'   report <- variance_estimators(sample2)
#'   print(report[report$estimator %in% boot, c("estimator", "status")])
#' }
#'
#' @references
#' Beaumont, J.-F. and \enc{Émond}{Emond}, N. (2022). A bootstrap variance
#' estimation method for multistage sampling and two-phase sampling when
#' Poisson sampling is used at the second phase. *Stats*, 5(2), 339-357.
#' \doi{10.3390/stats5020019}
#'
#' Beaumont, J.-F. and Patak, Z. (2012). On the generalized bootstrap for
#' sample surveys with special attention to Poisson sampling.
#' *International Statistical Review*, 80(1), 127-148.
#'
#' Canty, A. J. and Davison, A. C. (1999). Resampling-based variance
#' estimation for labour force surveys. *The Statistician*, 48(3), 379-391.
#'
#' Fay, R. E. (1989). Theory and application of replicate weighting for
#' variance calculations. *Proceedings of the Section on Survey Research
#' Methods*, American Statistical Association, 212-217.
#'
#' Preston, J. (2009). Rescaled bootstrap for stratified multistage
#' sampling. *Survey Methodology*, 35(2), 227-234.
#'
#' Rao, J. N. K., Wu, C. F. J. and Yue, K. (1992). Some recent work on
#' resampling methods for complex surveys. *Survey Methodology*, 18(2),
#' 209-217.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @seealso [variance_estimation] for how each selection method's variance
#'   is estimated, [frame_summary()] and [validate_frame()] for the checks
#'   before execution.
#' @family survey export
#' @export
variance_estimators <- function(x, frame = NULL) {
  if (is_tbl_sample(x)) {
    design <- get_design(x)
    # A partial sample is exported with the stages already drawn.
    design$stages <- design$stages[get_stages_executed(x)]
    phase1 <- if (is_null(frame)) get_prev_phase(x)$sample
  } else if (is_sampling_design(x)) {
    design <- x
    phase1 <- NULL
  } else {
    abort_samplyr(
      "{.arg x} must be a {.cls sampling_design} or a {.cls tbl_sample}.",
      class = "samplyr_error_design_expected"
    )
  }
  validate_design_complete(design)
  if (is_tbl_sample(frame)) {
    phase1 <- frame
    frame <- NULL
  }
  # With one register per stage of the design, each drawn stage has its own.
  if (
    is_tbl_sample(x) &&
      is.list(frame) &&
      !is.data.frame(frame) &&
      length(frame) == length(get_design(x)$stages)
  ) {
    frame <- frame[get_stages_executed(x)]
  }
  for (s in list(if (is_tbl_sample(x)) x, phase1)) {
    if (!is_null(s)) refuse_unassessed_sample(s)
  }
  for (d in list(design, if (is_tbl_sample(phase1)) get_design(phase1))) {
    if (!is_null(d)) refuse_reserve_design(d)
  }
  stages <- seq_along(design$stages)
  traits <- stage_variance_traits(design, stages)
  facts <- frame_variance_facts(design, frame, traits, call = current_env())
  # Without a frame, a sample's own draws fix what the frame would.
  from_sample <- is_tbl_sample(x) && is_null(frame) && is_null(phase1)
  if (from_sample) {
    facts <- sample_variance_facts(x, design, traits, call = current_env())
  }
  if (!is_null(frame) && is_null(phase1)) {
    for (k in stages) {
      stage_frame <- variance_strata_stage_frame(frame, k)
      if (!is_null(stage_frame)) {
        check_variance_strata(design, k, stage_frame)
      }
    }
  }

  # A realized sample shows the stages that selected every unit with
  # certainty. A frame, when given, is used instead, as for every other fact.
  certain <- if (is_tbl_sample(x) && is_null(phase1) && is_null(frame)) {
    phase_wr_stages_certain(x, design, get_stages_executed(x))
  } else {
    integer(0)
  }
  declared <- if (is_null(phase1)) {
    declared_variance_facts(
      design,
      frame = frame,
      sample = if (is_tbl_sample(x)) x
    )
  }
  rows <- if (is_null(phase1)) {
    singlephase_estimator_rows(
      design,
      traits,
      facts,
      certain = certain,
      sample = if (is_tbl_sample(x)) x,
      declared = declared
    )
  } else if (!sample_realization_status(phase1)$ok) {
    modified_phase1_estimator_rows(phase1)
  } else if (!is_null(within_pool_subsample_vars(design, stages, phase1))) {
    # Exported as the phase-1 design with a smaller final sample size. Its
    # rows are the phase-2 frame, read as by execute(), so a census is seen.
    facts2 <- frame_variance_facts(design, phase1, traits, call = current_env())
    design1 <- composed_design(
      get_design(phase1),
      design,
      census = stage_fact(facts2, 1L)$census,
      census1 = spec_stage_census(
        as.data.frame(phase1),
        max(get_stages_executed(phase1))
      )
    )
    traits1 <- stage_variance_traits(design1, seq_along(design1$stages))
    # Phase 1 is realized, so its draw shows whether stage 1 has one unit
    # drawn from several.
    rows <- singlephase_estimator_rows(
      design1,
      traits1,
      composed_variance_facts(phase1, design1, facts2),
      certain = composed_certain_wr(phase1),
      one_unit = phase1_one_unit_findings(
        get_design(phase1),
        get_stages_executed(phase1),
        as.data.frame(phase1),
        twophase = FALSE
      )
    )
    # Random groups vary with phase 1 only when it was replicated too, or
    # could select nothing else.
    fixed <- phase1_is_fixed_one_unit(phase1)
    lapply(rows, function(row) {
      if (fixed || !identical(row$estimator, "Random groups")) {
        return(row)
      }
      entry <- Filter(
        function(e) identical(e$key, "random_groups"),
        estimator_catalog()
      )[[1]]
      estimator_row(entry, random_groups_phase1_findings(phase1))
    })
  } else if (phase1_is_fixed_one_unit(phase1)) {
    # Exported as a one-phase sample of the units of a fixed phase 1.
    singlephase_estimator_rows(
      design,
      traits,
      frame_variance_facts(design, phase1, traits, call = current_env())
    )
  } else {
    twophase_estimator_rows(
      design,
      traits,
      phase1,
      sample2 = if (is_tbl_sample(x)) x
    )
  }
  repeated <- if (is_tbl_sample(x)) {
    prn_repeated_parent_problem(x)
  } else {
    prn_repeated_parent_preview(design, facts, frame, phase1)
  }
  if (!is_null(repeated)) {
    rows <- lapply(rows, prn_repeated_parent_row, repeated)
  }
  if (is_null(phase1)) {
    rows <- lapply(rows, declared_variance_row, declared)
  }
  if (is_tbl_sample(x)) {
    rows <- lapply(rows, random_groups_sample_row, sample = x)
    rows <- lapply(rows, empty_sample_row, sample = x)
  }
  # Both exports check the route before they check for an empty sample.
  route <- if (is_tbl_sample(x)) {
    variance_strata_route(x)
  } else if (
    !is_null(phase1) &&
      (design_declares_variance_strata(design) ||
        sample_chain_declares_variance_strata(phase1))
  ) {
    variance_strata_phase_route
  }
  rows <- lapply(
    rows,
    variance_strata_route_row,
    route = route,
    determined_by = if (is_tbl_sample(x)) "sample" else "design"
  )
  if (from_sample && !is_null(facts)) {
    rows <- lapply(rows, function(row) {
      if (identical(row$determined_by, "frame")) {
        row$determined_by <- "sample"
      }
      row
    })
  }
  recorded <- if (is_tbl_sample(phase1) && holds_unfielded_units(phase1)) {
    list(kind = "earlier")
  } else if (is_tbl_sample(x)) {
    recorded_export_route(x)
  }
  if (!is_null(recorded)) {
    rows <- lapply(rows, recorded_sample_row, route = recorded)
  }
  # A stack of replicates is rejected before its record is read for an export.
  if (is_tbl_sample(x)) {
    rows <- lapply(rows, replicated_sample_row, sample = x)
  }
  tibble::tibble(
    estimator = vapply(rows, `[[`, "", "estimator"),
    call = vapply(rows, `[[`, "", "call"),
    status = vapply(rows, `[[`, "", "status"),
    determined_by = vapply(rows, `[[`, "", "determined_by"),
    phase = vapply(rows, `[[`, 1L, "phase"),
    stage = vapply(rows, `[[`, 1L, "stage"),
    class = vapply(rows, `[[`, "", "class"),
    note = vapply(rows, `[[`, "", "note"),
    sample_risk = vapply(rows, `[[`, "", "sample_risk")
  )
}

#' Stop with an error for a sample whose export the report does not describe
#'
#' An occasion and a shared-weight sample are exported under separate
#' rules, which depend on the transformation and on the requested
#' estimator, so the report of the design does not describe their export.
#' Every export rejects a record of empty units without rows.
#' @noRd
refuse_unassessed_sample <- function(s, call = caller_env()) {
  check_empty_parent_rows(s, call = call)
  if (!is_null(sample_occasion(s))) {
    abort_samplyr(
      c(
        "{.fn variance_estimators} does not assess an occasion returned by {.code execute(master, period = )}.",
        "i" = "An occasion is exported under separate rules: by ultimate
               clusters by default, which {.val mrbbootstrap} does not support,
               and without {.val rwyb} replicates.",
        "i" = "Call {.fn as_svydesign} or {.fn as_svrepdesign} on the occasion
               to see whether an estimator is supported."
      ),
      class = "samplyr_error_variance_estimators_input",
      call = call
    )
  }
  if (identical(sample_weight_contract(s), "shared")) {
    abort_samplyr(
      c(
        "{.fn variance_estimators} does not assess a shared-weight sample.",
        "i" = "{.fn as_svrepdesign} replicates the source design and shares the
               weights inside every replicate, so the report of the source
               design does not describe the shared sample.",
        "i" = "Use {.fn as_svrepdesign} on the shared sample."
      ),
      class = "samplyr_error_variance_estimators_input",
      call = call
    )
  }
  invisible(NULL)
}

#' Stop with an error for a design that has a reserve
#'
#' A finalized reserve is exported by ultimate clusters, regardless of the
#' stages below, so the rules of the design do not describe its export.
#' @noRd
refuse_reserve_design <- function(design, call = caller_env()) {
  reserve <- vapply(
    design$stages,
    function(stage) !is_null(stage$draw_spec$reserve),
    logical(1)
  )
  if (!any(reserve)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn variance_estimators} does not assess a design with a reserve.",
      "i" = "A reserve can be exported only after it is finalized, by ultimate
             clusters, and {.val mrbbootstrap} and {.val rwyb} do not support
             it.",
      "i" = "Finalize it with {.code execute(sample, response_status = col)},
             then call {.fn as_svydesign} or {.fn as_svrepdesign} to see
             whether an estimator is supported."
    ),
    class = "samplyr_error_variance_estimators_input",
    call = call
  )
}

## What each stage is, from the design

#' Is every unit selected at a stage, by the frame or by the design?
#' @noRd
report_takes_every_unit <- function(trait, facts) {
  isTRUE(stage_fact(facts, trait$stage)$census) || isTRUE(trait$census)
}

## What the frame fixes before any draw

#' Pool sizes and sample sizes of each stage, resolved against the frame
#'
#' `NULL` without a frame, or when the design cannot be resolved ex ante (a
#' stage below a with-replacement stage), in which case every frame check is
#' made on the sample. A frame of the first stages only, lacking the
#' variables of a later stage, gives facts for the stages above that one.
#' A list of several registers gets the error [execute()] would raise.
#' @noRd
frame_variance_facts <- function(design, frame, traits, call = caller_env()) {
  if (is_null(frame)) {
    return(NULL)
  }
  resolve <- function(depth, frame) {
    tryCatch(
      resolve_exante_digest(design, frame, depth = depth, call = call),
      samplyr_error_exante_unsupported = function(e) NULL,
      samplyr_exante_unresolvable = function(e) NULL
    )
  }
  digest <- tryCatch(
    resolve(NULL, frame),
    samplyr_error_frame_missing_vars = function(e) e,
    samplyr_error_frame_missing_ancestry = function(e) e
  )
  # The pools below a stage drawn with replacement are not counted, since
  # each hit is one, but the stages down to it are resolved.
  wr <- which(vapply(traits, function(t) identical(t$kind, "wr"), NA))
  if (is_null(digest) && length(wr) > 0L && wr[[1]] < length(traits)) {
    several <- !is.data.frame(frame) && length(frame) > 1L
    digest <- resolve(
      wr[[1]],
      if (several) frame[seq_len(wr[[1]])] else frame
    )
  }
  if (inherits(digest, "condition")) {
    # A list of stage registers has one for every stage, so no shallower
    # depth is used.
    several <- !is.data.frame(frame) && length(frame) > 1L
    if (several || is_null(digest$stage) || digest$stage < 2L) {
      rlang::cnd_signal(digest)
    }
    digest <- resolve(digest$stage - 1L, frame)
  }
  if (is_null(digest)) {
    return(NULL)
  }
  variance_facts_from_digest(digest, design, traits, frame, call = call)
}

#' The stage-2 pools under the PSUs that stage 1 selects with certainty
#'
#' Read from the stage-2 facts, or, below a stage 1 drawn with replacement,
#' whose child pools the resolution does not count, from the pools that
#' `wr_certain_child_pools()` resolves for its certainty PSUs.
#' @return `NULL` when neither is available. Otherwise a list of the
#'   `takes` of the pools outside certainty, their count of `certain` units,
#'   `census`, `below` (whether a later stage samples inside their units),
#'   `one` (a single selected unit that is not a singleton), `unknown` (a
#'   pool of one whose lower stages are not resolved) and `fixed`.
#' @noRd
certain_parent_pools <- function(traits, facts) {
  if (length(traits) < 2L) {
    return(NULL)
  }
  second <- stage_fact(facts, traits[[2]]$stage)
  if (!is_null(second)) {
    n <- length(second$certain_parent_takes)
    return(list(
      takes = second$certain_parent_takes,
      certain = second$certain_parent_certain %||% rep(0, n),
      census = second$certain_parent_census %||% rep(FALSE, n),
      below = second$certain_parent_below %||% rep(NA, n),
      one = second$certain_parent_one %||% rep(FALSE, n),
      unknown = second$certain_parent_unknown %||% rep(FALSE, n),
      fixed = second$fixed
    ))
  }
  child <- stage_fact(facts, traits[[1]]$stage)$certain_child_pools$pools
  if (is_null(child)) {
    return(NULL)
  }
  selected <- ifelse(child$census, child$N, child$n_target)
  singleton <- child$take == 1 & !child$census
  list(
    takes = child$take,
    certain = child$certain,
    census = child$census,
    below = child$below,
    one = selected == 1 & !singleton,
    unknown = rep(FALSE, nrow(child)),
    fixed = TRUE
  )
}

## Rows

#' @noRd
estimator_catalog <- function() {
  list(
    list(
      key = "linearization",
      estimator = "Taylor linearization",
      call = "as_svydesign(x)"
    ),
    list(
      key = "joint",
      estimator = "Linearization, joint probabilities",
      call = paste0(
        "as_svydesign(x, pps = survey::ppsmat(",
        "joint_expectation(x)[[1]], tolerance = 0), variance = \"YG\")"
      )
    ),
    list(
      key = "JK1",
      estimator = "Jackknife (JK1)",
      call = "as_svrepdesign(x, type = \"JK1\")"
    ),
    list(
      key = "JKn",
      estimator = "Stratified jackknife (JKn)",
      call = "as_svrepdesign(x, type = \"JKn\")"
    ),
    list(
      key = "BRR",
      estimator = "Balanced repeated replication",
      call = "as_svrepdesign(x, type = \"BRR\")"
    ),
    list(
      key = "Fay",
      estimator = "Fay's balanced repeated replication",
      call = "as_svrepdesign(x, type = \"Fay\")"
    ),
    list(
      key = "bootstrap",
      estimator = "Bootstrap",
      call = "as_svrepdesign(x, type = \"bootstrap\")"
    ),
    list(
      key = "subbootstrap",
      estimator = "Rescaled bootstrap",
      call = "as_svrepdesign(x, type = \"subbootstrap\")"
    ),
    list(
      key = "mrbbootstrap",
      estimator = "Multistage rescaled bootstrap",
      call = "as_svrepdesign(x, type = \"mrbbootstrap\")"
    ),
    list(
      key = "rwyb",
      estimator = "Rao-Wu-Yue-Beaumont bootstrap",
      call = "as_svrepdesign(x, type = \"rwyb\")"
    ),
    list(
      key = "random_groups",
      estimator = "Random groups",
      call = "as_svrepdesign(x, type = \"random_groups\")"
    ),
    list(
      key = "gen_boot",
      estimator = "Generalized bootstrap",
      call = "as_svrepdesign(x, type = \"gen_boot\")"
    ),
    list(
      key = "fay_gen_rep",
      estimator = "Fay's generalized replication",
      call = "as_svrepdesign(x, type = \"fay_gen_rep\")"
    )
  )
}

#' One finding about an estimator
#'
#' `effect` is "unsupported", "approximate" or "risk". Unsupported findings
#' are listed in the order of the checks of the export, so the first one is
#' the error that the export raises.
#' @noRd
finding <- function(
  effect,
  class = NA_character_,
  note,
  stage = NA_integer_,
  phase = NA_integer_,
  determined_by = "design"
) {
  note <- gsub("[[:space:]]+", " ", note)
  list(
    effect = effect,
    class = class,
    note = note,
    stage = as.integer(stage),
    phase = as.integer(phase),
    determined_by = determined_by
  )
}

#' A shared rule's problem as a finding of the report
#' @noRd
problem_finding <- function(problem) {
  finding(
    problem$effect,
    problem$class,
    problem$note,
    stage = problem$stage,
    phase = problem$phase,
    determined_by = problem$determined_by
  )
}

#' Collapse the findings about one estimator into its row
#' @noRd
estimator_row <- function(entry, findings, not_applicable = NULL) {
  row <- list(
    estimator = entry$estimator,
    call = entry$call,
    status = "supported",
    determined_by = "design",
    phase = NA_integer_,
    stage = NA_integer_,
    class = NA_character_,
    note = NA_character_,
    sample_risk = NA_character_
  )
  risks <- Filter(function(f) identical(f$effect, "risk"), findings)
  if (length(risks) > 0) {
    row$sample_risk <- paste(
      vapply(
        risks,
        function(f) {
          if (is.na(f$class)) f$note else paste0(f$note, " (", f$class, ")")
        },
        ""
      ),
      collapse = ". "
    )
  }
  if (!is_null(not_applicable)) {
    row$status <- "not_applicable"
    row$note <- not_applicable
    return(row)
  }
  refused <- Filter(function(f) identical(f$effect, "unsupported"), findings)
  approx <- Filter(function(f) identical(f$effect, "approximate"), findings)
  deciding <- if (length(refused) > 0) refused[1] else approx
  if (length(deciding) == 0) {
    return(row)
  }
  row$status <- if (length(refused) > 0) "unsupported" else "approximate"
  first <- deciding[[1]]
  decided <- vapply(deciding, `[[`, "", "determined_by")
  row$determined_by <- if ("sample" %in% decided) {
    "sample"
  } else if ("frame" %in% decided) {
    "frame"
  } else {
    "design"
  }
  row$phase <- first$phase
  row$stage <- first$stage
  classes <- unique(stats::na.omit(vapply(deciding, `[[`, "", "class")))
  row$class <- if (length(classes) > 0) {
    paste(classes, collapse = ", ")
  } else {
    NA_character_
  }
  row$note <- paste(vapply(deciding, `[[`, "", "note"), collapse = ". ")
  row
}

## One phase

#' @noRd
singlephase_estimator_rows <- function(
  design,
  traits,
  facts,
  one_unit = NULL,
  certain = integer(0),
  sample = NULL,
  declared = NULL
) {
  common <- common_stage_findings(traits, facts, certain)
  realized <- realized_first_units(design, traits, facts, sample)
  if (!is_null(realized)) {
    common$one_unit <- one_unit_findings(traits, facts, realized)
  }
  common$pooled_first <- declared_first_stage_pooled(
    declared,
    traits[[1]]$stage
  )
  if (!is_null(one_unit)) {
    common$one_unit <- one_unit
  }
  common$realized_whole <- realized_first_whole(traits, facts, sample)
  common$later_census <- realized_later_census(design, traits, sample)
  lapply(estimator_catalog(), function(entry) {
    switch(
      entry$key,
      linearization = estimator_row(
        entry,
        c(
          common$refusals,
          common$one_unit,
          random_size_one_unit_risk(traits, facts, realized),
          linearization_findings(traits, facts),
          common$systematic,
          brewer_findings(traits, facts, common$certain),
          common$collapsed,
          common$risks,
          # survey reads no spread within strata for its Poisson design.
          if (!single_stage_poisson(traits)) lonely_findings(traits, facts)
        )
      ),
      joint = joint_estimator_row(entry, traits, facts, common),
      rwyb = estimator_row(
        entry,
        c(
          rwyb_findings(traits, facts, common),
          # RWYB rejects the stage of one unit with a separate class.
          lapply(
            Filter(function(f) identical(f$effect, "unsupported"), one_unit),
            function(f) {
              finding(
                "unsupported",
                "samplyr_error_rwyb_singleton",
                "Stage 1 has a single unit not recorded as selected with
                 certainty, and RWYB cannot resample it",
                stage = f$stage,
                determined_by = "frame"
              )
            }
          )
        )
      ),
      random_groups = estimator_row(
        entry,
        c(
          random_groups_prn_findings(traits),
          random_size_one_unit_risk(traits, facts, realized),
          list(finding(
            "risk",
            note = "Requires the whole design executed with `reps = R`, R >= 2.
                    The variance is that of the estimate pooled over the
                    replicates"
          ))
        )
      ),
      gen_boot = ,
      fay_gen_rep = estimator_row(
        entry,
        genrep_findings(
          entry$key,
          traits,
          facts,
          common,
          one_unit,
          sample = sample
        )
      ),
      estimator_row(
        entry,
        generic_replicate_findings(entry$key, traits, facts, common)
      )
    )
  })
}

#' Findings every single-phase estimator shares
#' @noRd
common_stage_findings <- function(traits, facts, certain = integer(0)) {
  # Stages that selected every unit with certainty, by the realized sample or
  # the frame, add no variance, so no approximation applies to them.
  certain <- union(
    as.integer(certain),
    as.integer(unlist(lapply(
      Filter(function(f) isTRUE(f$all_certain), facts %||% list()),
      function(f) f$stage
    )))
  )
  refusals <- list()
  midstage <- Filter(function(t) t$midstage_element, traits)
  if (length(midstage) > 0) {
    refusals <- list(problem_finding(
      midstage_element_problem(midstage[[1]]$stage)
    ))
  }
  systematic <- list()
  for (t in Filter(function(t) t$systematic, traits)) {
    fact <- stage_fact(facts, t$stage)
    multi_hit <- is_multi_hit_method(t$draw)
    if (
      (!multi_hit && report_takes_every_unit(t, facts)) ||
        fact_takes_one_per_pool(fact) ||
        t$stage %in% certain
    ) {
      next
    }
    systematic <- c(
      systematic,
      list(finding(
        "approximate",
        "samplyr_warning_systematic_variance",
        paste0(
          "A systematic ",
          t$name,
          " has no design-unbiased variance",
          " estimator. Its variance is approximated",
          if (is_null(fact)) {
            if (multi_hit) {
              ", unless one unit is selected in every pool, which can be checked with `frame`"
            } else {
              paste0(
                ", unless every unit or one unit per pool is selected at",
                " the stage, which can be checked with `frame`"
              )
            }
          }
        ),
        stage = t$stage,
        # Without the frame's facts the design alone gives the verdict.
        determined_by = if (is_null(fact)) "design" else "frame"
      ))
    )
  }
  list(
    refusals = refusals,
    # The exports built on the survey design reach this check. RWYB rejects
    # the stratum of one unit earlier, with a separate check.
    one_unit = one_unit_findings(traits, facts),
    systematic = systematic,
    collapsed = collapsed_stage_findings(traits),
    risks = empty_unit_findings(traits, facts),
    certain = certain
  )
}

#' The note given at every export for a stage read in collapsed variance strata
#'
#' With one PSU per zone, the variance within a zone cannot be estimated, so
#' the variation between the PSUs of a group is used in its place. Under
#' fixed counts the expected excess is a nonnegative term between the zones
#' (Wolter 2007, sec. 2.5).
#' @noRd
collapsed_stage_findings <- function(traits) {
  lapply(Filter(function(t) draws_one_per_zone(t$draw), traits), function(t) {
    finding(
      "approximate",
      note = paste0(
        "One PSU is drawn per zone at ",
        t$name,
        ", so the variance between",
        " the PSUs of a variance stratum is used in place of the variance",
        " within each zone, which adds a nonnegative term for the",
        " differences between zones"
      ),
      stage = t$stage
    )
  })
}

#' A first stage of one unit not selected with certainty
#'
#' The exports stop with an error on a design with a single primary unit in
#' total (`samplyr_error_export_one_unit`), with or without strata. A unit
#' selected with certainty, or the only unit of a take-all pool, is a census
#' and is exported. Without the frame, a draw of one without strata is a risk,
#' since only the frame shows whether the pool contains more units, and a
#' stratified draw has no finding, since the number of strata is unknown.
#' `realized` gives the counts of a sample's random-size first stage, read in
#' place of the frame's facts.
#' @noRd
one_unit_findings <- function(traits, facts, realized = NULL) {
  first <- traits[[1]]
  fact <- realized %||% stage_fact(facts, first$stage)
  random_realized <- isTRUE(fact$realized) && !fact$fixed
  if (first$stratified && is_null(fact)) {
    return(list())
  }
  note <- "Stage 1 has a single primary unit not recorded as selected with
           certainty, and its variance cannot be estimated"
  if (random_realized) {
    if (fact$n_units == 1L && fact$n_certainty == 0) {
      return(list(finding(
        "unsupported",
        "samplyr_error_export_one_unit",
        "A single primary unit was selected at stage 1, and survey's design
         requires at least two. `as_svrepdesign(type = \"fay_gen_rep\")` gives
         the variance of a random-size draw from one unit",
        stage = first$stage,
        determined_by = "sample"
      )))
    }
    return(list())
  }
  if (!is_null(fact)) {
    drawn <- sum(fact$takes[!fact$pool_census])
    if (
      fact$fixed &&
        !draws_one_per_zone(first$draw) &&
        fact$n_certainty == 0 &&
        drawn == 1 &&
        sum(fact$takes[fact$pool_census]) == 0
    ) {
      return(list(finding(
        "unsupported",
        "samplyr_error_export_one_unit",
        note,
        stage = first$stage,
        determined_by = "frame"
      )))
    }
    return(list())
  }
  n <- first$draw$n
  if (is.numeric(n) && length(n) == 1L && n == 1 && is_null(first$draw$frac)) {
    return(list(finding(
      "risk",
      "samplyr_error_export_one_unit",
      paste0(note, ", unless the frame has only that one unit")
    )))
  }
  list()
}

#' A random-size first stage that can draw a single unit
#'
#' The exports reject a realized first stage of one unit outside certainty,
#' regardless of its strata. Before the draw it is a risk for the Taylor and
#' random groups rows, absent when the frame contains a unit selected with
#' certainty, which are selected in every draw.
#' @noRd
random_size_one_unit_risk <- function(traits, facts, realized = NULL) {
  first <- traits[[1]]
  fact <- realized %||% stage_fact(facts, first$stage)
  if (!isTRUE(first$random_size) || isTRUE(fact$realized)) {
    return(list())
  }
  if (isTRUE(fact$any_certain)) {
    return(list())
  }
  list(finding(
    "risk",
    "samplyr_error_export_one_unit",
    "Stage 1 is of random size and can select a single primary unit, which
     cannot be exported. `as_svrepdesign(type = \"fay_gen_rep\")` gives the
     variance of such a draw",
    stage = first$stage,
    determined_by = "sample"
  ))
}

#' Does the frame fix one drawn unit in every pool of a stage?
#'
#' A systematic draw of one is a draw proportional to size, regardless of
#' the frame order. Take-all pools and pools with a sample size of zero are
#' excluded, as in the export. The facts cover every pool of the frame, so
#' at a later stage a pool that is never reached can still keep the
#' approximation.
#' @noRd
fact_takes_one_per_pool <- function(fact) {
  if (is_null(fact) || !isTRUE(fact$fixed)) {
    return(FALSE)
  }
  drawn <- fact$takes[!fact$pool_census & fact$takes > 0]
  length(drawn) > 0L && all(drawn == 1)
}

#' @noRd
stage_fact <- function(facts, stage) {
  if (is_null(facts)) {
    return(NULL)
  }
  Find(function(f) identical(f$stage, stage), facts)
}

#' Copy the phase-2 pool facts to the final stage of the composed design
#' @noRd
composed_variance_facts <- function(phase1, design1, facts2) {
  fact2 <- stage_fact(facts2, 1L)
  if (is_null(fact2)) {
    return(NULL)
  }
  last <- length(design1$stages)
  df1 <- as.data.frame(phase1)
  fact2$stage <- last
  fact2$census <- isTRUE(fact2$census) && spec_stage_census(df1, last)
  fact2$whole_certain <- rep(FALSE, fact2$n_pools)
  fact2$whole_pools <- integer(0)
  if (last > 1L) {
    fact2$empty_parents <- if (last == 2L) {
      length(export_empty_records(
        phase1,
        design1,
        seq_len(last),
        vanished = TRUE
      ))
    } else {
      0L
    }
  }
  list(fact2)
}

#' Primary units, and parents at deeper stages, with no lower-stage units in
#' the frame
#' @noRd
empty_unit_findings <- function(traits, facts) {
  if (length(traits) < 2L) {
    return(list())
  }
  # An empty primary unit is exported as a zero row, named under "warn". An
  # empty deeper unit keeps no row, and as_svydesign() warns of its term.
  named <- Filter(
    function(t) {
      on_empty <- t$draw$on_empty %||% "error"
      if (identical(t$stage, traits[[2]]$stage)) {
        identical(on_empty, "warn")
      } else {
        t$stage > traits[[2]]$stage && !identical(on_empty, "error")
      }
    },
    traits
  )
  if (length(named) == 0L) {
    return(list())
  }
  effect <- function(t) {
    if (identical(t$stage, traits[[2]]$stage)) {
      "is exported as a zero row, so estimates require `na.rm = TRUE`"
    } else {
      paste(
        "has no row, so survey computes the within-unit variance of its",
        "parent without it"
      )
    }
  }
  out <- list()
  for (t in named) {
    # Below a certainty unit the export warns regardless of `on_empty`.
    below_certain <- length(traits) >= 3L &&
      identical(t$stage, traits[[3]]$stage) &&
      first_stage_can_be_certain(traits, facts)
    class <- if (identical(t$draw$on_empty, "warn") || below_certain) {
      "samplyr_warning_export_empty_parent"
    } else {
      NA_character_
    }
    fact <- stage_fact(facts, t$stage)
    if (is_null(fact)) {
      out <- c(
        out,
        list(finding(
          "risk",
          class,
          paste0(
            "A selected unit with no rows at ",
            t$name,
            " ",
            effect(t),
            if (is_null(facts)) {
              ". Pass `frame` to see whether any candidate unit has none"
            } else {
              paste0(
                ". Pass a frame that covers ",
                t$name,
                " to see whether",
                " any candidate unit has none"
              )
            }
          )
        ))
      )
      next
    }
    if (fact$empty_parents <= 0) {
      next
    }
    out <- c(
      out,
      list(finding(
        "risk",
        class,
        paste0(
          fact$empty_parents,
          " candidate unit",
          if (fact$empty_parents > 1) "s have" else " has",
          " nothing to sample at ",
          t$name,
          ", and a selected one ",
          effect(t)
        )
      ))
    )
  }
  out
}

#' Whether the first stage has, or without a frame could have, units selected
#' with certainty
#' @noRd
first_stage_can_be_certain <- function(traits, facts) {
  fact <- stage_fact(facts, traits[[1]]$stage)
  if (is_null(fact)) {
    return(
      !identical(traits[[1]]$kind, "wr") ||
        has_certainty_rule(traits[[1]]$draw)
    )
  }
  isTRUE(fact$census) ||
    isTRUE(any(fact$whole_certain)) ||
    isTRUE(fact$any_certain)
}

#' Linearization errors, in the order of the checks of the export
#' @noRd
linearization_findings <- function(traits, facts) {
  out <- list()
  first <- traits[[1]]
  later_poisson <- Filter(
    function(t) identical(t$kind, "rs_poisson"),
    traits[-1]
  )
  if (length(later_poisson) > 0) {
    out <- c(
      out,
      list(problem_finding(multistage_poisson_later_problem(
        later_poisson[[1]]$stage,
        later_poisson[[1]]$name
      )))
    )
  }
  unsupported <- Filter(function(t) identical(t$kind, "unsupported"), traits)
  if (length(unsupported) > 0) {
    out <- c(
      out,
      list(problem_finding(variance_method_unsupported_problem(
        vapply(unsupported, `[[`, character(1), "method"),
        unsupported[[1]]$stage,
        unsupported[[1]]$name
      )))
    )
  }
  if (identical(first$kind, "rs_poisson")) {
    if (length(traits) > 1L) {
      out <- c(out, list(problem_finding(multistage_poisson_stage1_problem())))
    } else {
      out <- c(out, poisson_cluster_findings(first, facts))
      undeclared <- custom_random_wor_problem(first$draw)
      if (!is_null(undeclared)) {
        out <- c(out, list(problem_finding(undeclared)))
      }
    }
  }
  out
}

#' A single-stage clustered Poisson sample with several rows per cluster
#' @noRd
poisson_cluster_findings <- function(first, facts) {
  if (!first$clustered) {
    return(list())
  }
  rows <- stage_fact(facts, first$stage)$rows_per_unit
  note <- "The export stops with an error on a sampled cluster with more than
           one row, because the Poisson estimator treats rows as independent"
  if (is_null(rows)) {
    return(list(finding("risk", "samplyr_error_cluster_poisson_export", note)))
  }
  if (all(rows > 1)) {
    return(list(finding(
      "unsupported",
      "samplyr_error_cluster_poisson_export",
      "Every cluster has more than one row, and the Poisson
                         estimator treats rows as independent",
      stage = 1L,
      determined_by = "frame"
    )))
  }
  if (any(rows > 1)) {
    return(list(finding(
      "risk",
      "samplyr_error_cluster_poisson_export",
      paste0(
        sum(rows > 1),
        " clusters have more than one row, and the export",
        " stops with an error if one of them is selected"
      )
    )))
  }
  list()
}

#' The approximations linearization makes without a warning
#' @noRd
brewer_findings <- function(traits, facts = NULL, certain = integer(0)) {
  out <- list()
  # A stage of certainty units only is exported with no variance.
  for (t in Filter(function(t) !t$stage %in% certain, traits)) {
    # A systematic draw of one per pool is a draw of one proportional to size.
    one <- t$systematic && fact_takes_one_per_pool(stage_fact(facts, t$stage))
    note <- if (identical(t$method, "cube")) {
      paste0(
        "The balanced ",
        t$name,
        " is linearized with the high-entropy",
        " approximation, which ignores the balancing"
      )
    } else if (t$method %in% balanced_wr_methods) {
      paste0(
        "The balanced ",
        t$name,
        " is treated as drawn with",
        " replacement, which ignores the balancing and the hits that each",
        " unit receives for the integer part of its expected hits, so the",
        " variance is too large when units exceed one expected hit"
      )
    } else if (identical(t$method, "pps_chromy")) {
      paste0(
        "Chromy's ",
        t$name,
        " is treated as drawn with replacement,",
        " which ignores the dependence between hits"
      )
    } else if (identical(t$method, "pps_systematic_mr") && !one) {
      paste0(
        "The systematic ",
        t$name,
        " with minimum replacement is",
        " treated as drawn with replacement, which ignores the",
        " dependence of systematic selection. Depending on the frame",
        " order, the variance is too large or too small"
      )
    } else if (identical(t$draw$method_variance, "pmr")) {
      paste0(
        "The minimum-replacement draw at ",
        t$name,
        " is treated as drawn",
        " with replacement, which ignores the dependence between hits"
      )
    } else if (draws_one_per_zone(t$draw)) {
      # Every type gives this stage the collapsed-stratum note.
      NULL
    } else if (identical(t$kind, "pps_wor") && (!t$systematic || one)) {
      paste0("Brewer's approximation at ", t$name)
    }
    if (!is_null(note)) {
      out <- c(out, list(finding("approximate", note = note, stage = t$stage)))
    }
  }
  out
}

#' Is the design one Poisson stage, exported with survey's Poisson design?
#' @noRd
single_stage_poisson <- function(traits) {
  length(traits) == 1L && identical(traits[[1]]$kind, "rs_poisson")
}

#' Strata left with one sampled unit, which survey stops on by default
#' @noRd
lonely_findings <- function(traits, facts) {
  if (!identical(getOption("survey.lonely.psu", "fail"), "fail")) {
    return(list())
  }
  advice <- "Collapse such strata with `stratify_by(variance_strata = )`, or
             set `options(survey.lonely.psu = \"adjust\")`"
  c(
    singleton_findings(
      traits,
      facts,
      class = "samplyr_warning_lonely_psu",
      effect = "approximate",
      advice = advice
    ),
    wr_certain_single_findings(
      traits,
      facts,
      "samplyr_warning_lonely_psu",
      "approximate",
      advice
    )
  )
}

#' The stratum of one unit below a PSU selected with certainty by a WR draw
#' @noRd
wr_certain_single_findings <- function(traits, facts, class, effect, advice) {
  hit <- wr_certain_parent_single(traits, facts)
  # Unresolved pools are a risk singleton_findings() already reports.
  if (is_null(hit) || !identical(hit$state, "single")) {
    return(list())
  }
  list(finding(
    effect,
    class,
    paste0(
      "At stage ",
      hit$stage,
      ", a single unit is selected from a pool of a",
      " PSU selected with certainty, which forms a separate stratum. ",
      advice
    ),
    stage = hit$stage,
    determined_by = "frame"
  ))
}

#' Pools that the frame fixes at one non-certainty unit, stage by stage
#'
#' Certain at stage 1, where every pool is sampled, and at a later stage
#' where the sample size of every pool is one. Otherwise a risk, because it
#' depends on which parents are selected, or on a random sample size.
#' @noRd
singleton_findings <- function(
  traits,
  facts,
  class,
  effect,
  advice,
  skip = function(t) FALSE
) {
  if (is_null(facts)) {
    if (!any(!vapply(traits, skip, logical(1)))) {
      return(list())
    }
    return(c(
      lone_zone_findings(traits, class, effect, advice, skip),
      list(finding(
        "risk",
        class,
        "A stratum can have one sampled unit outside certainty. Pass `frame` to
         see whether the allocation gives one"
      ))
    ))
  }
  out <- list()
  uncovered <- FALSE
  for (t in traits) {
    if (skip(t)) {
      next
    }
    fact <- stage_fact(facts, t$stage)
    if (is_null(fact)) {
      uncovered <- TRUE
      next
    }
    n_single <- sum(fact$singleton)
    sure <- function(n) {
      list(finding(
        effect,
        class,
        paste0(
          "At ",
          t$name,
          ", ",
          n,
          " strat",
          if (n > 1) "a have" else "um has",
          " a single unit outside certainty. ",
          advice
        ),
        stage = t$stage,
        determined_by = "frame"
      ))
    }
    if (
      n_single > 0 &&
        (identical(t$stage, 1L) ||
          n_single == fact$n_pools ||
          isTRUE(fact$realized))
    ) {
      out <- c(out, sure(n_single))
      next
    }
    # A stage-2 pool under a PSU selected with certainty is always sampled.
    n_sure <- if (identical(t$stage, 2L)) {
      sum(fact$singleton[fact$certain_parent_pool %||% integer(0)])
    } else {
      0
    }
    if (n_sure > 0) {
      out <- c(out, sure(n_sure))
    }
    if (n_single > n_sure || (!fact$fixed && fact$n_pools > 0)) {
      out <- c(
        out,
        list(finding(
          "risk",
          class,
          paste0("A stratum at ", t$name, " can have one sampled unit")
        ))
      )
    }
  }
  if (uncovered) {
    out <- c(
      out,
      list(finding(
        "risk",
        class,
        "A stratum can have one sampled unit outside certainty. Pass a frame
         that covers every stage to see whether the allocation gives one"
      ))
    )
  }
  out
}

#' A variance stratum of one zone, which a certainty plan fixes without a frame
#'
#' One PSU is drawn per zone, so a group with a single zone has a single
#' unit outside certainty, regardless of the frame.
#' @noRd
lone_zone_findings <- function(
  traits,
  class,
  effect,
  advice,
  skip = function(t) FALSE
) {
  out <- list()
  for (t in traits) {
    if (skip(t) || !draws_one_per_zone(t$draw)) {
      next
    }
    reg <- t$draw$certainty_plan$register
    zoned <- !is.na(reg$variance_stratum)
    cells <- unique(data.frame(
      zone = paste(reg$stratum, reg$zone),
      variance_stratum = reg$variance_stratum
    )[zoned, ])
    lone <- sum(tabulate(cells$variance_stratum) == 1L)
    if (lone > 0L) {
      out <- c(
        out,
        list(finding(
          effect,
          class,
          paste0(
            "At ",
            t$name,
            ", ",
            lone,
            if (lone > 1) " variance strata have" else " variance stratum has",
            " a single zone, and therefore a single unit outside certainty. ",
            advice
          ),
          stage = t$stage
        ))
      )
    }
  }
  out
}

#' The joint-probability route, single phase
#' @noRd
joint_estimator_row <- function(entry, traits, facts, common) {
  first <- traits[[1]]
  pps_first <- identical(first$kind, "pps_wor") ||
    (first$kind %in% c("rs_poisson", "unsupported") && !is_null(first$draw$mos))
  if (identical(first$kind, "wr") && !is_null(first$draw$mos)) {
    return(estimator_row(
      entry,
      list(),
      not_applicable = paste0(
        "Stage 1 is drawn with replacement or minimum replacement.",
        " joint_expectation() gives its joint expected hits, but survey's pps",
        " argument requires inclusion probabilities, so the stage is exported",
        " as drawn with replacement"
      )
    ))
  }
  if (!pps_first) {
    return(estimator_row(
      entry,
      list(),
      not_applicable = paste0(
        "Stage 1 is not drawn with unequal probabilities, so there is no joint",
        " matrix to supply"
      )
    ))
  }
  if (identical(first$kind, "rs_poisson")) {
    entry$call <- paste0(
      "as_svydesign(x, pps = survey::ppsmat(joint_expectation(x)[[1]],",
      " tolerance = 0))"
    )
  }
  # joint_expectation() computes every stage before the first is extracted.
  problems <- lapply(traits, function(t) {
    list(
      joint_constraints_problem(t$draw, t$stage),
      joint_registered_problem(t$draw, t$stage),
      joint_zone_problem(t$draw, t$stage),
      joint_balanced_wr_problem(t$draw, t$stage)
    )
  })
  out <- lapply(
    Filter(Negate(is_null), unlist(unname(problems), recursive = FALSE)),
    problem_finding
  )
  registered <- !is_null(first$draw$method_type)
  out <- c(out, joint_rows_per_unit_findings(traits, facts))
  if (length(traits) > 1L) {
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_pps_single_stage",
        "The matrix applies to stage 1, so only stage 1 is represented in the
         export",
        stage = 1L
      ))
    )
  }
  # A registered matrix is the joint_fn's own, not one samplyr approximates.
  quality <- if (
    registered || first$method %in% c("pps_cps", "pps_sampford", "pps_poisson")
  ) {
    NULL
  } else if (identical(first$method, "pps_systematic")) {
    finding(
      "approximate",
      "samplyr_warning_systematic_ppsmat",
      "Under systematic PPS, some pairs have a joint probability of zero",
      stage = 1L
    )
  } else {
    finding(
      "approximate",
      note = paste0(
        "The joint probabilities of ",
        first$method,
        " are the high-entropy approximation"
      ),
      stage = 1L
    )
  }
  # A matrix replaces stage 1, and the stages below it are not exported.
  out <- c(
    out,
    common$one_unit,
    if (!is_null(quality)) list(quality),
    common$risks,
    # survey.lonely.psu does not apply to a matrix of a fixed-size stage.
    if (identical(first$kind, "rs_poisson")) {
      lonely_findings(traits[1], facts)
    } else {
      singleton_findings(
        traits[1],
        facts,
        class = "samplyr_error_pps_argument",
        effect = "unsupported",
        advice = "Omit `pps` for Brewer's approximation"
      )
    }
  )
  estimator_row(entry, out)
}

#' survey indexes a stage matrix by row, so it requires one row per stage-1
#' unit
#' @noRd
joint_rows_per_unit_findings <- function(traits, facts) {
  if (!traits[[1]]$clustered) {
    return(list())
  }
  note <- "survey matches the matrix to the rows, so the export stops with an
           error on a stage-1 unit with more than one row in the sample"
  if (length(traits) == 1L) {
    rows <- stage_fact(facts, traits[[1]]$stage)$rows_per_unit
    if (is_null(rows) || any(rows > 1) && !all(rows > 1)) {
      return(list(finding("risk", "samplyr_error_pps_rows_per_psu", note)))
    }
    if (all(rows > 1)) {
      return(list(finding(
        "unsupported",
        "samplyr_error_pps_rows_per_psu",
        note,
        stage = 1L,
        determined_by = "frame"
      )))
    }
    return(list())
  }
  # A stage the frame does not reach is judged by its design sample size.
  takes_more <- vapply(
    traits[-1],
    function(t) {
      fact <- stage_fact(facts, t$stage)
      if (is_null(fact)) {
        n <- t$draw$n
        return(
          !(is.numeric(n) && length(n) == 1L && n == 1 && is_null(t$draw$frac))
        )
      }
      length(fact$takes) > 0 && any(fact$takes > 1)
    },
    logical(1)
  )
  if (!any(takes_more)) {
    return(list())
  }
  by_frame <- vapply(
    traits[-1][takes_more],
    function(t) {
      !is_null(stage_fact(facts, t$stage))
    },
    logical(1)
  )
  if (any(by_frame)) {
    return(list(finding(
      "unsupported",
      "samplyr_error_pps_rows_per_psu",
      note,
      stage = 1L,
      determined_by = "frame"
    )))
  }
  list(finding(
    "unsupported",
    "samplyr_error_pps_rows_per_psu",
    note,
    stage = 1L
  ))
}

#' The take-all pools of an equal-probability first stage, from a sample
#'
#' Without facts for stage 1, they are read from the sample, since at such a
#' stage a unit is selected with probability 1 only in a take-all pool. The rows
#' are those of the export (`report_export_rows()`), and the flags and
#' probabilities those read for it (`flag_probability_one()`). Each value
#' present represents a pool.
#' @return `NULL` when the facts determine them or the sample cannot.
#' @noRd
realized_first_whole <- function(traits, facts, sample) {
  first <- traits[[1]]
  if (
    is_null(sample) ||
      length(traits) < 2L ||
      !identical(first$kind, "equal_wor") ||
      !is_null(stage_fact(facts, first$stage))
  ) {
    return(NULL)
  }
  df <- report_export_rows(sample)
  prob <- spec_stage_prob(df, first$stage)
  if (nrow(df) == 0L || is_null(prob)) {
    return(NULL)
  }
  flagged <- df[[stage_column("certainty", first$stage)]] %||%
    rep(FALSE, nrow(df))
  flags <- flagged %in% TRUE | is_certainty_probability(prob)
  unique(flags)
}

#' The realized first stage of a random-size draw, read from the export
#'
#' The rows contain the units counted at export, as `export_stage_spec()`
#' identifies them, and those selected with certainty, by the recorded flag
#' or by a probability of 1. A fact of the frame counts the certain units of
#' the frame, selected or not.
#' @return `NULL` without a sample or for a fixed-size first stage. Otherwise
#'   a fact with `realized`, `fixed`, `n_units` and `n_certainty`.
#' @noRd
realized_first_units <- function(design, traits, facts, sample) {
  first <- traits[[1]]
  if (is_null(sample) || !isTRUE(first$random_size)) {
    return(NULL)
  }
  rows <- report_export_rows(sample)
  if (nrow(rows) == 0L) {
    return(NULL)
  }
  spec <- tryCatch(
    export_stage_spec(rows, design, get_stages_executed(sample)),
    samplyr_error = null_unless_internal
  )
  stage <- spec$stage[[as.character(first$stage)]]
  ids <- stage$unit$id
  if (is_null(ids)) {
    return(NULL)
  }
  certain <- (stage$certainty %||% rep(FALSE, length(ids))) %in%
    TRUE |
    is_certainty_probability(stage$prob %||% rep(0, length(ids)))
  list(
    realized = TRUE,
    fixed = FALSE,
    n_units = length(unique(ids)),
    n_certainty = length(unique(ids[certain])),
    any_certain = any(certain)
  )
}

#' Whether every later stage of the export of a sample is a census
#'
#' Read from the stage spec of the export (`export_stage_spec()`), where a
#' zero row counts the stages from its recorded stage on as one unit in a
#' census, so a stage with no units below any selected unit adds no
#' variance.
#' @return `NULL` without a sample, or when the spec cannot be built.
#' @noRd
realized_later_census <- function(design, traits, sample) {
  if (is_null(sample) || length(traits) < 2L) {
    return(NULL)
  }
  rows <- report_export_rows(sample)
  if (nrow(rows) == 0L) {
    return(NULL)
  }
  spec <- tryCatch(
    export_stage_spec(rows, design, get_stages_executed(sample)),
    samplyr_error = null_unless_internal
  )
  if (is_null(spec)) {
    return(NULL)
  }
  all(vapply(spec$stage[-1], `[[`, logical(1), "census"))
}

#' The rows read for the export of a sample
#'
#' A selected unit with no lower-stage units has no row in the sample and a zero
#' row in the export (`export_rows()`), so these are read for a report on the
#' units of the sample. A sample rejected at export keeps its rows, since that
#' error has a separate finding.
#' @noRd
report_export_rows <- function(sample) {
  tryCatch(
    export_rows(sample, unfielded = TRUE, notify = FALSE),
    samplyr_error = null_unless_internal
  ) %||%
    as.data.frame(sample)
}

#' The generic replicate types
#' @noRd
generic_replicate_findings <- function(type, traits, facts, common) {
  out <- list()
  poisson <- Filter(function(t) identical(t$kind, "rs_poisson"), traits)
  if (length(poisson) > 0) {
    out <- c(
      out,
      list(problem_finding(poisson_replicates_problem(poisson[[1]]$stage)))
    )
  }
  pps_safe <- type %in% c("subbootstrap", "mrbbootstrap")
  first <- traits[[1]]
  # Take-all strata above a later stage are converted as certainty units,
  # which drops the correction of the other strata and stratifies stage 1.
  whole_fact <- stage_fact(facts, first$stage)$whole_certain
  # Without a frame, a pool declared take-all is a census, and a pool with a
  # finite sample size is sampled.
  whole <- whole_fact %||%
    common$realized_whole %||%
    if (length(traits) < 2L) {
      FALSE
    } else if (isTRUE(first$census)) {
      TRUE
    } else {
      design_whole_pools(first$draw) %||% FALSE
    }
  whole_by <- if (!is_null(whole_fact)) {
    "frame"
  } else if (!is_null(common$realized_whole)) {
    "sample"
  } else {
    "design"
  }
  spliced <- any(whole) &&
    type %in% c("JK1", "JKn", "bootstrap", "subbootstrap", "BRR", "Fay")
  if (spliced) {
    facts <- whole_pools_not_single(facts, first$stage)
  }
  # A single take-all stage keeps its full weight in every replicate.
  census <- length(traits) == 1L && report_takes_every_unit(first, facts)
  fpc_dropped <- identical(first$kind, "equal_wor") &&
    !all(whole) &&
    !census &&
    (type %in% c("BRR", "Fay", "subbootstrap") || spliced)
  # Probability-based types read minimum replacement as with replacement, and
  # a take-all first stage has no unit to resample.
  all_whole <- census ||
    (length(whole) > 0L && all(whole)) ||
    first$stage %in% common$certain
  as_wr <- stage_replicated_as_wr(first$draw, first$kind) &&
    !all_whole &&
    (!identical(type, "mrbbootstrap") ||
      is_dependent_hit_draw(first$draw))
  # The jackknife and bootstrap rebuild the first stage only for take-all pools.
  by_splice <- !as_wr && type %in% c("JK1", "JKn", "bootstrap")
  # Without a frame, a pool with a finite sample size may also be a census
  # when other pools are declared take-all, and then no pool is resampled.
  unsettled <- by_splice && whole_by == "design" && !all(whole)
  if ((as_wr || fpc_dropped) && !isTRUE(common$pooled_first)) {
    # A first stage read in collapsed variance strata is with replacement
    # already, so the export warns only when a stratum keeps its fraction.
    out <- c(
      out,
      list(finding(
        if (is.na(common$pooled_first) || unsettled) "risk" else "approximate",
        "samplyr_warning_replicate_wr_first_stage",
        paste0(
          "The first stage, drawn with ",
          first$method,
          ", is treated as",
          " drawn with replacement, ",
          if (is_dependent_hit_draw(first$draw)) {
            paste0(
              "which ignores the dependence between hits, as in every",
              " export except the generalized replicates and random groups"
            )
          } else {
            "so the variance tends to be too large"
          },
          if (unsettled) {
            ", unless every first-stage pool is selected in full, which the frame determines"
          }
        ),
        stage = first$stage,
        determined_by = if (by_splice) whole_by else "design"
      ))
    )
  }
  if (
    type %in%
      c("JK1", "JKn", "bootstrap") &&
      !spliced &&
      identical(first$kind, "equal_wor") &&
      !isTRUE(common$later_census) &&
      later_stage_may_sample(traits, facts)
  ) {
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_replicate_first_stage_fpc",
        "The finite population correction of the first stage also reduces the
         variance of the later stages, so the variance tends to be too small",
        stage = first$stage
      ))
    )
  }
  if (type %in% c("JK1", "JKn", "BRR", "Fay", "bootstrap", "subbootstrap")) {
    out <- c(
      out,
      certainty_stage_wr_findings(
        traits,
        facts,
        common$certain,
        common$realized_whole
      )
    )
  }
  out <- c(out, common$systematic, common$refusals, common$one_unit)
  if (identical(type, "mrbbootstrap")) {
    out <- c(out, mrbbootstrap_findings(traits, facts))
  }
  unsupported <- Filter(function(t) identical(t$kind, "unsupported"), traits)
  if (length(unsupported) > 0) {
    out <- c(
      out,
      list(
        if (pps_safe) {
          finding(
            "approximate",
            note = paste0(
              "The bootstrap does not recreate the constraints",
              " of ",
              unsupported[[1]]$method
            ),
            stage = unsupported[[1]]$stage
          )
        } else {
          finding(
            "unsupported",
            "samplyr_error_variance_method_unsupported",
            paste0(
              unsupported[[1]]$method,
              " at ",
              unsupported[[1]]$name,
              " has no variance estimator of this type"
            ),
            stage = unsupported[[1]]$stage
          )
        }
      )
    )
  }
  stratified <- replicate_first_stage_stratified(traits, facts) || spliced
  # Without the frame, a certainty rule drawn with replacement may or may
  # not select a unit, so whether stage 1 is stratified is unknown.
  unknown <- !stratified &&
    identical(first$kind, "wr") &&
    (has_certainty_rule(first$draw) || !is_null(first$draw$certainty_plan)) &&
    is_null(stage_fact(facts, first$stage))
  if (unknown && type %in% c("JK1", "JKn", "BRR", "Fay")) {
    out <- c(
      out,
      list(finding(
        "risk",
        "samplyr_error_svrep_conversion_failed",
        "A unit selected with certainty at stage 1 forms a separate stratum, so
         whether stage 1 is stratified in the replicate design depends on the
         frame"
      ))
    )
  }
  if (identical(type, "JK1") && stratified) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        "survey's JK1 requires an unstratified first stage, and this one is
         stratified in the replicate design (a PPS first stage, and units
         selected with certainty above a later stage, form separate strata)",
        stage = traits[[1]]$stage
      ))
    )
  }
  if (type %in% c("JKn", "BRR", "Fay") && !stratified && !unknown) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        "survey requires a stratified first stage for this type. JK1 and the
         bootstrap accept an unstratified one",
        stage = traits[[1]]$stage
      ))
    )
  }
  # survey converts an equal-probability first stage itself. samplyr
  # converts a PPS one and gives its census a zero variance.
  if (
    identical(type, "JKn") &&
      !spliced &&
      identical(first$kind, "equal_wor") &&
      report_takes_every_unit(first, facts)
  ) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        "survey's JKn stops with an error when every first-stage stratum is
         selected in full, because the first stage then has no sampling
         variance",
        stage = 1L,
        determined_by = if (isTRUE(first$census)) "design" else "frame"
      ))
    )
  }
  one_whole <- stage_fact(facts, first$stage)
  if (
    identical(type, "subbootstrap") &&
      length(traits) == 1L &&
      identical(first$kind, "equal_wor") &&
      !is_null(one_whole) &&
      any(one_whole$pool_census & one_whole$takes == 1)
  ) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        "A stratum selected in full has a single unit, which the rescaled
         bootstrap cannot resample",
        stage = first$stage,
        determined_by = "frame"
      ))
    )
  }
  if (type %in% c("JKn", "BRR", "Fay", "subbootstrap")) {
    lonely <- c(
      singleton_findings(
        traits[1],
        facts,
        class = "samplyr_error_svrep_conversion_failed",
        effect = "unsupported",
        advice = "survey cannot form replicates from such a stratum"
      ),
      certainty_singleton_findings(traits, facts)
    )
    if (identical(type, "JKn") && length(lonely) > 0L) {
      lonely <- jkn_lonely_policy(lonely, jkn_contrast(traits, facts))
    }
    out <- c(out, lonely)
  }
  if (type %in% c("bootstrap", "mrbbootstrap")) {
    out <- c(
      out,
      singleton_findings(
        if (identical(type, "bootstrap")) traits[1] else traits,
        facts,
        class = "samplyr_error_svrep_conversion_failed",
        effect = "unsupported",
        advice = "survey's bootstrap would give such a unit no variance"
      ),
      if (identical(type, "bootstrap")) {
        c(
          certainty_singleton_findings(traits, facts),
          bootstrap_scale_findings(traits, facts, spliced)
        )
      }
    )
  }
  if (type %in% c("BRR", "Fay")) {
    out <- c(out, brr_findings(traits, facts))
  }
  c(out, common$collapsed, common$risks)
}

#' The factor that survey's bootstrap applies to the variance of each stratum
#'
#' The strata of the replicate design are the first-stage strata outside
#' certainty and the stage-2 pools of the PSUs selected with certainty, read as
#' in `brr_findings()`.
#' @param spliced Whether take-all pools are converted as certainty units, which
#'   drops the first-stage correction.
#' @noRd
bootstrap_scale_findings <- function(traits, facts, spliced) {
  risk <- list(finding(
    "risk",
    "samplyr_warning_bootstrap_scale",
    "survey's bootstrap applies one scale to all strata, so the variance of a
     stratum is too small or too large when the numbers of sampled units differ
     or the stratum has a small population"
  ))
  first <- traits[[1]]
  fact <- stage_fact(facts, first$stage)
  if (is_null(fact)) {
    return(risk)
  }
  if (!fact$fixed) {
    return(list())
  }
  keep <- !fact$whole_certain & fact$takes > 0
  n <- fact$takes[keep]
  N <- if (identical(first$kind, "equal_wor") && !spliced) {
    fact$pool_sizes[keep]
  }
  # Units of collapsed strata are one stratum, read as drawn with replacement.
  groups <- fact$variance_groups[keep]
  if (anyDuplicated(groups[!fact$pool_census[keep]])) {
    n <- as.numeric(tapply(n, groups, sum))
    N <- NULL
  }
  if (
    length(traits) > 1L && (fact$n_certainty > 0 || any(fact$whole_certain))
  ) {
    second <- certain_parent_pools(traits, facts)
    if (is_null(second) || !second$fixed) {
      return(risk)
    }
    resampled <- !second$one & second$takes > 0
    if (any(resampled & second$census & is.na(second$below))) {
      return(risk)
    }
    resampled <- resampled & !(second$census & second$below %in% FALSE)
    n <- c(n, second$takes[resampled])
  }
  # The findings on single units describe the error of such a stratum.
  if (any(n == 1 & (if (is_null(N)) TRUE else N > 1))) {
    return(list())
  }
  text <- bootstrap_scale_text(n, N)
  if (is_null(text)) {
    return(list())
  }
  list(finding(
    "approximate",
    "samplyr_warning_bootstrap_scale",
    paste(
      "survey's bootstrap applies one scale to all strata, which multiplies the
       variance",
      text
    ),
    stage = first$stage,
    determined_by = "frame"
  ))
}

#' The effect of a stratum of one unit on JKn under `survey.lonely.psu`
#'
#' survey's JKn stops on such a stratum under `"fail"`, and `"adjust"`
#' gives it a variance. `"average"`, `"remove"` and `"certainty"` drop its
#' contrasts, and survey stops when no stratum keeps one.
#' @param contrast Whether a resampled stratum contains two units or more,
#'   `NA` when only the sample can determine it.
#' @noRd
jkn_lonely_policy <- function(lonely, contrast) {
  policy <- getOption("survey.lonely.psu", "fail")
  if (identical(policy, "fail")) {
    return(lonely)
  }
  if (identical(policy, "adjust") || isTRUE(contrast)) {
    return(list())
  }
  lapply(lonely, function(f) {
    if (is.na(contrast)) {
      f$effect <- "risk"
    }
    f$note <- paste0(
      f$note,
      ". Under `survey.lonely.psu = \"",
      policy,
      "\"`, survey's JKn requires a stratum of two sampled units or more"
    )
    f
  })
}

#' Whether a stratum that JKn resamples contains two units or more
#'
#' The first-stage strata outside certainty, and the stage-2 pools of the
#' PSUs selected with certainty, read as in `brr_findings()`.
#' @return `TRUE`, `FALSE`, or `NA` when only the sample can determine it.
#' @noRd
jkn_contrast <- function(traits, facts) {
  fact <- stage_fact(facts, traits[[1]]$stage)
  if (is_null(fact) || !fact$fixed) {
    return(NA)
  }
  takes <- fact$variance_takes %||% fact$takes[!fact$whole_certain]
  if (any(takes >= 2)) {
    return(TRUE)
  }
  if (
    (fact$n_certainty > 0 || any(fact$whole_certain)) &&
      length(traits) > 1L
  ) {
    second <- certain_parent_pools(traits, facts)
    if (is_null(second) || !second$fixed || any(second$unknown)) {
      return(NA)
    }
    surely <- !second$one & !(second$census & !(second$below %in% TRUE))
    if (any(second$takes[surely] >= 2)) {
      return(TRUE)
    }
    if (any(second$census & is.na(second$below))) {
      return(NA)
    }
  }
  FALSE
}

#' What the multistage rescaled bootstrap does not support
#'
#' As in `check_mrbbootstrap_supported()`: a stage drawn with unequal
#' probabilities without replacement, and a unit selected with probability 1
#' alone in its pool above a later stage. The frame determines the second.
#' Without it, a certainty rule is a risk, and so is a draw of one without
#' replacement, which selects the only unit of a pool of one.
#' @noRd
mrbbootstrap_findings <- function(traits, facts) {
  unequal <- Filter(
    function(t) {
      stage_unequal_wor(t$draw, t$kind) &&
        !isTRUE(t$census) &&
        !isTRUE(stage_fact(facts, t$stage)$census)
    },
    traits
  )
  if (length(unequal) > 0L) {
    return(list(finding(
      "unsupported",
      "samplyr_error_svrep_conversion_failed",
      paste0(
        unequal[[1]]$name,
        " is drawn with ",
        unequal[[1]]$method,
        ", which has no single sampling fraction per stratum for the",
        " multistage rescaled bootstrap"
      ),
      stage = unequal[[1]]$stage
    )))
  }
  for (t in traits[-length(traits)]) {
    # In variance strata, the export puts the certainty PSUs in one stratum,
    # so the plan determines whether that stratum has a single PSU.
    if (draws_one_per_zone(t$draw)) {
      register <- t$draw$certainty_plan$register
      if (sum(register$certainty %in% TRUE) == 1L) {
        return(list(finding(
          "unsupported",
          "samplyr_error_svrep_conversion_failed",
          paste0(
            "At ",
            t$name,
            ", a single PSU is selected with certainty, alone in its",
            " stratum, and the multistage rescaled bootstrap resamples no unit",
            " of a stratum of one unit, so the variance of the sampling inside",
            " it is lost"
          ),
          stage = t$stage
        )))
      }
      next
    }
    fact <- stage_fact(facts, t$stage)
    if (is_null(fact)) {
      if (has_certainty_rule(t$draw)) {
        return(list(finding(
          "risk",
          "samplyr_error_svrep_conversion_failed",
          paste0(
            "A unit selected with certainty at ",
            t$name,
            ", alone in its",
            " pool, cannot be resampled by the multistage rescaled",
            " bootstrap"
          )
        )))
      }
      # A draw of one selects the unit with certainty in a pool of one unit.
      n <- t$draw$n
      if (
        is.numeric(n) &&
          any(n == 1) &&
          is_null(t$draw$frac) &&
          !identical(t$kind, "wr")
      ) {
        return(list(finding(
          "risk",
          "samplyr_error_svrep_conversion_failed",
          paste0(
            "A unit drawn alone at ",
            t$name,
            " is selected with",
            " certainty when its pool has no other unit, and the",
            " multistage rescaled bootstrap cannot resample it"
          )
        )))
      }
      next
    }
    whole <- fact$pool_census | fact$whole_certain
    single <- (whole & fact$pool_sizes == 1) | fact$pool_certain == 1
    if (any(single)) {
      return(list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          "At ",
          t$name,
          ", a unit is selected with certainty alone in its pool,",
          " and the multistage rescaled bootstrap resamples no unit of a",
          " stratum of one unit, so the variance of the sampling inside it is",
          " lost"
        ),
        stage = t$stage,
        determined_by = "frame"
      )))
    }
  }
  list()
}

#' Stage 2 read as drawn with replacement inside a PSU selected with
#' certainty
#'
#' The generic replicate types resample the stage-2 units of a certainty
#' PSU. The export restores the correction of stage 2 when it was drawn with
#' equal probabilities without replacement and no stage below it samples. A
#' PPS stage 2 that is not a census of its pool, or a stage below that
#' samples, keeps the with-replacement reading
#' (`samplyr_warning_replicate_certainty_stage_wr`). The frame determines it
#' through the stage-2 pools under the certainty PSUs. Without them, a
#' census of stage 1 is read from the design, and a first stage that can
#' select a PSU with certainty is a risk. A stage 2 drawn with replacement
#' is read by `wr_certainty_stage_findings()`. Without facts, a realized
#' sample that shows a take-all pool is a risk too, as is a design that
#' declares one with `n = Inf`.
#' @param certain The stages known to contain only certainty units.
#' @param realized_whole The take-all stage-1 pools, from
#'   `realized_first_whole()`.
#' @noRd
certainty_stage_wr_findings <- function(
  traits,
  facts,
  certain = integer(0),
  realized_whole = NULL
) {
  if (length(traits) < 2L) {
    return(list())
  }
  second <- traits[[2]]
  pps <- identical(second$kind, "pps_wor")
  wr <- identical(second$kind, "wr")
  if (!pps && !wr && !identical(second$kind, "equal_wor")) {
    return(list())
  }
  first <- traits[[1]]
  note <- paste0(
    "Stage ",
    second$stage,
    " inside a PSU selected with",
    " certainty is treated as drawn with replacement, so the",
    " variance tends to be too large"
  )
  approximate <- function(determined_by) {
    list(finding(
      "approximate",
      "samplyr_warning_replicate_certainty_stage_wr",
      note,
      stage = second$stage,
      determined_by = determined_by
    ))
  }
  risk <- function(why) {
    list(finding(
      "risk",
      "samplyr_warning_replicate_certainty_stage_wr",
      paste0(note, ". ", why)
    ))
  }
  if (wr) {
    return(wr_certainty_stage_findings(
      traits,
      facts,
      certain,
      approximate,
      risk
    ))
  }
  pools <- certain_parent_pools(traits, facts)
  if (!is_null(pools)) {
    if (length(pools$takes) == 0L) {
      return(list())
    }
    below <- pools$below
    if (any(below %in% TRUE) || (pps && !all(pools$census))) {
      return(approximate("frame"))
    }
    return(
      if (anyNA(below)) {
        risk(
          "Whether a lower stage is sampled inside such a PSU depends on the
           frame or on the sample"
        )
      } else {
        list()
      }
    )
  }
  if (!pps && !later_stage_may_sample(traits[-1], facts)) {
    return(list())
  }
  fact <- stage_fact(facts, first$stage)
  if (!is_null(fact)) {
    if (fact$n_certainty > 0 || any(fact$whole_certain)) {
      return(risk(
        "The frame does not determine the stage-2 pools of such a PSU"
      ))
    }
    return(list())
  }
  if (isTRUE(first$census)) {
    return(approximate("design"))
  }
  if (any(realized_whole)) {
    return(risk(
      "The sample does not determine the stage-2 pools of such a PSU"
    ))
  }
  if (any(design_whole_pools(first$draw))) {
    return(risk(
      "Such a PSU is selected in full by the design, and the stage-2 pools
       inside it depend on the frame or the sample"
    ))
  }
  if (
    identical(first$kind, "pps_wor") ||
      has_certainty_rule(first$draw) ||
      !is_null(first$draw$certainty_plan)
  ) {
    return(risk(paste0(
      "Pass `frame` to see whether a PSU is selected with certainty at",
      " stage ",
      first$stage
    )))
  }
  list()
}

#' A stage 2 drawn with replacement inside a PSU selected with certainty
#'
#' Such a stage has no correction to lose, except for its certainty units,
#' which the export separates from the random hits as a census. The export
#' reads it as drawn with replacement when a stage below samples inside it,
#' and omits it otherwise. The frame counts the certainty units of each
#' pool. Without the frame, a stage known to contain only certainty units
#' has one in every certainty PSU, and a certainty rule at stage 2 may give
#' one.
#' @param approximate,risk The finding builders of
#'   `certainty_stage_wr_findings()`.
#' @noRd
wr_certainty_stage_findings <- function(
  traits,
  facts,
  certain,
  approximate,
  risk
) {
  if (!later_stage_may_sample(traits[-1], facts)) {
    return(list())
  }
  first <- traits[[1]]
  second <- traits[[2]]
  pools <- certain_parent_pools(traits, facts)
  if (!is_null(pools)) {
    return(if (any(pools$certain > 0)) approximate("frame") else list())
  }
  fact <- stage_fact(facts, first$stage)
  first_certain <- isTRUE(first$census) ||
    first$stage %in% certain ||
    isTRUE(fact$n_certainty > 0) ||
    any(fact$whole_certain)
  if (first_certain && second$stage %in% certain) {
    return(approximate(if (isTRUE(first$census)) "design" else "frame"))
  }
  second_may <- has_certainty_rule(second$draw) ||
    !is_null(second$draw$certainty_plan)
  first_may <- first_certain ||
    (is_null(fact) &&
      (identical(first$kind, "pps_wor") ||
        has_certainty_rule(first$draw) ||
        !is_null(first$draw$certainty_plan)))
  if (second_may && first_may) {
    return(risk(paste0(
      "Whether a unit is selected with certainty at stage ",
      second$stage,
      " inside such a PSU depends on the frame"
    )))
  }
  list()
}

#' A PSU selected with certainty that has a single unit below it
#'
#' The generic replicate types make each certainty PSU a stratum of its
#' stage-2 units, so a sample size of one there gives a stratum with one
#' unit.
#' Without a frame, `singleton_findings()` already reports the risk.
#' @noRd
certainty_singleton_findings <- function(traits, facts) {
  if (length(traits) < 2L) {
    return(list())
  }
  first <- stage_fact(facts, traits[[1]]$stage)
  if (is_null(first) || (first$n_certainty == 0 && !any(first$whole_certain))) {
    return(list())
  }
  note <- "A PSU selected with certainty forms a stratum of its stage-2 units
           in the replicate design, and such a stratum with a single unit
           cannot be resampled"
  second <- stage_fact(facts, traits[[2]]$stage)
  hit <- wr_certain_parent_single(traits, facts)
  if (identical(hit$state, "single")) {
    return(list(finding(
      "unsupported",
      "samplyr_error_svrep_conversion_failed",
      paste0(
        "At stage ",
        hit$stage,
        ", a single unit is selected from a pool of",
        " a PSU selected with certainty. Each such PSU forms a stratum of",
        " its stage-2 units in the replicate design, so survey cannot form",
        " replicates from it"
      ),
      stage = hit$stage,
      determined_by = "frame"
    )))
  }
  if (identical(hit$state, "none")) {
    # A pool of one unit is a census, so the PSU is a stratum of that one
    # unit, which adds no variance unless units are drawn inside it later.
    if (isFALSE(hit$samples_below)) {
      return(list())
    }
    if (isTRUE(hit$samples_below)) {
      return(list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          "At stage ",
          hit$stage,
          ", a PSU selected with certainty has a",
          " single unit, and a later stage is drawn inside it. Each such",
          " PSU forms a stratum of its stage-2 units in the replicate",
          " design, so survey cannot form replicates from it"
        ),
        stage = hit$stage,
        determined_by = "frame"
      )))
    }
  }
  if (is_null(second)) {
    return(list(finding("risk", "samplyr_error_svrep_conversion_failed", note)))
  }
  single <- sum(second$certain_parent_single)
  if (second$fixed && single > 0) {
    return(list(finding(
      "unsupported",
      "samplyr_error_svrep_conversion_failed",
      paste0(
        "In ",
        single,
        " stage-2 pool",
        if (single > 1) "s" else "",
        " under a PSU selected with certainty, a single unit is",
        " selected. Each such PSU forms a stratum of its stage-2 units",
        " in the replicate design, so survey cannot form replicates from",
        " it"
      ),
      stage = traits[[2]]$stage,
      determined_by = "frame"
    )))
  }
  if (
    (!second$fixed && length(second$certain_parent_takes) > 0) ||
      any(second$certain_parent_unknown)
  ) {
    return(list(finding("risk", "samplyr_error_svrep_conversion_failed", note)))
  }
  list()
}

#' A take-all stage-1 pool above a later stage is not a single-unit stratum
#'
#' Its units are certainty units in the replicate conversion, so a pool of
#' one is not a stratum with a single unit outside certainty.
#' @noRd
whole_pools_not_single <- function(facts, stage) {
  for (pos in seq_along(facts)) {
    if (identical(facts[[pos]]$stage, stage)) {
      facts[[pos]]$singleton[facts[[pos]]$whole_certain] <- FALSE
    }
  }
  facts
}

#' Does a stage below the first add variance?
#'
#' Without a frame, a later stage is assumed to sample unless its design
#' selects every unit.
#' @noRd
later_stage_may_sample <- function(traits, facts) {
  any(vapply(
    traits[-1],
    function(t) {
      !report_takes_every_unit(t, facts)
    },
    logical(1)
  ))
}

#' Is the first stage the replicate types resample stratified?
#'
#' A PPS first stage is converted separately, and that conversion always
#' passes a strata term to survey.
#' @noRd
replicate_first_stage_stratified <- function(traits, facts = NULL) {
  first <- traits[[1]]
  # A unit selected with certainty by a stage drawn with replacement is a
  # separate stratum, when the frame has one.
  wr_certain <- identical(first$kind, "wr") &&
    isTRUE(stage_fact(facts, first$stage)$n_certainty > 0)
  identical(first$kind, "pps_wor") || first$stratified || wr_certain
}

#' A stage of one unit in a PSU selected with certainty by a WR stage 1
#'
#' Each certainty PSU is selected once, so its stage-2 allocation applies
#' once, regardless of how often the other PSUs are selected. The frame
#' shows whether there
#' is such a PSU, and the facts of the stage below a draw with replacement
#' are not resolved. A sample size of one is a single unit outside certainty
#' unless the pool is a census: a pool of one unit selected without
#' replacement adds no variance.
#' @return `NULL` when the shape does not apply. Otherwise a list of the
#'   `stage`, its `state` and `samples_below`. The state is `"single"` when a
#'   pool under a certainty PSU has one unit outside certainty, `"none"` when
#'   none does, and `"unknown"` when the frame does not resolve those pools.
#'   `samples_below` indicates whether units are drawn at a later stage inside
#'   the units selected there, as `wr_certain_child_pools()` returns it.
#' @noRd
wr_certain_parent_single <- function(traits, facts) {
  if (!wr_certain_single_shape(traits)) {
    return(NULL)
  }
  first <- stage_fact(facts, traits[[1]]$stage)
  if (
    !isTRUE(first$n_certainty > 0) ||
      !is_null(stage_fact(facts, traits[[2]]$stage))
  ) {
    return(NULL)
  }
  child <- first$certain_child_pools
  state <- if (is_null(child)) {
    "unknown"
  } else if (any(child$pools$take == 1 & !child$pools$census)) {
    "single"
  } else {
    "none"
  }
  list(
    stage = traits[[2]]$stage,
    state = state,
    samples_below = if (is_null(child)) NA else child$samples_below
  )
}

#' Balanced half-samples pair the units of each first-stage stratum
#' @noRd
brr_findings <- function(traits, facts) {
  fact <- stage_fact(facts, traits[[1]]$stage)
  note <- "Balanced half-samples require an even number of sampled units, at
           least two, in every first-stage stratum"
  draw <- traits[[1]]$draw
  if (draws_one_per_zone(draw)) {
    # The plan fixes the variance strata, one sampled PSU per zone.
    reg <- draw$certainty_plan$register
    zoned <- !is.na(reg$variance_stratum)
    cells <- unique(data.frame(
      zone = paste(reg$stratum, reg$zone),
      variance_stratum = reg$variance_stratum
    )[zoned, ])
    if (any(tabulate(cells$variance_stratum) %% 2L != 0L)) {
      return(list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        note,
        stage = traits[[1]]$stage
      )))
    }
  }
  if (is_null(fact) || !fact$fixed) {
    return(list(finding("risk", "samplyr_error_svrep_conversion_failed", note)))
  }
  pairs_up <- function(takes) all(takes == 0 | (takes >= 2 & takes %% 2 == 0))
  # A certainty PSU is a stratum of its stage-2 units.
  if (
    (fact$n_certainty > 0 || any(fact$whole_certain)) &&
      length(traits) > 1L
  ) {
    second <- certain_parent_pools(traits, facts)
    if (is_null(second) || !second$fixed) {
      return(list(finding(
        "risk",
        "samplyr_error_svrep_conversion_failed",
        note
      )))
    }
    # A pool of one unit, or a take-all pool with no draw below, is not a
    # half-sample stratum. The sample resolves what the frame does not.
    census <- second$census
    below <- second$below
    takes <- second$takes
    surely <- !second$one & !(census & !(below %in% TRUE))
    maybe <- !second$one & !(census & below %in% FALSE)
    if (!pairs_up(takes[surely])) {
      return(list(finding(
        "unsupported",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          note,
          ", and a PSU selected with certainty forms a stratum of its",
          " stage-2 units"
        ),
        stage = traits[[2]]$stage,
        determined_by = "frame"
      )))
    }
    if (!pairs_up(takes[maybe])) {
      return(list(finding(
        "risk",
        "samplyr_error_svrep_conversion_failed",
        note
      )))
    }
    if (any(second$unknown)) {
      return(list(finding(
        "risk",
        "samplyr_error_svrep_conversion_failed",
        note
      )))
    }
  }
  takes <- fact$variance_takes %||% fact$takes[!fact$whole_certain]
  if (!pairs_up(takes)) {
    return(list(finding(
      "unsupported",
      "samplyr_error_svrep_conversion_failed",
      note,
      stage = traits[[1]]$stage,
      determined_by = "frame"
    )))
  }
  list()
}

#' The Rao-Wu-Yue-Beaumont bootstrap
#' @noRd
rwyb_findings <- function(traits, facts, common) {
  out <- list()
  methods <- character(0)
  for (t in traits) {
    refusal <- tryCatch(
      {
        methods <- c(methods, rwyb_stage_method(t$draw))
        NULL
      },
      samplyr_error_rwyb_method = function(e) e
    )
    if (!is_null(refusal)) {
      out <- c(
        out,
        list(finding(
          "unsupported",
          "samplyr_error_rwyb_method",
          paste0("RWYB has no mapping for ", t$method, " at ", t$name),
          stage = t$stage
        ))
      )
      return(out)
    }
  }
  out <- c(out, common$systematic)
  pps <- Filter(
    function(t) {
      identical(t$kind, "pps_wor") && !draws_one_per_zone(t$draw)
    },
    traits
  )
  if (length(pps) > 0) {
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_rwyb_pps_approximation",
        "RWYB approximates the joint probabilities of unequal-probability
       sampling without replacement",
        stage = pps[[1]]$stage
      ))
    )
  }
  out <- c(out, common$refusals, common$collapsed, common$risks)
  # A Poisson stage that selects nothing gives its parent a zero row.
  poisson <- Filter(
    function(t) {
      identical(t$kind, "rs_poisson") && t$stage > traits[[1]]$stage
    },
    traits
  )
  if (length(poisson) > 0) {
    out <- c(
      out,
      list(finding(
        "risk",
        note = paste0(
          "A selected unit in which ",
          poisson[[1]]$name,
          " selects nothing is a zero row, so estimates require",
          " `na.rm = TRUE`"
        )
      ))
    )
  }
  advice <- "At the final stage, pass `lonely.psu = \"certainty\"` to treat it
             as selected with certainty"
  c(
    out,
    singleton_findings(
      traits,
      facts,
      class = "samplyr_error_rwyb_singleton",
      effect = "unsupported",
      advice = advice,
      skip = function(t) identical(t$kind, "rs_poisson")
    ),
    wr_certain_single_findings(
      traits,
      facts,
      "samplyr_error_rwyb_singleton",
      "unsupported",
      advice
    )
  )
}

#' Whether the joint probabilities of a stage can be computed
#'
#' They are rebuilt from the inclusion probability of every unit of the
#' stage. The frame digest stores these for a clustered stage with
#' `frame_digest = "summary"` or `"full"`. For an element stage it stores
#' them with `"full"`, and with `"summary"` when the probabilities are
#' constant within each pool. A design has no digest yet, so an element
#' stage is a risk. An executed sample resolves it.
#' @param sample The executed sample the report is about, or NULL.
#' @param phase The phase of the stage in a two-phase report, or NULL.
#' @return A list of one finding, or an empty list when the record is kept.
#' @noRd
genrep_joint_record_finding <- function(trait, sample, phase = NULL) {
  need <- paste0(
    "Computing the joint probabilities of ",
    trait$name,
    if (!is_null(phase)) paste0(" of phase ", phase),
    " requires the inclusion probability of every unit of the stage"
  )
  if (is_null(sample)) {
    if (isTRUE(trait$clustered)) {
      return(list())
    }
    return(list(finding(
      "risk",
      "samplyr_error_variance_joint_unavailable",
      paste0(
        need,
        ". When the probabilities vary within a pool of an element stage,",
        " only `frame_digest = \"full\"` records them"
      )
    )))
  }
  digest <- read_frame_digest(sample)
  if (identical(digest$status, "invalidated")) {
    return(list(finding(
      "risk",
      "samplyr_error_variance_joint_unavailable",
      paste0(need, ", and the frame digest no longer matches this sample")
    )))
  }
  if (is_null(digest)) {
    return(list(finding(
      "unsupported",
      "samplyr_error_no_digest",
      paste0(need, ", and this sample has no frame digest"),
      stage = trait$stage,
      determined_by = "sample"
    )))
  }
  ids <- vapply(digest$stages, function(s) s$stage_id, integer(1))
  record <- digest$stages[[match(trait$stage, ids)]]
  if (!is_null(record) && record$storage %in% c("units", "constant")) {
    return(list())
  }
  list(finding(
    "unsupported",
    "samplyr_error_variance_joint_unavailable",
    paste0(
      need,
      ", and the frame digest of this sample has only a summary of them.",
      " Execute the design with `frame_digest = \"full\"`"
    ),
    stage = trait$stage,
    determined_by = "sample"
  ))
}

#' What the frame or the design indicates about PRNs reused across hits
#'
#' The design route of `prn_repeated_parent_problem()`. A stage's digest
#' comes from the frame facts, and its listing flags from the frame it
#' draws from. A phase-1 sample given as `frame` is read as on the sample
#' route, and its stages that can repeat a unit are parents of this design.
#' @noRd
prn_repeated_parent_preview <- function(design, facts, frame, phase1) {
  chain <- sample_phase_chain(phase1)
  earlier <- NULL
  if (length(chain) > 0L) {
    found <- prn_repeated_parent_problem(phase1)
    if (!is_null(found)) {
      found$phase <- found$phase %||% 1L
      return(found)
    }
    for (p in seq_along(chain)) {
      j <- sample_repeating_stage(chain[[p]])
      if (!is_null(j)) {
        earlier <- list(design = get_design(chain[[p]]), stage = j, phase = p)
        break
      }
    }
  }
  stages <- seq_along(design$stages)
  listed <- lapply(stages, function(k) {
    rows <- if (is_null(frame)) {
      phase1
    } else {
      variance_strata_stage_frame(frame, k)
    }
    stage_frame_lists_hits(
      design,
      k,
      if (is.data.frame(rows)) rows else data.frame(),
      if (k == 1L) phase1
    )
  })
  names(listed) <- as.character(stages)
  found <- prn_repeated_stage_problem(
    design,
    stages,
    function(k) stage_fact(facts, k)$record,
    listed,
    earlier
  )
  if (!is_null(found) && length(chain) > 0L) {
    found$phase <- length(chain) + 1L
  }
  found
}

#' The row of an export for PRNs reused across the hits of a unit
#'
#' Every export except random groups rejects it before reading the stages.
#' Where only the frame shows whether the parent repeats a unit, the error
#' is a risk.
#' @noRd
prn_repeated_parent_row <- function(row, found) {
  if (
    identical(row$status, "not_applicable") ||
      identical(row$estimator, "Random groups")
  ) {
    return(row)
  }
  at <- prn_repeated_parent_lines(found)
  note <- paste0(
    at$stage,
    " is drawn on permanent random numbers below ",
    at$parent,
    ", where a unit can be selected more than once, so each hit of a",
    " unit gives a copy of the same subsample"
  )
  if (is.na(found$repeats)) {
    risk <- paste0(
      "Unsupported if a unit can be selected more than once at ",
      at$parent,
      ", which depends on the frame: ",
      note,
      " (samplyr_error_prn_repeated_parent)"
    )
    row$sample_risk <- if (is.na(row$sample_risk)) {
      risk
    } else {
      paste0(row$sample_risk, ". ", risk)
    }
    return(row)
  }
  row$status <- "unsupported"
  row$determined_by <- found$determined_by
  row$class <- "samplyr_error_prn_repeated_parent"
  row$note <- note
  row$phase <- if (is_null(found$phase)) {
    NA_integer_
  } else {
    as.integer(found$phase)
  }
  row$stage <- as.integer(found$stage)
  row
}

#' The row of an export for a sample that selected nothing
#'
#' Both exports reject it before any other check, so every row of an export
#' is an error that the sample determines.
#' @noRd
empty_sample_row <- function(row, sample) {
  if (
    nrow(sample) > 0L ||
      length(sample_empty_parents(sample)) > 0L ||
      identical(row$status, "not_applicable")
  ) {
    return(row)
  }
  row$status <- "unsupported"
  row$determined_by <- "sample"
  row$class <- "samplyr_error_survey_empty_sample"
  row$note <- "The sample has no rows, so it cannot be exported"
  row$phase <- NA_integer_
  row$stage <- NA_integer_
  row
}

#' Random groups read a sample's replicates after its emptiness
#' @noRd
random_groups_sample_row <- function(row, sample) {
  if (!identical(row$estimator, "Random groups")) {
    return(row)
  }
  problem <- random_groups_input_problem(sample)
  if (is_null(problem)) {
    row$sample_risk <- NA_character_
    return(row)
  }
  refused_by_sample(
    row,
    problem$class,
    cli::format_inline(problem$message[[1]])
  )
}

#' Every export but random groups reads a sample's replicates first
#' @noRd
replicated_sample_row <- function(row, sample) {
  if (
    identical(row$status, "not_applicable") ||
      identical(row$estimator, "Random groups") ||
      !".replicate" %in% names(sample) ||
      !(anyNA(sample$.replicate) || has_multiple_replicates(sample))
  ) {
    return(row)
  }
  refused_by_sample(
    row,
    "samplyr_error_replicated_sample_unsupported",
    "The sample contains several replicates. Select one first, with
     `dplyr::filter(x, .replicate == r)`"
  )
}

#' The export route of a sample with units recorded as not fielded
#'
#' `NULL` when the sample is exported by its ordinary route. Otherwise `kind`
#' is "lost" (a continuation that lost its record), "early" (the last stage
#' is not drawn yet), "poisson" (a Poisson stage rules out the export, with
#' the class of its error) or "ultimate" (by ultimate clusters), with the
#' facts of that export that the report requires. A later phase drawn from a recorded
#' sample is "earlier", which `variance_estimators()` sets itself. The field
#' `unsupported` is `TRUE` for primary units drawn by a method without a
#' variance estimator, which the rescaled bootstrap alone accepts.
#' @noRd
recorded_export_route <- function(x, relax_unsupported = FALSE) {
  lost <- setdiff(chain_disposition_stages(x), names(sample_dispositions(x)))
  if (length(lost) > 0L) {
    return(list(kind = "lost"))
  }
  if (!holds_unfielded_units(x) || holds_settled_reserve(x)) {
    return(NULL)
  }
  last <- length(get_design(x)$stages)
  if (max(get_stages_executed(x)) < last) {
    return(list(kind = "early", last = last))
  }
  no_fielded <- any(vapply(
    sample_dispositions(x),
    function(r) {
      counts <- r$pools$counts
      any(counts$n_worked == 0L & (counts$n_nonworked + counts$n_unknown) > 0L)
    },
    logical(1)
  ))
  svy <- tryCatch(
    suppressWarnings(
      build_reserve_svydesign(
        x,
        nest = TRUE,
        dots = list(),
        fn_name = "variance_estimators",
        check_lonely = FALSE,
        below_certain = TRUE,
        relax_unsupported = relax_unsupported
      ),
      classes = "samplyr_warning_disposition_no_fielded"
    ),
    samplyr_error_multistage_poisson_stage1 = identity,
    samplyr_error_multistage_poisson_later = identity,
    samplyr_error_variance_method_unsupported = identity
  )
  if (inherits(svy, "samplyr_error_variance_method_unsupported")) {
    route <- recorded_export_route(x, relax_unsupported = TRUE)
    route$unsupported <- TRUE
    return(route)
  }
  if (inherits(svy, "condition")) {
    return(list(
      kind = "poisson",
      class = class(svy)[[1]],
      no_fielded = no_fielded
    ))
  }
  # The replicates resample the strata that are not census strata.
  drawn <- !attr(svy, "samplyr_census_rows")
  strata <- svy$strata[[1]][drawn]
  n_psu <- tapply(svy$cluster[[1]][drawn], strata, function(p) {
    length(unique(p))
  })
  list(
    kind = "ultimate",
    no_fielded = no_fielded,
    # survey reads a design as stratified when it was given strata.
    stratified = any(drawn) && isTRUE(svy$has.strata),
    unstratified = any(drawn) && !isTRUE(svy$has.strata),
    paired = all(n_psu >= 2L & n_psu %% 2L == 0L),
    genuine_lonely = any(n_psu == 1L),
    contrast = any(n_psu >= 2L),
    bootstrap_scale = bootstrap_scale_text(as.numeric(n_psu))
  )
}

#' How the linearization of a recorded sample answers its row
#'
#' The export represents every stage, as without a record, so the row is the
#' ordinary one. Only the alternative to a Poisson stage differs, because RWYB
#' does not support a recorded sample.
#' @noRd
recorded_taylor_row <- function(row, route) {
  poisson <- c(
    "samplyr_error_multistage_poisson_stage1",
    "samplyr_error_multistage_poisson_later"
  )
  if (row$class %in% poisson) {
    row$note <- "survey has no multi-stage linearization with a Poisson stage"
    if (!identical(route$kind, "poisson")) {
      row$note <- paste0(
        row$note,
        ". With `stages = 1`, the sample is exported by ultimate clusters"
      )
    }
  }
  if (!identical(row$status, "unsupported") && isTRUE(route$no_fielded)) {
    risk <- "A pool has units not fielded and no fielded unit, so its weight is
             excluded from estimates (samplyr_warning_disposition_no_fielded)"
    risk <- gsub("[[:space:]]+", " ", risk)
    row$sample_risk <- if (is.na(row$sample_risk)) {
      risk
    } else {
      paste(row$sample_risk, risk, sep = ". ")
    }
  }
  row
}

#' How the export of a recorded sample answers each row
#'
#' The linearization represents every stage. The replicates are by ultimate
#' clusters, where the first stage is read as drawn with replacement and the
#' stages below are included in the totals, so the types that replicate every
#' stage are not supported and the others raise no warning about the first
#' stage.
#' @noRd
recorded_sample_row <- function(row, route) {
  # Both exports stop with these errors before they read the record.
  earlier <- c(
    "samplyr_error_prn_repeated_parent",
    "samplyr_error_variance_strata_unsupported"
  )
  if (identical(row$status, "not_applicable") || row$class %in% earlier) {
    return(row)
  }
  class <- "samplyr_error_disposition_export"
  if (identical(route$kind, "lost")) {
    return(refused_by_sample(
      row,
      class,
      "The units recorded as not fielded by an earlier call are missing from
       the sample"
    ))
  }
  if (identical(route$kind, "earlier")) {
    return(refused_by_sample(
      row,
      class,
      "Its units were recorded as not fielded in an earlier phase, and the
       export of a later phase does not support them"
    ))
  }
  if (identical(route$kind, "early")) {
    return(refused_by_sample(
      row,
      class,
      paste0(
        "Stage ",
        route$last,
        ", whose final units are counted by `unit_size`, is not drawn yet"
      )
    ))
  }
  if (identical(row$estimator, "Taylor linearization")) {
    return(recorded_taylor_row(row, route))
  }
  every_stage <- c(
    "Multistage rescaled bootstrap",
    "Rao-Wu-Yue-Beaumont bootstrap",
    "Generalized bootstrap",
    "Fay's generalized replication"
  )
  if (row$estimator %in% every_stage) {
    return(refused_by_sample(
      row,
      class,
      "It replicates every stage, and a unit not fielded has no rows at the
        stages below it"
    ))
  }
  if (identical(row$estimator, "Linearization, joint probabilities")) {
    return(refused_by_sample(
      row,
      "samplyr_error_survey_argument",
      "A joint matrix describes the first stage alone, and the export of units
       not fielded requires every stage"
    ))
  }
  if (
    identical(route$kind, "poisson") &&
      !identical(row$estimator, "Random groups")
  ) {
    return(refused_by_sample(
      row,
      route$class,
      "By ultimate clusters, the variance of the random sample size of a
       Poisson stage would be omitted"
    ))
  }
  if (
    isTRUE(route$unsupported) &&
      !row$estimator %in% c("Rescaled bootstrap", "Random groups")
  ) {
    return(refused_by_sample(
      row,
      "samplyr_error_variance_method_unsupported",
      "The primary units are drawn by a method without a variance estimator"
    ))
  }
  # survey's own rules on the ultimate clusters' strata.
  conversion <- "samplyr_error_svrep_conversion_failed"
  if (identical(row$estimator, "Jackknife (JK1)") && route$stratified) {
    return(refused_by_sample(
      row,
      conversion,
      "survey's JK1 requires an unstratified first stage, and the ultimate
       clusters are stratified"
    ))
  }
  half_samples <- c(
    "Balanced repeated replication",
    "Fay's balanced repeated replication"
  )
  by_strata <- c("Stratified jackknife (JKn)", half_samples)
  if (row$estimator %in% by_strata && route$unstratified) {
    return(refused_by_sample(
      row,
      conversion,
      "survey requires a stratified first stage for this type, and the ultimate
       clusters are not stratified"
    ))
  }
  if (row$estimator %in% half_samples && !route$paired) {
    return(refused_by_sample(
      row,
      conversion,
      "Balanced half-samples require an even number of primary units, at least
       two, in every stratum of the ultimate clusters"
    ))
  }
  lonely_refused <- c(
    "Stratified jackknife (JKn)",
    "Rescaled bootstrap",
    "Bootstrap"
  )
  # survey's JKn applies survey.lonely.psu where another stratum is resampled.
  policy <- getOption("survey.lonely.psu", "fail")
  jkn_policy <- identical(policy, "adjust") ||
    (!identical(policy, "fail") && route$contrast)
  if (
    row$estimator %in%
      lonely_refused &&
      route$genuine_lonely &&
      !(identical(row$estimator, "Stratified jackknife (JKn)") && jkn_policy)
  ) {
    return(refused_by_sample(
      row,
      conversion,
      "A stratum of the ultimate clusters has a single primary unit"
    ))
  }
  ruled <- c(
    "Jackknife (JK1)",
    lonely_refused,
    half_samples,
    "Bootstrap"
  )
  if (
    (identical(row$status, "unsupported") && !row$estimator %in% ruled) ||
      identical(row$estimator, "Random groups")
  ) {
    return(row)
  }
  stated <- if (is.na(row$class)) {
    character(0)
  } else {
    strsplit(row$class, ", ", fixed = TRUE)[[1]]
  }
  # The route applies its own rules above, so no error class of the
  # ordinary route remains on a row that it exports.
  stated <- setdiff(
    stated[!startsWith(stated, "samplyr_error_")],
    c(
      "samplyr_warning_replicate_wr_first_stage",
      "samplyr_warning_replicate_first_stage_fpc",
      "samplyr_warning_bootstrap_scale",
      "samplyr_warning_lonely_psu"
    )
  )
  scaled <- identical(row$estimator, "Bootstrap") &&
    !is_null(route$bootstrap_scale)
  if (scaled) {
    stated <- c(stated, "samplyr_warning_bootstrap_scale")
  }
  if (route$no_fielded) {
    stated <- c(stated, "samplyr_warning_disposition_no_fielded")
  }
  row$status <- "approximate"
  row$determined_by <- "sample"
  row$class <- if (length(stated)) {
    paste(stated, collapse = ", ")
  } else {
    NA_character_
  }
  row$note <- paste(
    "By ultimate clusters: the first-stage units are treated as drawn",
    "with replacement, and the stages below are included in their totals"
  )
  if (scaled) {
    row$note <- paste0(
      row$note,
      ". survey's bootstrap applies one scale to all strata, which multiplies",
      " the variance ",
      route$bootstrap_scale
    )
  }
  row$sample_risk <- NA_character_
  row$phase <- NA_integer_
  row$stage <- 1L
  row
}

#' Mark a row as unsupported, as the sample itself shows
#' @noRd
refused_by_sample <- function(row, class, note) {
  row$status <- "unsupported"
  row$determined_by <- "sample"
  row$class <- class
  row$note <- note
  row$sample_risk <- NA_character_
  row$phase <- NA_integer_
  row$stage <- NA_integer_
  row
}

#' What the generalized replicates check, in the order of the export
#'
#' The stage's variance form is chosen by the export's own routing
#' (`variance_stage_family()`), so the report cannot disagree with it.
#' @param pps_joint `FALSE` for a form that reads no joint probabilities, as
#'   `build_variance_input()` with the same argument.
#' @noRd
genrep_findings <- function(
  key,
  traits,
  facts,
  common,
  one_unit,
  sample = NULL,
  pps_joint = TRUE
) {
  out <- c(list(), common$refusals)
  # The export stops with an error at the first stage whose record lacks
  # them. None is required for a stage read in collapsed strata.
  joint_stages <- Filter(
    function(t) {
      pps_joint &&
        t$method %in% variance_joint_methods &&
        !draws_one_per_zone(t$draw)
    },
    traits
  )
  for (t in joint_stages) {
    found <- genrep_joint_record_finding(t, sample)
    if (length(found) > 0L) {
      out <- c(out, found)
      break
    }
  }
  for (t in traits) {
    if (draws_one_per_zone(t$draw)) {
      next
    }
    stage <- list(
      stage = t$stage,
      method = t$method,
      kind = t$kind,
      balanced_wr = t$method %in% balanced_wr_methods,
      variance_family = t$draw$method_variance,
      balanced_and_spread = !is_null(t$draw$aux) && !is_null(t$draw$spread)
    )
    family <- tryCatch(
      variance_stage_family(stage, call = NULL),
      samplyr_error_variance_method_unsupported = function(e) NULL
    )
    if (is_null(family)) {
      return(c(
        out,
        list(finding(
          "unsupported",
          "samplyr_error_variance_method_unsupported",
          paste0(
            "No variance form is available for ",
            t$method,
            " at ",
            t$name
          ),
          stage = t$stage
        ))
      ))
    }
    if (
      identical(family, "brewer") &&
        !t$systematic &&
        !t$stage %in% common$certain
    ) {
      note <- if (
        identical(t$method, "cube") ||
          identical(t$draw$method_variance, "balanced")
      ) {
        paste0(
          "For the balanced ",
          t$name,
          ", Brewer's approximation is used,",
          " and it ignores the balancing"
        )
      } else if (identical(t$method, "pps_brewer")) {
        paste0(
          "Brewer's approximation at ",
          t$name,
          ", or Sen-Yates-Grundy in a stratum whose exact joint",
          " probabilities can be computed from the record of the sample"
        )
      } else {
        paste0("Brewer's approximation at ", t$name)
      }
      out <- c(out, list(finding("approximate", note = note, stage = t$stage)))
    }
    if (identical(family, "bwr_wr") && !t$stage %in% common$certain) {
      out <- c(
        out,
        list(finding(
          "approximate",
          note = paste0(
            "The hits of ",
            t$name,
            " beyond the integer part of",
            " each unit's expected hits are treated as drawn with",
            " replacement, which ignores the balancing and their",
            " dependence"
          ),
          stage = t$stage
        ))
      )
    }
    if (identical(family, "pmr_wr") && !t$stage %in% common$certain) {
      out <- c(
        out,
        list(finding(
          "approximate",
          note = paste0(
            "The hits of ",
            t$name,
            " beyond the integer part of",
            " each unit's expected hits are treated as drawn with",
            " replacement, which ignores their dependence"
          ),
          stage = t$stage
        ))
      )
    }
    if (identical(family, "local_mean") && !t$stage %in% common$certain) {
      out <- c(
        out,
        list(finding(
          "approximate",
          note = paste0(
            "The local mean estimator, which has no finite population",
            " correction, is used for the spatially balanced ",
            t$name
          ),
          stage = t$stage
        ))
      )
    }
  }
  out <- c(out, common$systematic, common$collapsed, common$risks)
  poisson <- Filter(
    function(t) {
      identical(t$kind, "rs_poisson") && t$stage > traits[[1]]$stage
    },
    traits
  )
  if (length(poisson) > 0) {
    out <- c(
      out,
      list(finding(
        "risk",
        note = paste0(
          "A selected unit in which ",
          poisson[[1]]$name,
          " selects nothing is a zero row, so estimates require",
          " `na.rm = TRUE`"
        )
      ))
    )
  }
  if (identical(key, "fay_gen_rep")) {
    out <- c(
      out,
      list(finding(
        "risk",
        "samplyr_error_variance_rank_limit",
        "Exact replicates require the rank of the variance form to be at most
         `max_rank`, and the rank is close to the number of units sampled at
         every stage"
      ))
    )
  }
  advice <- "Collapse such strata with `stratify_by(variance_strata = )`"
  single <- lapply(
    Filter(function(f) identical(f$effect, "unsupported"), one_unit),
    function(f) {
      finding(
        "unsupported",
        "samplyr_error_variance_singleton",
        "Stage 1 has a single unit not recorded as selected with certainty",
        stage = f$stage,
        determined_by = "frame"
      )
    }
  )
  c(
    out,
    single,
    singleton_findings(
      traits,
      facts,
      class = "samplyr_error_variance_singleton",
      effect = "unsupported",
      advice = advice,
      skip = function(t) identical(t$kind, "rs_poisson")
    ),
    wr_certain_single_findings(
      traits,
      facts,
      "samplyr_error_variance_singleton",
      "unsupported",
      advice
    )
  )
}

#' What the generalized replicates check for a two-phase sample
#'
#' A second phase within the final pools of phase 1 is exported as one
#' phase, as the other types read it, so only the phase-2 stage itself is
#' checked there. Otherwise phase 2 must be one stage of a method with a
#' two-phase form, drawn from the phase-1 rows, and phase 1 must be a sample
#' that the generalized replicates support. The exact form is projected when
#' a sample makes it indefinite, which only the sample shows. Phase 1 is an
#' executed sample, so its record determines whether its exact joint
#' probabilities are kept, and a second phase given as a sample determines
#' its own.
#' @noRd
genrep_twophase_findings <- function(
  key,
  design,
  traits,
  phase1,
  design1,
  stages1,
  df1,
  sample2 = NULL
) {
  traits1 <- stage_variance_traits(design1, stages1)
  common1 <- common_stage_findings(traits1, NULL)
  # Phase 1 uses the forms of a single phase, so its approximations apply.
  # The systematic note is given once for both phases below.
  out <- Filter(
    function(f) {
      f$effect %in%
        c("unsupported", "approximate") &&
        !identical(f$class, "samplyr_warning_systematic_variance")
    },
    genrep_findings(key, traits1, NULL, common1, list(), sample = phase1)
  )
  # The export rejects these before it builds the form of phase 1.
  dependent1 <- Filter(function(t) has_dependent_hits(t$draw, t$kind), traits1)
  if (length(dependent1) > 0L) {
    out <- c(
      list(finding(
        "unsupported",
        "samplyr_error_genrep_unsupported",
        paste0(
          dependent1[[1]]$name,
          " of the first phase is drawn with minimum replacement or",
          " balanced with replacement, for which no two-phase form is available"
        ),
        stage = dependent1[[1]]$stage
      )),
      out
    )
  }
  out <- lapply(out, function(f) {
    f$phase <- 1L
    f
  })
  final1 <- design1$stages[[stages1[length(stages1)]]]$clusters$vars
  upper1 <- lapply(stages1[-length(stages1)], function(i) {
    design1$stages[[i]]$clusters$vars
  })
  clusters2 <- if (length(traits) == 1L) {
    design$stages[[traits[[1]]$stage]]$clusters$vars
  }
  # The form has a phase-2 cluster of phase-1 elements only when it contains
  # complete final-stage pools, as an earlier-stage cluster or a stratum does.
  strata1 <- design1$stages[[stages1[length(stages1)]]]$strata$vars
  whole <- any(vapply(
    upper1,
    function(v) {
      !is_null(v) && all(clusters2 %in% v)
    },
    logical(1)
  )) ||
    (length(strata1) > 0L && all(clusters2 %in% strata1))
  # Strata nested in the clusters under other columns show in the rows.
  if (
    !whole &&
      length(strata1) > 0L &&
      !is_null(clusters2) &&
      !is_null(df1) &&
      all(c(strata1, clusters2) %in% names(df1))
  ) {
    whole <- nrow(unique(df1[c(strata1, clusters2)])) ==
      nrow(unique(df1[strata1]))
  }
  # A phase 1 that is a census at every stage has no variance term.
  census1 <- !is_null(df1) &&
    all(vapply(
      traits1,
      function(t) !identical(t$kind, "wr") && spec_stage_census(df1, t$stage),
      logical(1)
    ))
  coarser <- !is_null(clusters2) && is_null(final1) && !whole && !census1
  # A second-phase cluster of one first-phase element each is no coarser.
  cluster_vars2 <- c(design$stages[[traits[[1]]$stage]]$strata$vars, clusters2)
  if (coarser && !is_null(df1) && all(cluster_vars2 %in% names(df1))) {
    coarser <- anyDuplicated(group_ids(df1, cluster_vars2)) > 0L
  }
  unpaired <- if (!coarser) {
    units2 <- if (length(traits) == 1L && !is_null(clusters2)) {
      c(design$stages[[traits[[1]]$stage]]$strata$vars, clusters2)
    }
    twophase_unpaired_stage(design1, stages1, df1, units2)
  }
  if (!is_null(unpaired)) {
    out <- c(
      out,
      list(finding(
        "approximate",
        note = paste0(
          "Each unit of ",
          unpaired$name,
          " contains several second-phase units, so its first-phase term",
          " has the generalized pair form, where the pairs inside one unit",
          " have negative weights. The term is projected when it is",
          " indefinite, which increases the variance"
        ),
        stage = unpaired$stage,
        phase = 1L
      ))
    )
  }
  if (length(traits) != 1L) {
    # The export's rule for a second phase drawn in several stages.
    reason <- twophase_multistage_reason(design, traits)
    if (!is_null(reason)) {
      out <- c(
        out,
        list(finding(
          "unsupported",
          "samplyr_error_genrep_unsupported",
          reason,
          phase = 2L
        ))
      )
    }
  } else if (coarser) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_genrep_unsupported",
        "A second-phase cluster cuts across the pools of the first-phase units,
         and no two-phase form is available for it",
        stage = traits[[1]]$stage,
        phase = 2L
      ))
    )
  } else if (twophase_separate_family(traits[[1]]$draw)) {
    # Phase 2's own form, as in one phase, and its pairs read as independent.
    common2 <- common_stage_findings(traits, NULL)
    own <- Filter(
      function(f) {
        f$effect %in%
          c("unsupported", "approximate") &&
          !identical(f$class, "samplyr_warning_systematic_variance")
      },
      genrep_findings(key, traits, NULL, common2, list(), sample = sample2)
    )
    out <- c(
      out,
      lapply(own, function(f) {
        f$phase <- 2L
        f
      }),
      list(finding(
        "approximate",
        note = paste0(
          "In the first-phase term, the pairs of ",
          traits[[1]]$name,
          " of the second phase are treated as drawn independently"
        ),
        stage = traits[[1]]$stage,
        phase = 2L
      ))
    )
  } else if (
    is_null(variance_twophase_kind(traits[[1]]$draw, traits[[1]]$kind))
  ) {
    out <- c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_genrep_unsupported",
        paste0(
          "The second phase is drawn with ",
          traits[[1]]$method,
          ", for which no two-phase form is available"
        ),
        stage = traits[[1]]$stage,
        phase = 2L
      ))
    )
  }
  # Every phase 2 of the joint kind reads its pairs from the record.
  if (
    length(traits) == 1L &&
      identical(
        variance_twophase_kind(traits[[1]]$draw, traits[[1]]$kind),
        "joint"
      )
  ) {
    out <- c(
      out,
      lapply(
        genrep_joint_record_finding(traits[[1]], sample2, phase = 2L),
        function(f) {
          f$phase <- 2L
          f
        }
      )
    )
  }
  systematic <- c(
    lapply(Filter(function(t) t$systematic, traits1), function(t) 1L),
    lapply(Filter(function(t) t$systematic, traits), function(t) 2L)
  )
  if (length(systematic) > 0L) {
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_systematic_variance",
        "A systematic stage has no design-unbiased variance estimator, and
       its variance is approximated",
        phase = systematic[[1]]
      ))
    )
  }
  if (
    length(traits) == 1L &&
      traits[[1]]$method %in% c("pps_brewer", "pps_sps", "pps_pareto")
  ) {
    out <- c(
      out,
      list(finding(
        "approximate",
        note = "The joint probabilities of the second phase are the
                high-entropy approximation",
        phase = 2L
      ))
    )
  }
  # Once phase 2 is drawn, its strata determine the error of the SRSWOR form.
  n_single <- if (!is_null(sample2)) {
    tryCatch(twophase_srs_singletons(sample2), samplyr_error = function(e) NULL)
  }
  singleton2 <- if (is_null(n_single)) {
    finding(
      "risk",
      "samplyr_error_variance_singleton",
      "The export stops with an error on a second-phase stratum with one
       sampled unit"
    )
  } else if (n_single > 0L) {
    finding(
      "unsupported",
      "samplyr_error_variance_singleton",
      paste0(
        n_single,
        if (n_single > 1L) {
          " second-phase strata have"
        } else {
          " second-phase stratum has"
        },
        " one sampled unit not selected with certainty, whose variance",
        " cannot be estimated. Draw at least two units in each",
        " second-phase stratum"
      ),
      phase = 2L,
      determined_by = "frame"
    )
  }
  c(
    out,
    Filter(
      Negate(is.null),
      list(
        finding(
          "risk",
          "samplyr_warning_psd_projected",
          "A first-phase term in which the second phase is not sampled unit for
           unit, or one that compares no units, has the Horvitz-Thompson type
           form, which is projected to the nearest positive semidefinite form
           when it is indefinite on the sample. Projection increases the
           variance"
        ),
        singleton2,
        finding(
          "risk",
          "samplyr_error_variance_block_too_large",
          "The export stops with an error on a two-phase component larger than
           `max_block` that requires projection or a dense matrix"
        )
      )
    )
  )
}

## Two phases

#' A phase 1 of one first-stage unit
#'
#' The two-phase export stops with an error on a phase 1 with a single primary
#' unit in total, with or without strata, whether that unit was drawn or
#' selected with certainty. A phase 1 that could select no other unit is
#' exported as one phase and never reaches it. A second phase drawn within the
#' final-stage pools of phase 1 is exported as one phase (`twophase = FALSE`),
#' which passes survey a census of that unit as a certainty stratum, so only a
#' unit not selected with certainty is rejected there, by the certainty rule of
#' the export (`stage1_sure_rows()`), under which a single hit with replacement
#' is not certainty.
#' @noRd
phase1_one_unit_findings <- function(design1, stages1, df1, twophase = TRUE) {
  first <- design1$stages[[stages1[1]]]
  if (vctrs::vec_unique_count(primary_units(df1, first, stages1[1])) != 1L) {
    return(list())
  }
  # The export's rule: a draw with replacement is certain only when its
  # certainty is recorded, since a weight of one is an expected hit.
  whole <- nrow(df1) > 0L && all(stage1_sure_rows(df1, design1, stages1))
  if (whole && !twophase) {
    return(list())
  }
  note <- if (whole) {
    "Phase 1 has a single primary unit, selected with certainty, and survey's
     two-phase design requires at least two"
  } else {
    "Phase 1 has a single primary unit not recorded as selected with certainty,
     and its variance cannot be estimated"
  }
  list(finding(
    "unsupported",
    "samplyr_error_export_one_unit",
    note,
    stage = stages1[1],
    phase = 1L,
    determined_by = "frame"
  ))
}

#' A phase-1 stratum of one unit, which the full two-phase export rejects
#'
#' The rows of the report describe the default export, the full two-phase
#' variance of survey, which cannot use a stratum of one unit not selected
#' with certainty. The approximate export warns instead.
#' @noRd
phase1_lonely_findings <- function(phase1, design1, stages1) {
  lonely <- phase1_lonely_strata(phase1, design1, stages1)
  if (!any(lonely > 0L)) {
    return(list())
  }
  stage_idx <- as.integer(names(lonely)[lonely > 0L][1L])
  list(finding(
    "unsupported",
    "samplyr_error_lonely_psu",
    "A phase-1 stratum has a single sampled unit not selected with certainty,
     and survey's full two-phase variance does not support it",
    stage = stage_idx,
    phase = 1L,
    determined_by = "frame"
  ))
}

#' A phase 2 that survey's two-phase design cannot build
#'
#' survey builds the phase-2 design, and the phase-1 design on the phase-2
#' rows, and rejects either with a single primary unit in total, with or
#' without strata. A realized phase 2 determines both. Before it is drawn, a
#' phase 2 of one unit is rejected, and one that a single phase-1 unit can
#' contain is a risk. A phase 2 of random size has no size to compare.
#' @noRd
phase2_one_unit_findings <- function(
  design,
  design1,
  stages1,
  df1,
  traits,
  phase1,
  sample2 = NULL
) {
  first1 <- design1$stages[[stages1[1]]]
  first2 <- design$stages[[1]]
  note2 <- "Phase 2 has a single primary unit, and survey's two-phase design
            requires at least two"
  note_rows <- "survey's two-phase design requires the rows of phase 2 to be in
                at least two phase-1 primary units"
  refused <- function(note, determined_by) {
    list(finding(
      "unsupported",
      "samplyr_error_export_one_unit",
      note,
      stage = 1L,
      phase = 2L,
      determined_by = determined_by
    ))
  }
  if (!is_null(sample2)) {
    df2 <- as.data.frame(sample2)
    if (vctrs::vec_unique_count(primary_units(df2, first2, 1L)) == 1L) {
      return(refused(note2, "frame"))
    }
    if (vctrs::vec_unique_count(primary_units(df2, first1, stages1[1])) == 1L) {
      return(refused(note_rows, "frame"))
    }
    return(list())
  }
  fact <- stage_fact(twophase_phase2_facts(design, traits, phase1), 1L)
  if (is_null(fact) || !isTRUE(fact$fixed)) {
    return(list())
  }
  # A stratum smaller than its sample size is selected in full.
  pools <- fact$record$pools
  takes <- pmin(pools$n_target, pools$N)
  if (sum(takes) == 1) {
    by_design <- length(first2$strata$vars) == 0L &&
      is_null(first2$draw_spec$frac)
    return(refused(note2, if (by_design) "design" else "frame"))
  }
  units1 <- primary_units(df1, first1, stages1[1])
  pool <- group_ids(df1, first2$strata$vars)
  if (
    one_unit_can_contain(units1, primary_units(df1, first2, 1L), pool, takes)
  ) {
    return(list(finding(
      "risk",
      "samplyr_error_export_one_unit",
      paste0(note_rows, ", and the rows of this draw can all fall in one")
    )))
  }
  list()
}

#' The primary unit of each row, one table row per unit and stratum
#'
#' Hit numbers restart in each stratum, so the stratum is part of the unit.
#' @noRd
primary_units <- function(df, stage, k) {
  data.frame(
    stratum = group_ids(df, stage$strata$vars),
    unit = spec_stage_unit(df, stage, k)$id
  )
}

#' Can a phase 2 be drawn entirely within one of several phase-1 units?
#'
#' It can when a phase-1 unit has at least the sample size of every phase-2
#' stratum among its own phase-2 units.
#' @param units1,units2 The unit of each phase-1 row in phases 1 and 2, from
#'   `primary_units()`.
#' @param pool The phase-2 stratum of each row, from 1 to `length(takes)`.
#' @param takes The sample size of each phase-2 stratum.
#' @noRd
one_unit_can_contain <- function(units1, units2, pool, takes) {
  units1 <- vctrs::vec_group_id(units1)
  if (vctrs::vec_unique_count(units1) == 1L) {
    return(FALSE)
  }
  first <- vctrs::vec_unique_loc(data.frame(units1, units2))
  held <- table(units1[first], factor(pool[first], levels = seq_along(takes)))
  any(apply(held, 1L, function(n) all(n >= takes)))
}

#' @noRd
twophase_estimator_rows <- function(design, traits, phase1, sample2 = NULL) {
  design1 <- get_design(phase1)
  stages1 <- get_stages_executed(phase1)
  df1 <- as.data.frame(phase1)
  lapply(estimator_catalog(), function(entry) {
    if (!is_null(sample_prev_phase(phase1))) {
      return(estimator_row(
        entry,
        list(finding(
          "unsupported",
          "samplyr_error_survey_multiphase_unsupported",
          "The phase-1 sample is itself a later phase, and survey supports at
           most two phases",
          determined_by = "frame"
        ))
      ))
    }
    switch(
      entry$key,
      linearization = estimator_row(
        entry,
        c(
          twophase_linearization_findings(
            design,
            traits,
            phase1,
            design1,
            stages1,
            df1,
            sample2 = sample2
          ),
          phase1_one_unit_findings(design1, stages1, df1),
          phase1_lonely_findings(phase1, design1, stages1),
          phase2_one_unit_findings(
            design,
            design1,
            stages1,
            df1,
            traits,
            phase1,
            sample2
          ),
          twophase_phase2_lonely_findings(sample2, design, traits, phase1)
        )
      ),
      joint = estimator_row(
        entry,
        list(),
        not_applicable = paste(
          "A two-phase export does not accept `pps`. `as_svydesign()` gives the",
          "phase-2 joint probabilities where they are available, see Taylor",
          "linearization"
        )
      ),
      random_groups = estimator_row(
        entry,
        c(
          random_groups_prn_findings(traits),
          random_groups_phase1_findings(phase1)
        )
      ),
      gen_boot = ,
      fay_gen_rep = estimator_row(
        entry,
        genrep_twophase_findings(
          entry$key,
          design,
          traits,
          phase1,
          design1,
          stages1,
          df1,
          sample2 = sample2
        )
      ),
      rwyb = estimator_row(
        entry,
        rwyb_twophase_findings(design, traits, phase1, design1, stages1, df1)
      ),
      estimator_row(
        entry,
        list(finding(
          "unsupported",
          "samplyr_error_svrep_twophase_unsupported",
          "No replicate export exists for a two-phase sample",
          determined_by = "design"
        ))
      )
    )
  })
}

#' What RWYB checks for a two-phase sample
#'
#' Phase 1 as a single-phase RWYB, then a second phase of one Bernoulli,
#' Poisson or SRSWOR stage whose units do not contain complete phase-1
#' units. The part of the variance assigned to an SRSWOR phase 2 is
#' positive semidefinite on most samples, which only the sample shows.
#' @noRd
rwyb_twophase_findings <- function(
  design,
  traits,
  phase1,
  design1,
  stages1,
  df1
) {
  traits1 <- stage_variance_traits(design1, stages1)
  facts1 <- sample_variance_facts(phase1, design1, traits1)
  common1 <- common_stage_findings(traits1, facts1)
  # The part of the second phase is read from the two-phase form, whose
  # phase-1 form rejects what the generalized replicates reject there. It
  # has Brewer's approximation, as the RWYB factors, so it reads no joint
  # probabilities.
  form1 <- Filter(
    function(f) identical(f$effect, "unsupported"),
    genrep_findings(
      "gen_boot",
      traits1,
      NULL,
      common_stage_findings(traits1, NULL),
      list(),
      sample = phase1,
      pps_joint = FALSE
    )
  )
  out <- lapply(
    c(rwyb_findings(traits1, facts1, common1), form1),
    function(f) {
      f$phase <- 1L
      f
    }
  )
  refuse <- function(why, stage = NA_integer_) {
    c(
      out,
      list(finding(
        "unsupported",
        "samplyr_error_svrep_twophase_unsupported",
        why,
        stage = stage,
        phase = 2L
      ))
    )
  }
  if (length(traits) != 1L) {
    return(refuse("RWYB requires a second phase of one stage"))
  }
  t <- traits[[1]]
  kind2 <- variance_twophase_kind(t$draw, t$kind) %||% ""
  if (!kind2 %in% c("poisson", "srswor")) {
    return(refuse(
      paste0(
        "The second phase is drawn with ",
        t$method,
        ", and RWYB requires a Bernoulli, Poisson or SRSWOR second phase"
      ),
      stage = t$stage
    ))
  }
  units2 <- if (t$clustered) {
    c(
      design$stages[[t$stage]]$strata$vars,
      design$stages[[t$stage]]$clusters$vars
    )
  }
  if (!is_null(twophase_unpaired_stage(design1, stages1, df1, units2))) {
    return(refuse(
      "Each unit of a first-phase stage contains several second-phase units, so
       the part of the variance left to the second phase is not positive
       semidefinite",
      stage = t$stage
    ))
  }
  if (twophase_holds_whole_units(design, t$stage, design1, stages1, df1)) {
    return(refuse(
      "A second-phase unit contains whole first-phase units, and the RWYB
       construction does not support them",
      stage = t$stage
    ))
  }
  c(
    out,
    if (t$systematic) {
      list(finding(
        "approximate",
        "samplyr_warning_systematic_variance",
        "A systematic stage has no design-unbiased variance estimator, and
       its variance is approximated",
        stage = t$stage,
        phase = 2L
      ))
    },
    if (!identical(kind2, "poisson")) {
      list(finding(
        "risk",
        "samplyr_error_svrep_twophase_unsupported",
        "The part of the variance left to the second phase must be positive
       semidefinite on the sample"
      ))
    }
  )
}

#' Whether a second-phase unit contains several units of a first-phase
#' stage, read on the phase-1 rows
#' @noRd
twophase_holds_whole_units <- function(design, stage2, design1, stages1, df1) {
  stage <- design$stages[[stage2]]
  if (is_null(stage$clusters)) {
    return(FALSE)
  }
  vars2 <- c(stage$strata$vars, stage$clusters$vars)
  if (!all(vars2 %in% names(df1))) {
    return(FALSE)
  }
  spec <- tryCatch(
    export_stage_spec(df1, design1, stages1),
    error = null_unless_internal
  )
  if (is_null(spec)) {
    return(FALSE)
  }
  unit2 <- group_ids(df1, vars2)
  any(vapply(
    spec$stage,
    function(entry) {
      keep <- !is.na(entry$unit$id)
      pairs <- unique(data.frame(k = unit2[keep], j = entry$unit$id[keep]))
      anyDuplicated(pairs$k) > 0L
    },
    logical(1)
  ))
}

#' Random groups require replicates, which no stage on permanent random
#' numbers can have
#' @noRd
random_groups_prn_findings <- function(traits) {
  on_prn <- Filter(function(t) !is_null(t$draw$prn), traits)
  if (length(on_prn) == 0L) {
    return(list())
  }
  list(finding(
    "unsupported",
    "samplyr_error_random_groups_input",
    "With permanent random numbers, the same units are selected in every
     replicate, so `reps` cannot be used in `execute()` and the sample has no
     replicates",
    stage = on_prn[[1]]$stage
  ))
}

#' Random groups of a later phase require phase 1 replicated with it
#' @noRd
random_groups_phase1_findings <- function(phase1) {
  if (
    has_multiple_replicates(phase1) &&
      isTRUE(attr(phase1, "metadata")$replicates_complete)
  ) {
    return(list())
  }
  list(finding(
    "unsupported",
    "samplyr_error_random_groups_shared",
    "Replicates drawn from one realized phase 1 have the same phase-1
     selection, so random groups would omit the phase-1 variance",
    determined_by = "frame"
  ))
}

#' Every export that reads the phase-1 rows rejects a modified phase 1
#'
#' Random groups read only the replicate totals, which remain estimable
#' under a modification applied to each replicate.
#' @noRd
modified_phase1_estimator_rows <- function(phase1) {
  lapply(estimator_catalog(), function(entry) {
    estimator_row(
      entry,
      if (identical(entry$key, "random_groups")) {
        random_groups_phase1_findings(phase1)
      } else {
        list(finding(
          "unsupported",
          "samplyr_error_modified_sample",
          "The phase-1 sample was modified after execution, and every export
           that treats its rows as the whole first phase stops with an error",
          phase = 1L,
          determined_by = "frame"
        ))
      }
    )
  })
}

#' The two-phase linearization, in the order of the checks of the export
#' @noRd
twophase_linearization_findings <- function(
  design,
  traits,
  phase1,
  design1,
  stages1,
  df1,
  sample2 = NULL
) {
  prev <- list(design = design1, stages = stages1, sample = phase1)
  traits1 <- stage_variance_traits(design1, stages1)
  out <- list()
  systematic1 <- systematic_approximated_stages(
    design1,
    stages1,
    report_export_rows(phase1),
    phase = 1L,
    sample = phase1
  )
  for (s in systematic1) {
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_systematic_variance",
        paste0(
          "A systematic ",
          s$name,
          " of phase 1 has its variance",
          " approximated"
        ),
        stage = s$stage,
        phase = 1L,
        determined_by = "frame"
      ))
    )
  }
  # A minimum-replacement phase 1 is read with replacement, as one phase is.
  # Other phase-1 methods with such a note are rejected below.
  pmr1 <- Filter(function(t) is_dependent_hit_draw(t$draw), traits1)
  for (f in brewer_findings(
    pmr1,
    certain = phase_wr_stages_certain(phase1, design1, stages1)
  )) {
    f$phase <- 1L
    out <- c(out, list(f))
  }
  facts2 <- twophase_phase2_facts(design, traits, phase1)
  for (t in Filter(function(t) t$systematic, traits)) {
    if (fact_takes_one_per_pool(stage_fact(facts2, t$stage))) {
      next
    }
    out <- c(
      out,
      list(finding(
        "approximate",
        "samplyr_warning_systematic_variance",
        paste0(
          "A systematic ",
          t$name,
          " of phase 2 has its variance",
          " approximated"
        ),
        stage = t$stage,
        phase = 2L
      ))
    )
  }
  refused <- twophase_phase1_problem(prev)
  if (!is_null(refused)) {
    return(c(out, list(problem_finding(refused))))
  }
  # A phase-1 primary unit with no rows is a zero row of phase 1, which
  # the export names under that stage's `on_empty = "warn"`.
  vanished <- export_empty_records(phase1, design1, stages1, vanished = TRUE)
  if (
    any(vapply(
      vanished,
      function(r) {
        identical(design1$stages[[r$stage]]$draw_spec$on_empty, "warn")
      },
      logical(1)
    ))
  ) {
    out <- c(
      out,
      list(finding(
        "risk",
        "samplyr_warning_export_empty_parent",
        "A selected phase-1 primary unit has no rows and is exported as a zero
         row, so estimates require `na.rm = TRUE`",
        phase = 1L
      ))
    )
  }
  refused <- twophase_poisson_problem(
    design1,
    stages1,
    design,
    vapply(traits, `[[`, integer(1), "stage")
  )
  if (!is_null(refused)) {
    return(c(out, list(problem_finding(refused))))
  }
  bridge <- twophase_bridge_finding(
    design,
    traits,
    design1,
    stages1,
    phase1,
    sample2 = sample2
  )
  if (identical(bridge$effect, "unsupported")) {
    return(c(out, list(bridge)))
  }
  if (!is_null(bridge)) {
    out <- c(out, list(bridge))
  }
  midstage <- Filter(function(t) t$midstage_element, c(traits1, traits))
  if (length(midstage) > 0) {
    return(c(
      out,
      list(problem_finding(midstage_element_problem(midstage[[1]]$stage)))
    ))
  }
  multirow <- twophase_phase2_multirow(
    phase1,
    design,
    vapply(traits, `[[`, integer(1), "stage")
  )
  refused <- twophase_phase2_problem(traits, multirow)
  if (!is_null(refused)) {
    return(c(out, list(problem_finding(refused))))
  }
  joint <- twophase_joint_route(traits)
  # In the order of the export: this error before the stage probabilities.
  spec1 <- export_stage_spec(df1, design1, stages1, phase = 1L)
  df1_carried <- with_phase_draw_columns(df1, phase1)
  refused <- twophase_wr_subsample_problem(
    df1_carried,
    spec1,
    design1,
    stages1,
    design,
    traits[[1]]$stage,
    complete = sample_realization_status(phase1)$ok
  )
  if (!is_null(refused)) {
    return(c(out, list(problem_finding(refused))))
  }
  probs <- twophase_stage_probs_finding(
    traits,
    design1,
    stages1,
    df1,
    joint,
    phase1
  )
  if (!is_null(probs)) {
    return(c(out, list(probs)))
  }
  approximate <- twophase_across_units_problem(
    df1_carried,
    spec1,
    design,
    traits[[1]]$stage,
    design1,
    stages1
  )
  if (!is_null(approximate)) {
    out <- c(out, list(problem_finding(approximate)))
  }
  if (
    isTRUE(joint) &&
      !traits[[1]]$method %in% c("pps_sampford", "pps_cps")
  ) {
    out <- c(
      out,
      list(finding(
        "approximate",
        note = paste0(
          "The phase-2 joint probabilities of ",
          traits[[1]]$method,
          " are the high-entropy approximation"
        ),
        stage = traits[[1]]$stage,
        phase = 2L
      ))
    )
  }
  if (length(vanished) > 0L) {
    out <- c(out, twophase_empty_unit_findings(sample2))
  }
  out
}

#' survey's two-phase design and a phase-1 zero row
#'
#' What survey cannot build around the zero row of an empty unit depends on
#' where the phase-2 rows fall, so before phase 2 is drawn it is a risk.
#' Once it is drawn, the arguments survey would receive are built as the
#' export builds them, without calling survey, and the check of the export
#' determines the finding, so the two agree.
#' @noRd
twophase_empty_unit_findings <- function(sample2) {
  class <- "samplyr_error_twophase_empty_unit"
  if (is_null(sample2)) {
    return(list(finding(
      "risk",
      class,
      "A selected phase-1 primary unit has no rows, and survey's two-phase
       design cannot represent its zero row when phase 2 is in one other
       primary unit, when phase 2 contains every unit that could be selected
       and joint probabilities are given, or when the zero row is alone in a
       phase-2 stratum",
      phase = 1L
    )))
  }
  prepared <- twophase_sample_args(sample2)
  if (is_null(prepared)) {
    return(list())
  }
  restated <- survey_twophase_args(prepared$args)
  refused <- tryCatch(
    check_twophase_zero_rows(restated$args, restated$subset),
    samplyr_error_twophase_empty_unit = function(e) e
  )
  if (!inherits(refused, class)) {
    return(list())
  }
  list(finding(
    "unsupported",
    class,
    "survey's two-phase design cannot represent the zero row of the empty
     phase-1 unit with the rows selected in phase 2",
    phase = 1L,
    determined_by = "frame"
  ))
}

#' The arguments the two-phase export builds for a drawn phase 2
#'
#' Built as the export builds them, without calling survey. `NULL` when the
#' export rejects the sample, since that error has a separate finding.
#' @noRd
twophase_sample_args <- function(sample2) {
  design2 <- get_design(sample2)
  stages2 <- get_stages_executed(sample2)
  tryCatch(
    suppressMessages(suppressWarnings(twophase_svydesign_args(
      export_rows(sample2, design2, stages2, notify = FALSE),
      design2,
      stages2,
      sample_prev_phase(sample2),
      method = NULL,
      dots = list()
    ))),
    samplyr_error = null_unless_internal
  )
}

#' Phase-2 strata of one unit drawn from several
#'
#' Determined as in the export: the joint-probability route applies
#' `survey.lonely.psu` and stops with an error under `"fail"`, and the
#' other route warns.
#' Before phase 2 is drawn, read from its design resolved on the phase-1
#' rows.
#' @noRd
twophase_phase2_lonely_findings <- function(sample2, design, traits, phase1) {
  joint <- isTRUE(traits[[1]]$unequal)
  if (
    joint &&
      getOption("survey.lonely.psu", "fail") %in%
        c("adjust", "certainty", "remove")
  ) {
    return(list())
  }
  class <- if (joint) {
    "samplyr_error_lonely_psu"
  } else {
    "samplyr_warning_lonely_psu"
  }
  effect <- if (joint) "unsupported" else "approximate"
  note <- if (joint) {
    "A phase-2 stratum has a single unit not selected with certainty, and the
     Sen-Yates-Grundy form has no pair to compare there. Set
     `options(survey.lonely.psu = \"adjust\")`, or draw at least two units in
     each phase-2 stratum"
  } else {
    "A phase-2 stratum has a single unit selected from several, and survey's
     two-phase variance has no pair to compare there, so the variance is too
     large for an outcome of constant sign. Draw at least two units in each
     phase-2 stratum"
  }
  if (is_null(sample2)) {
    facts2 <- twophase_phase2_facts(design, traits, phase1)
    if (is_null(facts2)) {
      return(list(finding("risk", class, note, phase = 2L)))
    }
    found <- singleton_findings(
      traits[1],
      facts2,
      class = class,
      effect = effect,
      advice = "Draw at least two units in each phase-2 stratum"
    )
    return(lapply(found, function(f) {
      f$phase <- 2L
      f
    }))
  }
  prepared <- twophase_sample_args(sample2)
  if (is_null(prepared)) {
    return(list())
  }
  lonely2 <- twophase_phase2_lonely(
    prepared$spec2,
    prepared$design2,
    prepared$row2
  )
  if (length(lonely2) == 0L) {
    return(list())
  }
  list(finding(
    effect,
    class,
    note,
    stage = 1L,
    phase = 2L,
    determined_by = "frame"
  ))
}

#' Can phase 2 be joined back to phase 1?
#'
#' A phase drawn from the phase-1 sample alone has the position of each
#' phase-1 row and always joins. A design is assessed as drawn that way. A
#' phase-2 sample whose rows lack the positions, because a later stage drew
#' from a separate register, joins on the compound identifier that
#' [validate_frame()] checks: every identifier declared by either phase
#' that the phase-1 sample contains. The export requires unique keys only
#' among the phase-1 rows that phase 2 reaches, so a repeated key, such as a
#' unit hit twice by a multi-hit phase 1, stops the export only when phase 2
#' draws it. That is a risk of the phase-2 draw, and an error only when
#' phase 2 selects every phase-1 row.
#' @noRd
twophase_bridge_finding <- function(
  design,
  traits,
  design1,
  stages1,
  phase1,
  sample2 = NULL
) {
  if (
    is_null(sample2) ||
      phase_rows_linked(
        as.data.frame(sample2),
        phase_row_column(phase1),
        nrow(phase1)
      )
  ) {
    return(NULL)
  }
  phase1_ids <- survey_key_vars(design1, stages1, phase1)
  phase2_ids <- unlist(lapply(design$stages, function(s) s$clusters$vars))
  bridge <- intersect(unique(c(phase1_ids, phase2_ids)), names(phase1))
  if (length(bridge) == 0) {
    return(finding(
      "unsupported",
      "samplyr_error_twophase_bridge",
      "Neither phase declares a unit identifier that is a column of the phase-1
       sample, so the phases cannot be joined",
      determined_by = "frame"
    ))
  }
  keys1 <- as.data.frame(phase1)[, bridge, drop = FALSE]
  keys1 <- keys1[stats::complete.cases(keys1), , drop = FALSE]
  if (anyDuplicated(keys1) == 0) {
    return(NULL)
  }
  if (twophase_takes_all_rows(design, traits, phase1)) {
    return(finding(
      "unsupported",
      "samplyr_error_twophase_bridge",
      "The phase identifiers do not identify phase-1 rows uniquely, and every
       phase-1 row is selected in phase 2",
      determined_by = "frame"
    ))
  }
  finding(
    "risk",
    "samplyr_error_twophase_bridge",
    "Phase 2 can select a phase-1 row whose identifiers repeat, such as a unit
     with more than one hit, and the export cannot join such rows"
  )
}

#' Does phase 2 select every phase-1 row?
#'
#' Read from the phase-2 design resolved against the phase-1 rows, as
#' [frame_summary()] does. A design that cannot be resolved there counts as
#' not selecting every row.
#' @noRd
twophase_takes_all_rows <- function(design, traits, phase1) {
  facts <- twophase_phase2_facts(design, traits, phase1)
  !is_null(facts) &&
    all(vapply(
      seq_along(design$stages),
      function(i) {
        isTRUE(stage_fact(facts, i)$census)
      },
      logical(1)
    ))
}

#' The phase-2 frame facts, read from the phase-1 rows
#' @noRd
twophase_phase2_facts <- function(design, traits, phase1) {
  tryCatch(
    frame_variance_facts(design, phase1, traits),
    samplyr_error = null_unless_internal
  )
}

#' The full two-phase covariance requires a probability for each stage
#' @noRd
twophase_stage_probs_finding <- function(
  traits,
  design1,
  stages1,
  df1,
  joint,
  phase1
) {
  spec1 <- export_stage_spec(df1, design1, stages1, phase = 1L)
  ids1 <- spec_survey_ids(
    spec1,
    df1,
    synthesize_unclustered = TRUE,
    prefix = "p1_"
  )
  fpc1 <- survey_fpc_info(ids1$df, design1, stages1, ids1$stage_indices)
  covered1 <- spec_fpc_states_probabilities(
    spec1,
    ids1$stage_indices,
    fpc1$scale,
    phase_wr_stages_certain(phase1, design1, stages1)
  )
  # As the export, every stage of a phase 2 of several stages has its ids.
  ids2 <- if (length(traits) > 1L) {
    traits
  } else {
    Filter(function(t) t$clustered || is_multi_hit_method(t$draw), traits)
  }
  n_ids <- max(length(ids1$id_vars), length(ids2))
  covered2 <- length(ids2) == length(traits) || length(traits) == 1L
  if (covered2) {
    count_scale <- !any(vapply(
      traits,
      function(t) {
        t$kind %in%
          c("pps_wor") ||
          (identical(t$kind, "rs_poisson") && identical(t$stage, 1L))
      },
      logical(1)
    ))
    covered2 <- all(vapply(
      traits,
      function(t) {
        !(identical(t$kind, "wr") && count_scale)
      },
      logical(1)
    ))
  }
  failed <- if (isTRUE(joint)) {
    length(ids1$id_vars) > 1 && !covered1
  } else {
    n_ids > 1 && !(covered1 && covered2)
  }
  if (!failed) {
    return(NULL)
  }
  problem_finding(twophase_stage_probs_problem(n_ids))
}
