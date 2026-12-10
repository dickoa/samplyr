#' Which variance estimators a design supports
#'
#' Reports, before anything is drawn, how each variance estimator the export
#' functions offer would treat a sample of this design: supported, supported
#' only approximately, or refused, with the condition class the export would
#' raise. Most of the answer is fixed by the design, some by the frame, and a
#' few conditions can only be settled by the sample itself. The report keeps
#' those apart, so a refusal can be designed around before fieldwork rather
#' than discovered at export.
#'
#' @details
#' Each row is one estimator and the call that requests it:
#'
#' - Taylor linearization, [as_svydesign()].
#' - Linearization with joint inclusion probabilities, [as_svydesign()] with
#'   a matrix from [joint_expectation()] passed as `pps`.
#' - The replicate types of [as_svrepdesign()]: the jackknife (`"JK1"`,
#'   `"JKn"`), balanced repeated replication (`"BRR"`, `"Fay"`), the bootstrap
#'   (`"bootstrap"`), the rescaled bootstrap (`"subbootstrap"`), the
#'   multistage rescaled bootstrap (`"mrbbootstrap"`), the
#'   Rao-Wu-Yue-Beaumont bootstrap (`"rwyb"`), random groups
#'   (`"random_groups"`), the generalized bootstrap (`"gen_boot"`) and
#'   Fay's generalized replication (`"fay_gen_rep"`).
#'
#' `status` is `"supported"` when the export carries the design with no
#' approximation of its own, `"approximate"` when it knowingly approximates
#' part of it (Brewer's approximation for a PPS stage, a systematic stage,
#' a first stage treated as drawn with replacement, a first-stage correction
#' that also scales the later stages' variance, stage 2 treated as drawn
#' with replacement inside a PSU taken with certainty), `"refused"` when the
#' export stops, and `"not applicable"` for the joint-probability route when
#' stage 1 has no unequal probabilities to supply. `decided_by` says what
#' settles it: `"design"` for the methods and the stage and phase structure,
#' `"frame"` for what the frame fixes before any draw, such as a stratum
#' that takes one unit or a stage that takes every unit, and `"sample"` for
#' what an executed sample given as `x` holds. `class` and `note`
#' give the condition the export raises and why: for a refusal, the one the
#' export meets first, and for an approximation, every one that applies.
#' `phase` and `stage` locate the first of them.
#'
#' `sample_risk` lists what only the realized sample decides and what it
#' would do to the estimator: a stratum left with one sampled unit at a
#' random-size or later stage, a selected unit with nothing below it,
#' which is exported as a zero row, or, where a later stage of phase 2
#' drew from a register of its own, a phase-2 row whose phase-1 identifier
#' repeats, such as a unit hit twice, which refuses the join. What the frame
#' shows about the risk is part of the text, such as how many candidate
#' units have nothing below them.
#'
#' For a design without `frame`, the frame checks are not run, and no row
#' is decided by `"frame"`. A stratum
#' that may take one unit, the pairing BRR needs, several rows per cluster
#' and candidate units with nothing below them are then listed in
#' `sample_risk`, and a stage that takes every unit is recognized only when
#' its draw says so with `frac = 1`, since a size `n` needs the frame to show
#' it. With a frame the design is resolved against it as [frame_summary()]
#' does, without drawing and without using random numbers.
#'
#' A `tbl_sample` passed as `x` without `frame` is read for what it drew.
#' Its record of the frame gives the size and take of each stratum it drew
#' from and the units it took with certainty, read with its declared
#' variance strata, so a stratum of one, the pairing BRR needs and a stage
#' that took every unit are settled with `decided_by` `"sample"`. They stay
#' in `sample_risk` for a sample executed with `frame_digest = "none"`, at a
#' stage drawn with a random size, and at a stage whose units taken with
#' certainty the record does not give. A sample with no rows is refused in
#' every row. A stage whose exact form needs the joint probabilities
#' (`pps_cps`, `pps_sampford`) is supported under the generalized types when
#' the record of its phase keeps every unit's chance, as
#' `frame_digest = "full"` does at every stage and `"summary"` at a stage
#' drawn on clusters, and refused otherwise. For a design, the need is
#' listed in `sample_risk`. A sample executed through some of its stages
#' is reported for those stages, as its exports read them, with or without
#' `frame`. The report of its design covers every stage.
#'
#' To assess a second phase, give the phase-1 sample as `frame`: the report
#' then covers the two-phase export. A `tbl_sample` that is itself a later
#' phase is read with its earlier phase. A first phase is always an executed
#' sample, so its record decides the need for joint probabilities whether
#' `x` is a sample or a design. The other facts of a later phase are read as
#' for a design.
#' Materialized occasions and shared-weight samples are refused, as `x` or as
#' `frame`, and so is a design with a reserve, or its sample. Their exports
#' follow rules of their own, so the report of the design they come from
#' does not describe them. A sample with units recorded as not fielded is
#' reported for its export by ultimate clusters ([units_not_fielded]).
#'
#' The report reads the same rules the exports apply, and a test compares it
#' with the conditions the exports actually raise on executed samples. It
#' does not certify an estimator's accuracy beyond that, and
#' [variance_estimation] describes each approximation.
#'
#' @param x A `sampling_design`, or a `tbl_sample` standing for its design.
#' @param frame Optional. The frame the design will be executed on, as
#'   [execute()] takes it: a data frame, or a list of stage registers. A
#'   single data frame may cover only the first stages, and the report then
#'   reads the frame for those. A list of registers needs every column
#'   [execute()] would read. A `tbl_sample` is the phase-1 sample of a
#'   second phase.
#'
#' @return A tibble with one row per estimator and the columns `estimator`,
#'   `call`, `status`, `decided_by`, `phase`, `stage`, `class`, `note` and
#'   `sample_risk`.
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
#' # From the design alone
#' variance_estimators(design)[c("estimator", "status", "class")]
#'
#' # Against the frame, which settles the checks the frame decides
#' estimators <- variance_estimators(design, bfa_eas)
#' estimators[estimators$status == "refused", c("estimator", "class")]
#'
#' # A second phase, assessed against its phase-1 sample
#' phase1 <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 7)
#' phase2 <- sampling_design() |> draw(n = 60, method = "pps_sampford",
#'                                      mos = households)
#' variance_estimators(phase2, phase1)[c("estimator", "status", "note")]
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
#' Methods*, American Statistical Association.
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
    # The exports of a partial sample read the stages it has drawn.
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
  # One register per stage of the design gives the drawn stages theirs.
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

  # A realized sample shows which stages took every unit with certainty.
  # A frame, when given, decides instead, as for every other fact.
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
    # Exported as phase 1's design with a smaller final take. Its rows are
    # phase 2's frame, read as execute() reads them, so they show a census.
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
    # Phase 1 is realized, so its own draw says whether stage 1 holds one
    # unit drawn from several.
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
    # Exported as a one-phase sample of the units a fixed phase 1 holds.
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
  # Both exports refuse the route before an empty sample.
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
    decided_by = if (is_tbl_sample(x)) "sample" else "design"
  )
  if (from_sample && !is_null(facts)) {
    rows <- lapply(rows, function(row) {
      if (identical(row$decided_by, "frame")) {
        row$decided_by <- "sample"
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
  # A stack of replicates is refused before any export reads its record.
  if (is_tbl_sample(x)) {
    rows <- lapply(rows, replicated_sample_row, sample = x)
  }
  tibble::tibble(
    estimator = vapply(rows, `[[`, "", "estimator"),
    call = vapply(rows, `[[`, "", "call"),
    status = vapply(rows, `[[`, "", "status"),
    decided_by = vapply(rows, `[[`, "", "decided_by"),
    phase = vapply(rows, `[[`, 1L, "phase"),
    stage = vapply(rows, `[[`, 1L, "stage"),
    class = vapply(rows, `[[`, "", "class"),
    note = vapply(rows, `[[`, "", "note"),
    sample_risk = vapply(rows, `[[`, "", "sample_risk")
  )
}

#' Refuse a sample whose export the report does not describe
#'
#' An occasion exports by ultimate clusters, which refuse `"mrbbootstrap"`,
#' and it refuses `"rwyb"`. A shared-weight sample exports by replicating
#' its source design. The report reads the design's rules, which neither
#' follows. Every export refuses a record of empty units without rows.
#' @noRd
refuse_unassessed_sample <- function(s, call = caller_env()) {
  check_empty_parent_rows(s, call = call)
  if (!is_null(sample_occasion(s))) {
    abort_samplyr(
      c(
        "{.fn variance_estimators} does not assess a materialized occasion.",
        "i" = "An occasion's export follows rules of its own: ultimate clusters
               by default, which {.val mrbbootstrap} refuses, and no
               {.val rwyb} replicates.",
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
        "i" = "Its export replicates the source design and shares the
               weights inside every replicate, so the source design's report
               does not describe it.",
        "i" = "Use {.fn as_svrepdesign} on the shared sample."
      ),
      class = "samplyr_error_variance_estimators_input",
      call = call
    )
  }
  invisible(NULL)
}

#' Refuse a design that holds a reserve
#'
#' A settled reserve exports by ultimate clusters, whatever the stages
#' below, so the design's own rules do not describe its export.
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
      "i" = "A list is exported only once settled, by ultimate clusters, and
             {.val mrbbootstrap} and {.val rwyb} are refused.",
      "i" = "Settle it with {.code execute(sample, response_status = col)},
             then call {.fn as_svydesign} or {.fn as_svrepdesign} to see
             whether an estimator is supported."
    ),
    class = "samplyr_error_variance_estimators_input",
    call = call
  )
}

## What each stage is, from the design

#' Does a stage take every unit, by the frame or by the design?
#' @noRd
report_takes_every_unit <- function(trait, facts) {
  isTRUE(stage_fact(facts, trait$stage)$census) || isTRUE(trait$census)
}

## What the frame fixes before any draw

#' Pool sizes and takes of each stage, resolved against the frame
#'
#' `NULL` without a frame, or when the design cannot be resolved ex ante (a
#' stage below a with-replacement stage), in which case every frame check is
#' left to the sample. A frame of the first stages only, lacking the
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
  # A stage drawn with replacement leaves its children's pools uncounted,
  # since each hit is one, but the stages down to it are resolved.
  wr <- which(vapply(traits, function(t) identical(t$kind, "wr"), NA))
  if (is_null(digest) && length(wr) > 0L && wr[[1]] < length(traits)) {
    several <- !is.data.frame(frame) && length(frame) > 1L
    digest <- resolve(
      wr[[1]],
      if (several) frame[seq_len(wr[[1]])] else frame
    )
  }
  if (inherits(digest, "condition")) {
    # A list of stage registers covers every stage, so it falls back to no
    # shallower depth.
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

#' The stage-2 pools under the PSUs stage 1 takes with certainty
#'
#' Read from the stage-2 facts, or, below a stage 1 drawn with replacement,
#' whose children the resolution leaves uncounted, from the pools
#' `wr_certain_child_pools()` resolves for its certain PSUs.
#' @return `NULL` when neither is there. Otherwise a list of the pools'
#'   `takes` outside certainty, their count of `certain` units, `census`,
#'   `below` (whether a later stage
#'   samples inside their units), `one` (a single selected unit that is no
#'   singleton), `unknown` (a pool of one whose descendants are unsettled)
#'   and `fixed`.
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
        "joint_expectation(x)[[1]]), variance = \"YG\")"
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
#' `effect` is "refused", "approximate" or "risk". A refusal is listed in the
#' order the export would meet it, so the first one is the one it raises.
#' @noRd
finding <- function(
  effect,
  class = NA_character_,
  note,
  stage = NA_integer_,
  phase = NA_integer_,
  decided_by = "design"
) {
  note <- gsub("[[:space:]]+", " ", note)
  list(
    effect = effect,
    class = class,
    note = note,
    stage = as.integer(stage),
    phase = as.integer(phase),
    decided_by = decided_by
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
    decided_by = problem$decided_by
  )
}

#' Collapse the findings about one estimator into its row
#' @noRd
estimator_row <- function(entry, findings, not_applicable = NULL) {
  row <- list(
    estimator = entry$estimator,
    call = entry$call,
    status = "supported",
    decided_by = "design",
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
    row$status <- "not applicable"
    row$note <- not_applicable
    return(row)
  }
  refused <- Filter(function(f) identical(f$effect, "refused"), findings)
  approx <- Filter(function(f) identical(f$effect, "approximate"), findings)
  deciding <- if (length(refused) > 0) refused[1] else approx
  if (length(deciding) == 0) {
    return(row)
  }
  row$status <- if (length(refused) > 0) "refused" else "approximate"
  first <- deciding[[1]]
  decided <- vapply(deciding, `[[`, "", "decided_by")
  row$decided_by <- if ("sample" %in% decided) {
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
          random_size_one_unit_risk(traits, facts),
          linearization_findings(traits, facts),
          common$systematic,
          brewer_findings(traits, facts, common$certain),
          common$collapsed,
          common$risks,
          # survey's Poisson design reads no stratum's spread.
          if (!single_stage_poisson(traits)) lonely_findings(traits, facts)
        )
      ),
      joint = joint_estimator_row(entry, traits, facts, common),
      rwyb = estimator_row(
        entry,
        c(
          rwyb_findings(traits, facts, common),
          # RWYB refuses the stage of one unit with a class of its own.
          lapply(
            Filter(function(f) identical(f$effect, "refused"), one_unit),
            function(f) {
              finding(
                "refused",
                "samplyr_error_rwyb_singleton",
                "Stage 1 holds a single unit not recorded as
                          taken with certainty, which RWYB cannot resample",
                stage = f$stage,
                decided_by = "frame"
              )
            }
          )
        )
      ),
      random_groups = estimator_row(
        entry,
        c(
          random_groups_prn_findings(traits),
          random_size_one_unit_risk(traits, facts),
          list(finding(
            "risk",
            note = "Needs the whole design executed with `reps = R`, R >= 2,
            and estimates the variance of the estimate pooled over the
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
  # Stages whose every unit was taken with certainty, from the realized sample
  # or from the frame, add no variance for an approximation to get wrong.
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
              ", unless every pool takes one unit, which the frame shows"
            } else {
              paste0(
                ", unless the stage takes every unit or one unit per",
                " pool, which the frame shows"
              )
            }
          }
        ),
        stage = t$stage,
        # Without the frame's facts the design alone gives the verdict.
        decided_by = if (is_null(fact)) "design" else "frame"
      ))
    )
  }
  list(
    refusals = refusals,
    # The exports built on survey's design meet it; RWYB refuses the
    # stratum of one unit itself, first.
    one_unit = one_unit_findings(traits, facts),
    systematic = systematic,
    collapsed = collapsed_stage_findings(traits),
    risks = empty_unit_findings(traits, facts),
    certain = certain
  )
}

#' The note every export gives a stage read in collapsed variance strata
#'
#' One PSU per zone has no variance of its own, so the spread between the
#' PSUs of a group stands in for it. Under fixed counts the expected excess
#' is a nonnegative term between the zones (Wolter 2007, sec. 2.5).
#' @noRd
collapsed_stage_findings <- function(traits) {
  lapply(Filter(function(t) draws_one_per_zone(t$draw), traits), function(t) {
    finding(
      "approximate",
      note = paste0(
        "Each zone draws one PSU at ",
        t$name,
        ", so the spread between",
        " the PSUs of a variance group stands in for the variance within",
        " each zone, which adds a nonnegative term between the zones"
      ),
      stage = t$stage
    )
  })
}

#' A first stage of one unit not taken with certainty
#'
#' survey refuses a design with a single primary unit outside a stratum,
#' and the exports carry the refusal (`samplyr_error_export_one_unit`).
#' Its Poisson design refuses one unit within a stratum too, so a realized
#' random-size first stage is refused whatever its strata. A unit taken
#' with certainty, or a pool of one taken whole, is a census and exports.
#' Without the frame, a draw of one without strata is a risk, since the
#' frame shows whether the pool holds more.
#' @noRd
one_unit_findings <- function(traits, facts) {
  first <- traits[[1]]
  fact <- stage_fact(facts, first$stage)
  random_realized <- isTRUE(fact$realized) && !fact$fixed
  if (first$stratified && !random_realized) {
    return(list())
  }
  note <- "Stage 1 holds a single primary unit not recorded as taken with
    certainty, which has no variance estimate"
  if (random_realized) {
    if (fact$n_units == 1L && fact$n_certainty == 0) {
      return(list(finding(
        "refused",
        "samplyr_error_export_one_unit",
        "Stage 1 drew a single primary unit, which survey's design cannot
          take. `as_svrepdesign(type = \"fay_gen_rep\")` gives the variance
          of a random-size draw from one unit",
        stage = first$stage,
        decided_by = "sample"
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
        "refused",
        "samplyr_error_export_one_unit",
        note,
        stage = first$stage,
        decided_by = "frame"
      )))
    }
    return(list())
  }
  n <- first$draw$n
  if (is.numeric(n) && length(n) == 1L && n == 1 && is_null(first$draw$frac)) {
    return(list(finding(
      "risk",
      "samplyr_error_export_one_unit",
      paste0(note, ", unless the frame holds that one unit")
    )))
  }
  list()
}

#' A random-size first stage that can draw a single unit
#'
#' The exports refuse a realized first stage of one unit outside certainty,
#' whatever its strata. Before the draw that is a risk of the Taylor and
#' random groups rows, absent when the frame holds a unit taken with
#' certainty, which every draw takes.
#' @noRd
random_size_one_unit_risk <- function(traits, facts) {
  first <- traits[[1]]
  fact <- stage_fact(facts, first$stage)
  if (!isTRUE(first$random_size) || isTRUE(fact$realized)) {
    return(list())
  }
  if (isTRUE(fact$any_certain)) {
    return(list())
  }
  list(finding(
    "risk",
    "samplyr_error_export_one_unit",
    "Stage 1 is of random size and can draw a single primary unit, which
      the export refuses. `as_svrepdesign(type = \"fay_gen_rep\")` gives
      the variance of such a draw",
    stage = first$stage,
    decided_by = "sample"
  ))
}

#' Does the frame fix one drawn unit in every pool of a stage?
#'
#' A systematic draw of one is a draw proportional to size, whatever the
#' frame order. Pools taken whole and pools taking nothing are left out, as
#' the export leaves them out. The facts cover every pool of the frame, so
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

#' Carry phase-2 pool facts onto the composed design's final stage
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

#' Primary units, and deeper parents, the frame leaves with nothing below
#' @noRd
empty_unit_findings <- function(traits, facts) {
  if (length(traits) < 2L) {
    return(list())
  }
  # An empty primary unit exports as a zero row, named under "warn". An empty
  # deeper unit keeps no row, and the linearized export warns of its term.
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
      "is exported as a zero row, so estimates need `na.rm = TRUE`"
    } else {
      paste(
        "has no row, so survey computes its parent's within-unit",
        "variance without it"
      )
    }
  }
  out <- list()
  for (t in named) {
    class <- if (identical(t$draw$on_empty, "warn")) {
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
            "A selected unit with nothing at ",
            t$name,
            " ",
            effect(t),
            if (is_null(facts)) {
              ". Pass `frame` to see whether any candidate has none"
            } else {
              paste0(
                ". A frame that reaches ",
                t$name,
                " shows whether",
                " any candidate has none"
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

#' Linearization refusals, in the order the export meets them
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
  note <- "A sampled cluster with more than one row is refused, since the
    Poisson estimator treats rows as independent"
  if (is_null(rows)) {
    return(list(finding("risk", "samplyr_error_cluster_poisson_export", note)))
  }
  if (all(rows > 1)) {
    return(list(finding(
      "refused",
      "samplyr_error_cluster_poisson_export",
      "Every cluster has more than one row, and the Poisson
                         estimator treats rows as independent",
      stage = 1L,
      decided_by = "frame"
    )))
  }
  if (any(rows > 1)) {
    return(list(finding(
      "risk",
      "samplyr_error_cluster_poisson_export",
      paste0(
        sum(rows > 1),
        " clusters have more than one",
        " row, and selecting one is refused"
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
        " replacement, which ignores the balancing and the hits each",
        " unit takes for the whole part of its expected hits, so it is",
        " too large when units exceed one expected hit"
      )
    } else if (identical(t$method, "pps_chromy")) {
      paste0(
        "Chromy's ",
        t$name,
        " is treated as drawn with replacement,",
        " which can be strongly conservative"
      )
    } else if (identical(t$method, "pps_systematic_mr") && !one) {
      paste0(
        "The systematic ",
        t$name,
        " with minimum replacement is",
        " treated as drawn with replacement, which ignores the",
        " dependence of systematic selection. The frame order decides",
        " whether that overstates or understates the variance"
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
  advice <- "Group such strata with `stratify_by(variance_strata = )`, or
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

#' The stratum of one unit below a PSU a WR draw took for sure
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
      "Stage ",
      hit$stage,
      " takes a single unit from a pool of a PSU",
      " taken with certainty, which is a stratum of its own. ",
      advice
    ),
    stage = hit$stage,
    decided_by = "frame"
  ))
}

#' Pools the frame fixes at one non-certainty unit, stage by stage
#'
#' Certain at stage 1, where every pool is drawn from, and at a later stage
#' whose every pool takes one. Otherwise a risk: whether it happens depends
#' on which parents are selected, or on a random sample size.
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
        "A stratum left with one sampled unit outside certainty. Pass `frame`
       to see whether the allocation fixes one"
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
          n,
          " strat",
          if (n > 1) "a" else "um",
          " at ",
          t$name,
          " take",
          if (n > 1) "" else "s",
          " a single unit outside certainty. ",
          advice
        ),
        stage = t$stage,
        decided_by = "frame"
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
    # A stage-2 pool under a PSU taken for sure is always drawn from.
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
          paste0("A stratum at ", t$name, " may be left with one sampled unit")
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
        "A stratum left with one sampled unit outside certainty. A frame that
       reaches every stage shows whether the allocation fixes one"
      ))
    )
  }
  out
}

#' A variance group of one zone, which a certainty plan fixes without a frame
#'
#' One PSU is drawn per zone, so a group holding a single zone holds a
#' single unit outside certainty whatever the frame.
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
    zoned <- !is.na(reg$variance_group)
    cells <- unique(data.frame(
      zone = paste(reg$stratum, reg$zone),
      variance_group = reg$variance_group
    )[zoned, ])
    lone <- sum(tabulate(cells$variance_group) == 1L)
    if (lone > 0L) {
      out <- c(
        out,
        list(finding(
          effect,
          class,
          paste0(
            lone,
            " variance group",
            if (lone > 1) "s" else "",
            " at ",
            t$name,
            " hold",
            if (lone > 1) "" else "s",
            " a single zone, so a single unit outside certainty. ",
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
        " argument needs inclusion probabilities, so the stage is exported",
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
      "as_svydesign(x, pps = survey::ppsmat(joint_expectation(x)[[1]]))"
    )
  }
  out <- lapply(
    Filter(
      Negate(is_null),
      list(
        joint_constraints_problem(first$draw),
        joint_registered_problem(first$draw),
        joint_zone_problem(first$draw)
      )
    ),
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
        "The matrix applies to stage 1, so the export represents stage 1 only",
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
      "Systematic PPS leaves pairs with zero joint probability",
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
    lonely_findings(traits[1], facts)
  )
  estimator_row(entry, out)
}

#' survey indexes a stage matrix by row, so it needs one row per stage-1 unit
#' @noRd
joint_rows_per_unit_findings <- function(traits, facts) {
  if (!traits[[1]]$clustered) {
    return(list())
  }
  note <- "survey reads the matrix by row, and a stage-1 unit with more than
    one row in the sample is refused"
  if (length(traits) == 1L) {
    rows <- stage_fact(facts, traits[[1]]$stage)$rows_per_unit
    if (is_null(rows) || any(rows > 1) && !all(rows > 1)) {
      return(list(finding("risk", "samplyr_error_pps_rows_per_psu", note)))
    }
    if (all(rows > 1)) {
      return(list(finding(
        "refused",
        "samplyr_error_pps_rows_per_psu",
        note,
        stage = 1L,
        decided_by = "frame"
      )))
    }
    return(list())
  }
  # A stage the frame does not reach is judged by its design take.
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
      "refused",
      "samplyr_error_pps_rows_per_psu",
      note,
      stage = 1L,
      decided_by = "frame"
    )))
  }
  list(finding("refused", "samplyr_error_pps_rows_per_psu", note, stage = 1L))
}

#' The pools taken whole at an equal-probability first stage, from a sample
#'
#' Without facts for stage 1, the sample shows them, since such a stage
#' takes a unit with probability 1 only in a pool it takes whole. The rows
#' are the export's (`report_export_rows()`), and the flags and
#' probabilities those it reads (`flag_probability_one()`). Each value
#' present stands for a pool.
#' @return `NULL` when the facts decide or the sample cannot.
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

#' Whether every later stage of a sample's export takes its pools whole
#'
#' Read from the export's stage spec (`export_stage_spec()`), where a zero
#' row takes the stages from its record's on as one unit taken whole, so a
#' stage that every selected unit left empty adds no variance.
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

#' The rows an export of a sample reads
#'
#' A selected unit left empty below has no row in the sample and a zero row
#' in the export (`export_rows()`), so a report that reads the sample's
#' units reads these. A sample the export refuses keeps its own rows, since
#' that refusal has its own finding.
#' @noRd
report_export_rows <- function(sample) {
  tryCatch(
    export_rows(sample, notify = FALSE),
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
  # Strata taken whole above a later stage are converted as certainty units,
  # which drops the other strata's correction and stratifies the first stage.
  whole_fact <- stage_fact(facts, first$stage)$whole_certain
  # Before a frame, a pool the design declares whole is whole and a finite
  # take samples.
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
  # A single stage taken whole keeps its full weight in every replicate.
  census <- length(traits) == 1L && report_takes_every_unit(first, facts)
  fpc_dropped <- identical(first$kind, "equal_wor") &&
    !all(whole) &&
    !census &&
    (type %in% c("BRR", "Fay", "subbootstrap") || spliced)
  # Probability-based types read minimum replacement as with replacement, and
  # a first stage taken whole holds no unit to resample.
  all_whole <- census ||
    (length(whole) > 0L && all(whole)) ||
    first$stage %in% common$certain
  as_wr <- stage_replicated_as_wr(first$draw, first$kind) &&
    !all_whole &&
    (!identical(type, "mrbbootstrap") ||
      first$method %in% dependent_hit_methods)
  # Only the pools taken whole make the jackknife and bootstrap rebuild it.
  by_splice <- !as_wr && type %in% c("JK1", "JKn", "bootstrap")
  # Before a frame, a finite take beside a pool declared whole may take its
  # pool whole too, and then no pool is resampled.
  unsettled <- by_splice && whole_by == "design" && !all(whole)
  if ((as_wr || fpc_dropped) && !isTRUE(common$pooled_first)) {
    # A first stage read in pooled variance strata is with replacement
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
          if (first$method %in% dependent_hit_methods) {
            "as in every export, which ignores the dependence between hits"
          } else {
            "which errs toward too large a variance"
          },
          if (unsettled) {
            ", unless the frame shows every first-stage pool taken whole"
          }
        ),
        stage = first$stage,
        decided_by = if (by_splice) whole_by else "design"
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
        "The first stage's finite population correction also scales the
       variance later stages add, which errs toward too small a variance",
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
            "refused",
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
  # not take a unit, so whether stage 1 is stratified is unknown.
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
        "A unit stage 1 takes with certainty is a stratum of its own, so
       whether survey reads stage 1 as stratified depends on the frame"
      ))
    )
  }
  if (identical(type, "JK1") && stratified) {
    out <- c(
      out,
      list(finding(
        "refused",
        "samplyr_error_svrep_conversion_failed",
        "survey's JK1 takes an unstratified first stage, and this one is
       stratified (a PPS first stage, or units taken with probability 1
       above a later stage, are exported with strata of their own)",
        stage = traits[[1]]$stage
      ))
    )
  }
  if (type %in% c("JKn", "BRR", "Fay") && !stratified && !unknown) {
    out <- c(
      out,
      list(finding(
        "refused",
        "samplyr_error_svrep_conversion_failed",
        "survey needs a stratified first stage for this type. JK1 or the
       bootstrap take an unstratified one",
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
        "refused",
        "samplyr_error_svrep_conversion_failed",
        "survey's JKn stops when every first-stage stratum is taken whole, since
       the first stage then has no sampling variance",
        stage = 1L,
        decided_by = if (isTRUE(first$census)) "design" else "frame"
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
        "refused",
        "samplyr_error_svrep_conversion_failed",
        "A stratum taken whole holds a single unit, which the rescaled
       bootstrap cannot resample",
        stage = first$stage,
        decided_by = "frame"
      ))
    )
  }
  if (type %in% c("JKn", "BRR", "Fay", "subbootstrap")) {
    lonely <- c(
      singleton_findings(
        traits[1],
        facts,
        class = "samplyr_error_svrep_conversion_failed",
        effect = "refused",
        advice = "survey cannot form replicates from it"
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
        effect = "refused",
        advice = "survey's bootstrap would give it no variance"
      ),
      if (identical(type, "bootstrap")) {
        certainty_singleton_findings(traits, facts)
      }
    )
  }
  if (type %in% c("BRR", "Fay")) {
    out <- c(out, brr_findings(traits, facts))
  }
  c(out, common$collapsed, common$risks)
}

#' What a stratum of one unit leaves of JKn under `survey.lonely.psu`
#'
#' survey's JKn stops on such a stratum under `"fail"`, and `"adjust"`
#' gives it a variance. `"average"`, `"remove"` and `"certainty"` drop its
#' contrasts, and survey stops when no stratum keeps one.
#' @param contrast Whether a resampled stratum holds two units or more,
#'   `NA` when the facts leave it to the sample.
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
      "\"`, survey's JKn needs a stratum of two sampled units or more"
    )
    f
  })
}

#' Whether a stratum JKn resamples holds two units or more
#'
#' The first-stage strata outside certainty, and the stage-2 pools of the
#' PSUs taken with certainty, read as `brr_findings()` reads them.
#' @return `TRUE`, `FALSE`, or `NA` when the facts leave it to the sample.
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

#' What the multistage rescaled bootstrap refuses
#'
#' As `check_mrbbootstrap_supported()` does: a stage drawn with unequal
#' probabilities without replacement, and a unit taken with probability 1
#' alone in its pool above a later stage. The frame settles the second.
#' Without it, a certainty rule is a risk, and so is a draw of one without
#' replacement, which takes its unit whole in a pool of one.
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
      "refused",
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
    # Read in variance groups, the stage puts its certainty PSUs in one
    # stratum, so the plan alone says whether one is alone there.
    if (draws_one_per_zone(t$draw)) {
      register <- t$draw$certainty_plan$register
      if (sum(register$certainty %in% TRUE) == 1L) {
        return(list(finding(
          "refused",
          "samplyr_error_svrep_conversion_failed",
          paste0(
            t$name,
            " takes a single PSU with certainty, alone in its stratum,",
            " and the multistage rescaled bootstrap resamples none of a",
            " stratum of one, so the variance drawn inside it is lost"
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
            "A unit ",
            t$name,
            " takes with certainty alone in its",
            " pool cannot be resampled by the multistage rescaled",
            " bootstrap"
          )
        )))
      }
      # A draw of one takes the unit whole when its pool holds no other.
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
            " is taken with",
            " probability 1 when its pool holds no other, and the",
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
        "refused",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          t$name,
          " takes a unit with probability 1 alone in its pool,",
          " and the multistage rescaled bootstrap resamples none of a",
          " stratum of one, so the variance drawn inside it is lost"
        ),
        stage = t$stage,
        decided_by = "frame"
      )))
    }
  }
  list()
}

#' Stage 2 read as drawn with replacement inside a PSU taken with certainty
#'
#' The generic replicate types resample a certainty PSU's stage-2 units. The
#' export restores stage 2's correction when it drew with equal
#' probabilities without replacement and nothing below it samples. A PPS
#' stage 2 that does not take its pool whole, or a stage below that samples,
#' keeps the with-replacement reading
#' (`samplyr_warning_replicate_certainty_stage_wr`). The frame settles it
#' through the stage-2 pools under the certain PSUs. Without them, a design
#' census of stage 1 is read from the design, and a first stage that may
#' take a PSU with certainty is a risk. A stage 2 drawn with replacement
#' is read by `wr_certainty_stage_findings()`. Without facts, a realized
#' sample that shows a pool taken whole is a risk too, as is a design that
#' declares one with `n = Inf`.
#' @param certain The stages known to hold only certainty units.
#' @param realized_whole The stage-1 pools taken whole, from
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
    " inside a PSU taken with",
    " certainty is treated as drawn with replacement, which",
    " errs toward too large a variance"
  )
  approximate <- function(decided_by) {
    list(finding(
      "approximate",
      "samplyr_warning_replicate_certainty_stage_wr",
      note,
      stage = second$stage,
      decided_by = decided_by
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
          "Whether a stage below samples inside the units such a PSU
            selects depends on the frame or on the sample"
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
        "The frame does not settle the stage-2 pools of such a
                   PSU"
      ))
    }
    return(list())
  }
  if (isTRUE(first$census)) {
    return(approximate("design"))
  }
  if (any(realized_whole)) {
    return(risk(
      "The sample does not settle the stage-2 pools of such a PSU"
    ))
  }
  if (any(design_whole_pools(first$draw))) {
    return(risk(
      "The design takes such a PSU whole, and the frame or the sample
       settles the stage-2 pools inside it"
    ))
  }
  if (
    identical(first$kind, "pps_wor") ||
      has_certainty_rule(first$draw) ||
      !is_null(first$draw$certainty_plan)
  ) {
    return(risk(paste0(
      "Pass `frame` to see whether stage ",
      first$stage,
      " takes a PSU with certainty"
    )))
  }
  list()
}

#' A stage 2 drawn with replacement inside a PSU taken with certainty
#'
#' Such a stage has no correction to lose, except for its certainty units,
#' which the export sets apart from the random hits as a census. The export
#' reads it as drawn with replacement when a stage below samples inside it,
#' and leaves it out otherwise. The frame counts the certainty units of each
#' pool. Without the frame, a stage known to hold only certainty units has
#' one in every certain PSU, and a certainty rule at stage 2 may give one.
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
      "Whether stage ",
      second$stage,
      " takes a unit",
      " with certainty inside such a PSU depends on the",
      " frame"
    )))
  }
  list()
}

#' A PSU taken with certainty that keeps a single unit below it
#'
#' The generic replicate types make each certainty PSU a stratum of its
#' stage-2 units, so a take of one there leaves a stratum with one unit.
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
  note <- "A PSU taken with certainty is a stratum of its stage-2 units in
    the replicate design, and one that keeps a single unit cannot be
    resampled"
  second <- stage_fact(facts, traits[[2]]$stage)
  hit <- wr_certain_parent_single(traits, facts)
  if (identical(hit$state, "single")) {
    return(list(finding(
      "refused",
      "samplyr_error_svrep_conversion_failed",
      paste0(
        "Stage ",
        hit$stage,
        " takes a single unit from a pool of a",
        " PSU taken with certainty. Each such PSU is a stratum of its",
        " stage-2 units in the replicate design, so survey cannot form",
        " replicates from it"
      ),
      stage = hit$stage,
      decided_by = "frame"
    )))
  }
  if (identical(hit$state, "none")) {
    # A pool of one unit is taken whole, so the PSU is a stratum of that one
    # unit, which adds no variance unless a later stage draws inside it.
    if (isFALSE(hit$samples_below)) {
      return(list())
    }
    if (isTRUE(hit$samples_below)) {
      return(list(finding(
        "refused",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          "Stage ",
          hit$stage,
          " keeps a single unit in a PSU taken",
          " with certainty, and a later stage draws inside it. Each",
          " such PSU is a stratum of its stage-2 units in the replicate",
          " design, so survey cannot form replicates from it"
        ),
        stage = hit$stage,
        decided_by = "frame"
      )))
    }
  }
  if (is_null(second)) {
    return(list(finding("risk", "samplyr_error_svrep_conversion_failed", note)))
  }
  single <- sum(second$certain_parent_single)
  if (second$fixed && single > 0) {
    return(list(finding(
      "refused",
      "samplyr_error_svrep_conversion_failed",
      paste0(
        single,
        " stage-2 pool",
        if (single > 1) "s" else "",
        " under a PSU taken with certainty take",
        if (single > 1) "" else "s",
        " a single unit. Each such PSU",
        " is a stratum of its stage-2 units in the replicate design,",
        " so survey cannot form replicates from it"
      ),
      stage = traits[[2]]$stage,
      decided_by = "frame"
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

#' A stage-1 pool taken whole above a later stage leaves no single unit
#'
#' Its units are certainty units in the replicate conversion, so a pool of
#' one is no stratum with a single unit outside certainty.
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
#' Without a frame, a later stage is taken to sample unless its design
#' takes every unit.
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
#' A PPS first stage is converted on its own, and that conversion always
#' passes survey a strata term.
#' @noRd
replicate_first_stage_stratified <- function(traits, facts = NULL) {
  first <- traits[[1]]
  # A unit taken with certainty by a stage drawn with replacement is a
  # stratum of its own, when the frame has one.
  wr_certain <- identical(first$kind, "wr") &&
    isTRUE(stage_fact(facts, first$stage)$n_certainty > 0)
  identical(first$kind, "pps_wor") || first$stratified || wr_certain
}

#' A stage taking one unit inside a PSU a stage-1 WR draw took for sure
#'
#' A PSU taken with certainty is taken once, so the next stage's take in
#' each of its pools is that pool's own, whatever the hits of the other
#' PSUs. The frame says
#' whether there is such a PSU, and the facts of the stage below a draw with
#' replacement are not resolved. A take of one is a single unit outside
#' certainty unless the pool is a census: a pool of one unit taken whole
#' without replacement adds no variance.
#' @return `NULL` when the shape does not apply. Otherwise a list of the
#'   `stage`, its `state` and `samples_below`. The state is `"single"` when
#'   a pool under a certain PSU keeps one unit outside certainty, `"none"`
#'   when none does, and `"unknown"` when the frame does not resolve those
#'   pools. `samples_below` says whether a later stage draws inside the
#'   units taken there, as `wr_certain_child_pools()` returns it.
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
  note <- "Balanced half-samples need an even number of sampled units, at
    least two, in every first-stage stratum"
  draw <- traits[[1]]$draw
  if (draws_one_per_zone(draw)) {
    # The plan fixes the variance groups, one sampled PSU per zone.
    reg <- draw$certainty_plan$register
    zoned <- !is.na(reg$variance_group)
    cells <- unique(data.frame(
      zone = paste(reg$stratum, reg$zone),
      variance_group = reg$variance_group
    )[zoned, ])
    if (any(tabulate(cells$variance_group) %% 2L != 0L)) {
      return(list(finding(
        "refused",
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
    # A pool of one unit, or one taken whole with nothing drawn below, is no
    # half-sample stratum. The frame may leave what lies below to the sample.
    census <- second$census
    below <- second$below
    takes <- second$takes
    surely <- !second$one & !(census & !(below %in% TRUE))
    maybe <- !second$one & !(census & below %in% FALSE)
    if (!pairs_up(takes[surely])) {
      return(list(finding(
        "refused",
        "samplyr_error_svrep_conversion_failed",
        paste0(
          note,
          ", and a PSU taken with certainty is a stratum of its",
          " stage-2 units"
        ),
        stage = traits[[2]]$stage,
        decided_by = "frame"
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
      "refused",
      "samplyr_error_svrep_conversion_failed",
      note,
      stage = traits[[1]]$stage,
      decided_by = "frame"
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
          "refused",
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
  # A Poisson stage that selects nothing leaves its parent a zero row.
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
          " selects nothing is a zero row, so estimates need",
          " `na.rm = TRUE`"
        )
      ))
    )
  }
  advice <- "At the final stage, `lonely.psu = \"certainty\"` treats it as
      taken with certainty"
  c(
    out,
    singleton_findings(
      traits,
      facts,
      class = "samplyr_error_rwyb_singleton",
      effect = "refused",
      advice = advice,
      skip = function(t) identical(t$kind, "rs_poisson")
    ),
    wr_certain_single_findings(
      traits,
      facts,
      "samplyr_error_rwyb_singleton",
      "refused",
      advice
    )
  )
}

#' Whether a stage's exact joint probabilities can be computed
#'
#' They need every unit's chance, which only a full frame digest keeps. A
#' design has no digest yet, so the need is a risk. An executed sample
#' holds the answer.
#' @param sample The executed sample the report is about, or NULL.
#' @return A list of one finding, or an empty list when the record is kept.
#' @noRd
genrep_joint_record_finding <- function(trait, sample) {
  need <- paste0(
    "The exact form of ",
    trait$name,
    " needs the sample",
    " executed with `frame_digest = \"full\"`, which keeps its",
    " joint probabilities"
  )
  digest <- if (!is_null(sample)) get_frame_digest(sample)
  if (is_null(sample) || identical(digest$status, "invalidated")) {
    return(list(finding(
      "risk",
      "samplyr_error_variance_joint_unavailable",
      need
    )))
  }
  if (is_null(digest)) {
    return(list(finding(
      "refused",
      "samplyr_error_no_digest",
      paste0(need, ". This sample carries no frame digest"),
      stage = trait$stage,
      decided_by = "sample"
    )))
  }
  ids <- vapply(digest$stages, function(s) s$stage_id, integer(1))
  record <- digest$stages[[match(trait$stage, ids)]]
  if (!is_null(record) && record$storage %in% c("units", "constant")) {
    return(list())
  }
  list(finding(
    "refused",
    "samplyr_error_variance_joint_unavailable",
    paste0(need, ". This sample's digest summarized them"),
    stage = trait$stage,
    decided_by = "sample"
  ))
}

#' What the frame or the design says of PRNs reused across hits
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
#' Every export but random groups refuses it before reading the stages.
#' Where only the frame can tell whether the parent repeats a unit, the
#' refusal is a risk.
#' @noRd
prn_repeated_parent_row <- function(row, found) {
  if (
    identical(row$status, "not applicable") ||
      identical(row$estimator, "Random groups")
  ) {
    return(row)
  }
  at <- prn_repeated_parent_lines(found)
  note <- paste0(
    at$stage,
    " selects on permanent random numbers below ",
    at$parent,
    ", which can select a unit more than once, so the hits of a unit",
    " draw copies of one subsample"
  )
  if (is.na(found$repeats)) {
    risk <- paste0(
      "Refused if ",
      at$parent,
      " can select a unit more than once, which the frame decides: ",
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
  row$status <- "refused"
  row$decided_by <- found$decided_by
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
#' Both exports refuse it before anything else, so every row that names an
#' export is a refusal the sample decides.
#' @noRd
empty_sample_row <- function(row, sample) {
  if (
    nrow(sample) > 0L ||
      length(sample_empty_parents(sample)) > 0L ||
      identical(row$status, "not applicable")
  ) {
    return(row)
  }
  row$status <- "refused"
  row$decided_by <- "sample"
  row$class <- "samplyr_error_survey_empty_sample"
  row$note <- "The sample has no rows, so no export describes it"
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
    identical(row$status, "not applicable") ||
      identical(row$estimator, "Random groups") ||
      !".replicate" %in% names(sample) ||
      !(anyNA(sample$.replicate) || has_multiple_replicates(sample))
  ) {
    return(row)
  }
  refused_by_sample(
    row,
    "samplyr_error_replicated_sample_unsupported",
    "The sample holds several replicates. Filter one first, with
      `filter(.replicate == r)`"
  )
}

#' The export route of a sample with units recorded as not fielded
#'
#' `NULL` when the sample exports by its ordinary route. Otherwise `kind`
#' is "lost" (a continuation that lost its record), "early" (the last stage
#' is not drawn yet) or "ultimate" (by ultimate clusters), with the facts
#' of that export the report needs. A later phase drawn from a recorded
#' sample is "earlier", which `variance_estimators()` sets itself.
#' @noRd
recorded_export_route <- function(x) {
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
  svy <- suppressWarnings(
    build_reserve_svydesign(
      x,
      nest = TRUE,
      dots = list(),
      fn_name = "variance_estimators",
      check_lonely = FALSE
    ),
    classes = "samplyr_warning_disposition_no_fielded"
  )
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
    contrast = any(n_psu >= 2L)
  )
}

#' How the export of a recorded sample answers each row
#'
#' The ultimate clusters read the first stage as drawn with replacement and
#' carry the stages below in their totals, so the types that replicate every
#' stage are refused and the others raise no warning about the first stage.
#' @noRd
recorded_sample_row <- function(row, route) {
  if (identical(row$status, "not applicable")) {
    return(row)
  }
  class <- "samplyr_error_disposition_export"
  if (identical(route$kind, "lost")) {
    return(refused_by_sample(
      row,
      class,
      "The sample lost the units an earlier call recorded as not fielded"
    ))
  }
  if (identical(route$kind, "earlier")) {
    return(refused_by_sample(
      row,
      class,
      "Its units were recorded as not fielded in an earlier phase, and no
        export of a later phase reads them"
    ))
  }
  if (identical(route$kind, "early")) {
    return(refused_by_sample(
      row,
      class,
      paste0(
        "Stage ",
        route$last,
        ", the final units `unit_size` counts, is not drawn yet"
      )
    ))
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
      "`pps` is not available by ultimate clusters, which read the first
        stage as drawn with replacement"
    ))
  }
  # survey's own rules on the ultimate clusters' strata.
  conversion <- "samplyr_error_svrep_conversion_failed"
  if (identical(row$estimator, "Jackknife (JK1)") && route$stratified) {
    return(refused_by_sample(
      row,
      conversion,
      "survey's JK1 takes an unstratified first stage, and the ultimate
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
      "survey needs a stratified first stage for this type, and the
        ultimate clusters are not stratified"
    ))
  }
  if (row$estimator %in% half_samples && !route$paired) {
    return(refused_by_sample(
      row,
      conversion,
      "Balanced half-samples need an even number of primary units, at least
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
      "A stratum of the ultimate clusters holds a single primary unit"
    ))
  }
  ruled <- c(
    "Taylor linearization",
    "Jackknife (JK1)",
    lonely_refused,
    half_samples,
    "Bootstrap"
  )
  if (
    (identical(row$status, "refused") && !row$estimator %in% ruled) ||
      identical(row$estimator, "Random groups")
  ) {
    return(row)
  }
  stated <- if (is.na(row$class)) {
    character(0)
  } else {
    strsplit(row$class, ", ", fixed = TRUE)[[1]]
  }
  # The route refuses by its own rules above, so no error class of the
  # ordinary route stays on a row it exports.
  stated <- setdiff(
    stated[!startsWith(stated, "samplyr_error_")],
    c(
      "samplyr_warning_replicate_wr_first_stage",
      "samplyr_warning_replicate_first_stage_fpc",
      "samplyr_warning_lonely_psu"
    )
  )
  if (
    identical(row$estimator, "Taylor linearization") &&
      route$genuine_lonely &&
      identical(getOption("survey.lonely.psu", "fail"), "fail")
  ) {
    stated <- c(stated, "samplyr_warning_lonely_psu")
  }
  if (route$no_fielded) {
    stated <- c(stated, "samplyr_warning_disposition_no_fielded")
  }
  row$status <- "approximate"
  row$decided_by <- "sample"
  row$class <- if (length(stated)) {
    paste(stated, collapse = ", ")
  } else {
    NA_character_
  }
  row$note <- paste(
    "By ultimate clusters: the first-stage units are read as drawn with",
    "replacement, and the stages below are carried in their totals"
  )
  row$sample_risk <- NA_character_
  row$phase <- NA_integer_
  row$stage <- 1L
  row
}

#' Refuse a row on what the sample itself shows
#' @noRd
refused_by_sample <- function(row, class, note) {
  row$status <- "refused"
  row$decided_by <- "sample"
  row$class <- class
  row$note <- note
  row$sample_risk <- NA_character_
  row$phase <- NA_integer_
  row$stage <- NA_integer_
  row
}

#' What the generalized replicates meet, in the order the export meets it
#'
#' The stage's variance form is chosen by the export's own routing
#' (`variance_stage_family()`), so the report cannot disagree with it.
#' @noRd
genrep_findings <- function(
  key,
  traits,
  facts,
  common,
  one_unit,
  sample = NULL
) {
  out <- c(list(), common$refusals)
  # The export refuses at the first stage whose record lacks them. A stage
  # read in collapsed strata reads none.
  joint_stages <- Filter(
    function(t) {
      t$method %in% variance_joint_methods && !draws_one_per_zone(t$draw)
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
          "refused",
          "samplyr_error_variance_method_unsupported",
          paste0("No variance form is given yet to ", t$method, " at ", t$name),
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
          "The balanced ",
          t$name,
          " gets Brewer's approximation,",
          " which ignores the balancing"
        )
      } else if (identical(t$method, "pps_brewer")) {
        paste0(
          "Brewer's approximation at ",
          t$name,
          ", or",
          " Sen-Yates-Grundy in a stratum with exact joint",
          " probabilities when the sample keeps a full frame digest"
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
            " beyond the whole part of",
            " each unit's expected hits are read as drawn with",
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
            " beyond the whole part of",
            " each unit's expected hits are read as drawn with",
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
            "The spatially balanced ",
            t$name,
            " gets the local",
            " mean estimator, which has no finite population",
            " correction"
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
          " selects nothing is a zero row, so estimates need",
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
        "Exact replicates need a rank of the variance form within `max_rank`,
       and the rank is close to the number of units sampled at every stage"
      ))
    )
  }
  advice <- "Group such strata with `stratify_by(variance_strata = )`"
  single <- lapply(
    Filter(function(f) identical(f$effect, "refused"), one_unit),
    function(f) {
      finding(
        "refused",
        "samplyr_error_variance_singleton",
        "Stage 1 holds a single unit not recorded as taken with certainty",
        stage = f$stage,
        decided_by = "frame"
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
      effect = "refused",
      advice = advice,
      skip = function(t) identical(t$kind, "rs_poisson")
    ),
    wr_certain_single_findings(
      traits,
      facts,
      "samplyr_error_variance_singleton",
      "refused",
      advice
    )
  )
}

#' What the generalized replicates meet for a two-phase sample
#'
#' A second phase within phase 1's final pools exports as one phase, as the
#' other types read it, so only the phase-2 stage itself is checked there.
#' Otherwise phase 2 must be one stage of a method with a two-phase form,
#' drawn from phase 1's rows, and phase 1 must be a sample the generalized
#' replicates carry. The exact form is projected when a sample makes it
#' indefinite, which only the sample shows. Phase 1 is an executed sample,
#' so its record settles whether its exact joint probabilities are kept,
#' and a second phase given as a sample settles its own.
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
  # Phase 1 takes the forms of a single phase, so its approximations hold.
  # The systematic note is given once for both phases below.
  out <- Filter(
    function(f) {
      f$effect %in%
        c("refused", "approximate") &&
        !identical(f$class, "samplyr_warning_systematic_variance")
    },
    genrep_findings(key, traits1, NULL, common1, list(), sample = phase1)
  )
  # The export refuses these before it builds phase 1's form.
  dependent1 <- Filter(function(t) has_dependent_hits(t$draw, t$kind), traits1)
  if (length(dependent1) > 0L) {
    out <- c(
      list(finding(
        "refused",
        "samplyr_error_genrep_unsupported",
        paste0(
          dependent1[[1]]$name,
          " of the first phase is drawn with minimum replacement or",
          " balanced with replacement, which has no two-phase form here"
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
  # The form carries a phase-2 cluster of phase-1 elements only when it holds
  # whole final-stage pools, as an earlier stage's cluster or whole strata do.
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
  # Phase 1 taken whole at every stage has no variance term to cut across.
  census1 <- !is_null(df1) &&
    all(vapply(
      traits1,
      function(t) !identical(t$kind, "wr") && spec_stage_census(df1, t$stage),
      logical(1)
    ))
  coarser <- !is_null(clusters2) && is_null(final1) && !whole && !census1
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
          " holds several second-phase units, so its first-phase term",
          " takes the generalized pair form, whose pairs inside one unit",
          " weigh negatively; it is projected when indefinite, which raises",
          " the variance"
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
          "refused",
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
        "refused",
        "samplyr_error_genrep_unsupported",
        "A second-phase cluster cuts across the pools of the first phase's
       units, which no two-phase form here carries",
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
          c("refused", "approximate") &&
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
          "The first-phase term reads the pairs of ",
          traits[[1]]$name,
          " of the second phase as drawn independently"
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
        "refused",
        "samplyr_error_genrep_unsupported",
        paste0(
          "The second phase is drawn with ",
          traits[[1]]$method,
          ", which has no two-phase form here"
        ),
        stage = traits[[1]]$stage,
        phase = 2L
      ))
    )
  }
  # Every phase 2 of the joint kind reads its pairs from the record.
  if (
    !is_null(sample2) &&
      length(traits) == 1L &&
      identical(
        variance_twophase_kind(traits[[1]]$draw, traits[[1]]$kind),
        "joint"
      )
  ) {
    out <- c(
      out,
      lapply(genrep_joint_record_finding(traits[[1]], sample2), function(f) {
        f$phase <- 2L
        f
      })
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
        note = "The second phase's joint probabilities are the high-entropy
        approximation",
        phase = 2L
      ))
    )
  }
  # Once phase 2 is drawn, its strata settle the SRSWOR form's refusal.
  n_single <- if (!is_null(sample2)) {
    tryCatch(twophase_srs_singletons(sample2), samplyr_error = function(e) NULL)
  }
  singleton2 <- if (is_null(n_single)) {
    finding(
      "risk",
      "samplyr_error_variance_singleton",
      "A second-phase stratum left with one sampled unit is refused"
    )
  } else if (n_single > 0L) {
    finding(
      "refused",
      "samplyr_error_variance_singleton",
      paste0(
        n_single,
        if (n_single > 1L) {
          " second-phase strata hold"
        } else {
          " second-phase stratum holds"
        },
        " one sampled unit not taken with certainty, which has no variance.",
        " Draw at least two units in each"
      ),
      phase = 2L,
      decided_by = "frame"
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
          "A first-phase term the second phase does not sample unit for unit,
       or one that compares no units, keeps the Horvitz-Thompson type
       form, which is projected to the nearest positive semidefinite form
       when the sample makes it indefinite. Projection raises the
       variance"
        ),
        singleton2,
        finding(
          "risk",
          "samplyr_error_variance_pool_too_large",
          "A two-phase component larger than `max_pool` that needs projection
       or a dense block is refused"
        )
      )
    ),
    if (is_null(sample2)) {
      list(
        finding(
          "risk",
          "samplyr_error_variance_joint_unavailable",
          "A PPS stage's exact joint probabilities need the record to keep them"
        )
      )
    }
  )
}

## Two phases

#' A phase 1 of one first-stage unit
#'
#' survey's two-phase design refuses a phase 1 with a single primary unit
#' outside a stratum, whether that unit was drawn or taken
#' with certainty. A phase 1 that could select nothing else is exported as
#' one phase and never reaches it, and a certainty rule makes the unit a
#' stratum of its own. A second phase drawn within phase 1's final-stage
#' pools is exported as one phase (`twophase = FALSE`), which passes
#' survey a census of that unit as a certainty stratum, so only a unit
#' not taken with certainty is refused there, by the export's own rule of
#' certainty (`stage1_sure_rows()`), for which a single hit with
#' replacement is no certainty.
#' @noRd
phase1_one_unit_findings <- function(design1, stages1, df1, twophase = TRUE) {
  first <- design1$stages[[stages1[1]]]
  certain <- df1[[stage_column("certainty", stages1[1])]]
  if (!is_null(first$strata) || any(certain %in% TRUE)) {
    return(list())
  }
  units <- spec_stage_unit(df1, first, stages1[1])$id
  if (vctrs::vec_unique_count(units) != 1L) {
    return(list())
  }
  # The export's rule: a draw with replacement is certain only when its
  # certainty is recorded, since a weight of one is an expected hit.
  whole <- nrow(df1) > 0L && all(stage1_sure_rows(df1, design1, stages1))
  if (whole && !twophase) {
    return(list())
  }
  note <- if (whole) {
    "Phase 1 holds a single primary unit, taken with certainty, and
     survey's two-phase design needs at least two"
  } else {
    "Phase 1 holds a single primary unit not recorded as taken with
     certainty, which has no variance estimate"
  }
  list(finding(
    "refused",
    "samplyr_error_export_one_unit",
    note,
    stage = stages1[1],
    phase = 1L,
    decided_by = "frame"
  ))
}

#' A phase-1 stratum of one unit, which the full two-phase export refuses
#'
#' The report's rows are the default export, survey's full two-phase
#' variance, which cannot read a stratum of one unit not taken with
#' certainty. The approximate export warns instead.
#' @noRd
phase1_lonely_findings <- function(phase1, design1, stages1) {
  lonely <- phase1_lonely_strata(phase1, design1, stages1)
  if (!any(lonely > 0L)) {
    return(list())
  }
  stage_idx <- as.integer(names(lonely)[lonely > 0L][1L])
  list(finding(
    "refused",
    "samplyr_error_lonely_psu",
    "A phase-1 stratum holds a single sampled unit not taken with
     certainty, which survey's full two-phase variance cannot read",
    stage = stage_idx,
    phase = 1L,
    decided_by = "frame"
  ))
}

#' A phase 2 that survey's two-phase design cannot build
#'
#' survey builds the phase-2 design, and phase 1's design on phase 2's
#' rows, and refuses either with a single primary unit outside a stratum.
#' A realized phase 2 settles both. Before it is drawn, a phase 2 of one
#' unit without strata is refused, and a draw small enough to fall in one
#' phase-1 unit, when phase 1 has no strata, is a risk.
#' @noRd
phase2_one_unit_findings <- function(
  design,
  design1,
  stages1,
  df1,
  sample2 = NULL
) {
  first1 <- design1$stages[[stages1[1]]]
  first2 <- design$stages[[1]]
  certain1 <- df1[[stage_column("certainty", stages1[1])]]
  plain1 <- is_null(first1$strata) && !any(certain1 %in% TRUE)
  plain2 <- is_null(first2$strata)
  note2 <- "Phase 2 holds a single primary unit, which survey's two-phase
    design refuses"
  note_rows <- "Phase 2's rows all fall in a single phase-1 primary unit,
    which survey's two-phase design refuses"
  if (!is_null(sample2)) {
    df2 <- as.data.frame(sample2)
    if (
      plain2 &&
        vctrs::vec_unique_count(
          spec_stage_unit(df2, first2, 1L)$id
        ) ==
          1L
    ) {
      return(list(finding(
        "refused",
        "samplyr_error_export_one_unit",
        note2,
        stage = 1L,
        phase = 2L,
        decided_by = "frame"
      )))
    }
    units1 <- spec_stage_unit(df2, first1, stages1[1])$id
    if (plain1 && vctrs::vec_unique_count(units1) == 1L) {
      return(list(finding(
        "refused",
        "samplyr_error_export_one_unit",
        note_rows,
        stage = 1L,
        phase = 2L,
        decided_by = "frame"
      )))
    }
    return(list())
  }
  n2 <- first2$draw_spec$n
  if (
    !plain2 ||
      !is.numeric(n2) ||
      length(n2) != 1L ||
      !is_null(first2$draw_spec$frac)
  ) {
    return(list())
  }
  if (n2 == 1) {
    return(list(finding(
      "refused",
      "samplyr_error_export_one_unit",
      note2,
      stage = 1L,
      phase = 2L
    )))
  }
  rows1 <- spec_stage_unit(df1, first1, stages1[1])$id
  if (
    plain1 &&
      vctrs::vec_unique_count(rows1) > 1L &&
      n2 <= max(tabulate(match(rows1, unique(rows1))))
  ) {
    return(list(finding(
      "risk",
      "samplyr_error_export_one_unit",
      paste0(note_rows, " when the draw falls in one of them")
    )))
  }
  list()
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
          "refused",
          "samplyr_error_survey_multiphase_unsupported",
          "The phase-1 sample is itself a later phase, and survey exports two
         phases at most",
          decided_by = "frame"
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
          phase2_one_unit_findings(design, design1, stages1, df1, sample2),
          twophase_phase2_lonely_findings(sample2, design, traits, phase1)
        )
      ),
      joint = estimator_row(
        entry,
        list(),
        not_applicable = paste(
          "A two-phase export takes no `pps`. It supplies the phase-2 joint",
          "probabilities itself where it can, see Taylor linearization"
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
          "refused",
          "samplyr_error_svrep_twophase_unsupported",
          "No replicate export exists for a two-phase sample",
          decided_by = "design"
        ))
      )
    )
  })
}

#' What RWYB meets for a two-phase sample
#'
#' Phase 1 as a single-phase RWYB, then a second phase of one Bernoulli,
#' Poisson or SRSWOR stage whose units do not hold whole phase-1 units. The
#' part of the variance left to an SRSWOR phase 2 is positive semidefinite
#' on most samples, which only the sample shows.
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
  # The second phase's part is read off the two-phase form, whose phase-1
  # form refuses what the generalized replicates refuse there.
  form1 <- Filter(
    function(f) identical(f$effect, "refused"),
    genrep_findings(
      "gen_boot",
      traits1,
      NULL,
      common_stage_findings(traits1, NULL),
      list(),
      sample = phase1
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
        "refused",
        "samplyr_error_svrep_twophase_unsupported",
        why,
        stage = stage,
        phase = 2L
      ))
    )
  }
  if (length(traits) != 1L) {
    return(refuse("RWYB carries a second phase of one stage"))
  }
  t <- traits[[1]]
  kind2 <- variance_twophase_kind(t$draw, t$kind) %||% ""
  if (!kind2 %in% c("poisson", "srswor")) {
    return(refuse(
      paste0(
        "The second phase is drawn with ",
        t$method,
        ", and RWYB carries a Bernoulli, Poisson or SRSWOR second phase"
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
      "Each unit of a first-phase stage holds several second-phase units,
       which leaves the second phase a part that is not positive
       semidefinite",
      stage = t$stage
    ))
  }
  if (twophase_holds_whole_units(design, t$stage, design1, stages1, df1)) {
    return(refuse(
      "A second-phase unit holds whole first-phase units, which the RWYB
       construction does not carry",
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

#' Whether a second-phase unit holds several units of a first-phase stage,
#' read on phase 1's rows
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

#' Random groups need replicates, which no stage on permanent random
#' numbers can have
#' @noRd
random_groups_prn_findings <- function(traits) {
  on_prn <- Filter(function(t) !is_null(t$draw$prn), traits)
  if (length(on_prn) == 0L) {
    return(list())
  }
  list(finding(
    "refused",
    "samplyr_error_random_groups_input",
    "A stage drawn on permanent random numbers takes the same units in
     every replicate, so `execute()` refuses `reps` and the sample has no
     replicates",
    stage = on_prn[[1]]$stage
  ))
}

#' Random groups of a later phase need phase 1 replicated with it
#' @noRd
random_groups_phase1_findings <- function(phase1) {
  if (
    has_multiple_replicates(phase1) &&
      isTRUE(attr(phase1, "metadata")$replicates_complete)
  ) {
    return(list())
  }
  list(finding(
    "refused",
    "samplyr_error_random_groups_shared",
    "Replicates drawn from one realized phase 1 share its selection, so
     random groups would leave its variance out",
    decided_by = "frame"
  ))
}

#' Every export reading phase 1's rows refuses a modified phase 1
#'
#' Random groups read only the replicate totals, which a modification
#' applied to each replicate leaves estimable.
#' @noRd
modified_phase1_estimator_rows <- function(phase1) {
  lapply(estimator_catalog(), function(entry) {
    estimator_row(
      entry,
      if (identical(entry$key, "random_groups")) {
        random_groups_phase1_findings(phase1)
      } else {
        list(finding(
          "refused",
          "samplyr_error_modified_sample",
          "The phase-1 sample was modified after execution, and every export
         reading its rows as the whole first phase refuses it",
          phase = 1L,
          decided_by = "frame"
        ))
      }
    )
  })
}

#' The two-phase linearization, in the order the export meets each condition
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
        decided_by = "frame"
      ))
    )
  }
  # A minimum-replacement phase 1 is read with replacement, as one phase is.
  # Other phase-1 methods with such a note are refused below.
  pmr1 <- Filter(function(t) t$method %in% dependent_hit_methods, traits1)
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
        "A selected phase-1 primary unit has no rows and is exported as a
       zero row, so estimates need `na.rm = TRUE`",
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
  if (identical(bridge$effect, "refused")) {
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
  # In the export's order: this refusal before the stage probabilities.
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
#' where phase 2's rows fall, so before phase 2 is drawn it is a risk. Once
#' drawn, the arguments survey would receive are built as the export builds
#' them, without calling survey, and the export's own check decides, so the
#' two agree.
#' @noRd
twophase_empty_unit_findings <- function(sample2) {
  class <- "samplyr_error_twophase_empty_unit"
  if (is_null(sample2)) {
    return(list(finding(
      "risk",
      class,
      "A selected phase-1 primary unit has no rows, and survey's two-phase
       design cannot represent its zero row when phase 2 lies in one other
       primary unit, takes every unit it can draw beside joint
       probabilities, or leaves the zero row a phase-2 stratum of its own",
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
    "refused",
    class,
    "survey's two-phase design cannot represent the zero row of the empty
     phase-1 unit with the rows phase 2 drew",
    phase = 1L,
    decided_by = "frame"
  ))
}

#' The arguments the two-phase export builds for a drawn phase 2
#'
#' Built as the export builds them, without calling survey. `NULL` when the
#' export refuses the sample, since that refusal has its own finding.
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
#' Decided as the export decides: the joint-probability route applies
#' `survey.lonely.psu` and refuses under `"fail"`, the other route warns.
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
  effect <- if (joint) "refused" else "approximate"
  note <- if (joint) {
    "A phase-2 stratum holds a single unit not taken with certainty, which
     the Sen-Yates-Grundy form cannot compare. Set
     `options(survey.lonely.psu = \"adjust\")`, or draw at least two units
     in each phase-2 stratum"
  } else {
    "A phase-2 stratum holds a single unit drawn from several, and survey's
     two-phase variance has no pair to compare there, which overstates the
     variance of an outcome of one sign. Draw at least two units in each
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
    decided_by = "frame"
  ))
}

#' Can phase 2 be joined back to phase 1?
#'
#' A phase drawn from the phase-1 sample alone carries each phase-1 row's
#' position and always joins. A design is assessed as drawn that way. A
#' phase-2 sample whose rows lack the positions, because a later stage drew
#' from a register of its own, joins on the compound identifier
#' [validate_frame()] checks: every identifier either phase declares that
#' the phase-1 sample carries. The export requires unique keys only among
#' the phase-1 rows phase 2 reaches, so a repeated key, such as a unit hit
#' twice by a multi-hit phase 1, refuses the export only when phase 2 draws
#' it. That is a risk of the phase-2 draw, and a refusal only when phase 2
#' takes every phase-1 row.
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
      "refused",
      "samplyr_error_twophase_bridge",
      "Neither phase declares a unit identifier the phase-1 sample carries,
       so the phases cannot be joined",
      decided_by = "frame"
    ))
  }
  keys1 <- as.data.frame(phase1)[, bridge, drop = FALSE]
  keys1 <- keys1[stats::complete.cases(keys1), , drop = FALSE]
  if (anyDuplicated(keys1) == 0) {
    return(NULL)
  }
  if (twophase_takes_all_rows(design, traits, phase1)) {
    return(finding(
      "refused",
      "samplyr_error_twophase_bridge",
      "The phase identifiers do not identify phase-1 rows uniquely, and
       phase 2 takes every phase-1 row",
      decided_by = "frame"
    ))
  }
  finding(
    "risk",
    "samplyr_error_twophase_bridge",
    "Phase 2 may draw a phase-1 row whose identifiers repeat, such as a unit
     hit more than once, and the export refuses that join"
  )
}

#' Does phase 2 take every phase-1 row?
#'
#' Read from the phase-2 design resolved against the phase-1 rows, as
#' [frame_summary()] does. A design that cannot be resolved there counts as
#' not taking every row.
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

#' The full two-phase covariance needs a probability for each stage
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
